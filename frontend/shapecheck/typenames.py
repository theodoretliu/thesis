"""Names that a file gives to types, replaced by what they name.

    State = tuple[Float[Tensor, "b h"], Float[Tensor, "b h"]]

    def step(x: Float[Tensor, "b d"], state: State) -> State: ...

jaxtyping's dims belong to the function that an annotation is on, so it's the same as if
each annotation were written out.
"""

from __future__ import annotations

import ast
import copy

from .signatures import DTYPES, last_name

TYPES = DTYPES | {"tuple", "Tuple", "Optional", "Union"}


def is_type(e: ast.expr | None) -> bool:
    if isinstance(e, ast.BinOp) and isinstance(e.op, ast.BitOr):
        return is_type(e.left) or is_type(e.right)
    return isinstance(e, ast.Subscript) and last_name(e.value) in TYPES


class Written(ast.NodeTransformer):
    """An annotation with the types that its names are."""

    def __init__(self, types: dict[str, ast.expr], at: ast.expr):
        self.types, self.at = types, at

    def visit_Name(self, n: ast.Name) -> ast.expr:
        if n.id not in self.types:
            return n
        new = copy.deepcopy(self.types[n.id])
        for x in ast.walk(new):
            ast.copy_location(x, self.at)  # an error is where it's used
        return new

    def visit_Constant(self, n: ast.Constant) -> ast.expr:
        """ "State | None" is an annotation too."""
        if not isinstance(n.value, str):
            return n
        try:
            e = ast.parse(n.value, mode="eval").body
        except SyntaxError:
            return n
        if not any(isinstance(x, ast.Name) and x.id in self.types for x in ast.walk(e)):
            return n
        for x in ast.walk(e):
            ast.copy_location(x, self.at)
        return self.visit(e)

    def visit_Subscript(self, n: ast.Subscript) -> ast.expr:
        # the string in Float[Tensor, "h"] isn't a type's name
        return n if last_name(n.value) in DTYPES else self.generic_visit(n)


def without_type_names(tree: ast.Module) -> None:
    stored: dict[str, int] = {}
    for n in ast.walk(tree):
        x = None
        if isinstance(n, ast.Name) and not isinstance(n.ctx, ast.Load):
            x = n.id
        elif isinstance(n, ast.arg):
            x = n.arg
        elif isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
            x = n.name
        elif isinstance(n, ast.alias):
            x = n.asname or n.name
        if x is not None:
            stored[x] = stored.get(x, 0) + 1
    types: dict[str, ast.expr] = {}
    makes: dict[str, ast.stmt] = {}
    for s in tree.body:
        target = None
        if isinstance(s, ast.Assign) and len(s.targets) == 1:
            target = s.targets[0]
        elif isinstance(s, ast.AnnAssign) and last_name(s.annotation) == "TypeAlias":
            target = s.target
        if isinstance(target, ast.Name) and stored[target.id] == 1 and is_type(s.value):
            types[target.id] = Written(types, s.value).visit(copy.deepcopy(s.value))
            makes[target.id] = s
    if not types:
        return
    for n in ast.walk(tree):
        if isinstance(n, ast.arg) and n.annotation is not None:
            n.annotation = Written(types, n.annotation).visit(n.annotation)
        elif isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef)) and n.returns is not None:
            n.returns = Written(types, n.returns).visit(n.returns)
        elif isinstance(n, ast.AnnAssign) and n not in makes.values():
            n.annotation = Written(types, n.annotation).visit(n.annotation)
    # its statement isn't needed, unless something other than an annotation names it
    gone = {id(s) for s in makes.values()}
    kept = ast.Module([s for s in tree.body if id(s) not in gone], [])
    used = {n.id for n in ast.walk(kept) if isinstance(n, ast.Name)}
    tree.body = [s for s in tree.body if id(s) not in gone or s_name(s) in used]


def s_name(s: ast.stmt) -> str:
    return (s.targets[0] if isinstance(s, ast.Assign) else s.target).id
