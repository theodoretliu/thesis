"""Lists of arrays made by a comprehension, as the loops that they are.

    y = torch.stack([f(x) for f in self.heads], dim=1)

becomes

    ys = []
    for g in self.heads:
        ys.append(g(x))
    y = torch.stack(ys, dim=1)

which translate.py checks like a loop that was written out. The variables get
names that no program has, as a comprehension's are its own."""

from __future__ import annotations

import ast
import copy
from collections.abc import Callable, Iterator


def hoisted(f: ast.FunctionDef, joins: Callable[[ast.expr], bool]) -> ast.FunctionDef:
    """f, whose comprehensions that are given to a function that joins arrays
    are loops. So are those that a local is assigned, over a range or over an
    attribute of an object, like a module list."""
    f = copy.copy(f)
    f.body = _block(f.body, joins)
    return f


def _block(stmts: list[ast.stmt], joins: Callable[[ast.expr], bool]) -> list[ast.stmt]:
    out: list[ast.stmt] = []
    for s in [x for y in stmts for x in separated(y)]:
        if isinstance(s, (ast.FunctionDef, ast.ClassDef)):
            out.append(s)
            continue
        bodies = {
            k: _block(v, joins)
            for k in ("body", "orelse")
            if isinstance(v := getattr(s, k, None), list) and v
        }
        if bodies:
            s = copy.copy(s)
            for k, v in bodies.items():
                setattr(s, k, v)
        elif isinstance(s, (ast.Assign, ast.AnnAssign, ast.AugAssign, ast.Return, ast.Expr)):
            s = _statement(s, joins, out)
        out.append(s)
    return out


def separated(s: ast.stmt) -> list[ast.stmt]:
    """`xs, ys = [], []` as an assignment for each, if none of them reads what another
    assigns."""
    if not (isinstance(s, ast.Assign) and len(s.targets) == 1):
        return [s]
    to, value = s.targets[0], s.value
    if not (isinstance(to, (ast.Tuple, ast.List)) and isinstance(value, (ast.Tuple, ast.List))):
        return [s]
    names = {x.id for x in to.elts if isinstance(x, ast.Name)}
    if not len(names) == len(to.elts) == len(value.elts):
        return [s]
    if any(isinstance(n, ast.Starred) or getattr(n, "id", None) in names for n in ast.walk(value)):
        return [s]
    pairs = zip(to.elts, value.elts)
    return [ast.copy_location(ast.Assign([t], v), s) for t, v in pairs]


def _statement(s: ast.stmt, joins: Callable[[ast.expr], bool], out: list[ast.stmt]) -> ast.stmt:
    """s without its comprehensions, whose loops are added to out."""
    value = s.value
    if value is None:
        return s
    if (
        isinstance(s, ast.Assign)
        and len(s.targets) == 1
        and isinstance(s.targets[0], ast.Name)
        and isinstance(value, ast.ListComp)
        and _of_arrays(value)
        and _simple(value)
    ):
        name = s.targets[0].id
        # not if an item is made from the name's old value
        if not any(isinstance(n, ast.Name) and n.id == name for n in ast.walk(value)):
            loop = _loop(name, value)
            out += loop[:-1]
            return loop[-1]
    found = [
        c
        for e in _always(value)
        if isinstance(e, ast.Call) and joins(e.func)
        for c in [*e.args[:1], *(k.value for k in e.keywords if k.arg == "tensors")]
        if isinstance(c, ast.ListComp) and _simple(c)
    ]
    if not found:
        return s
    names = {}
    for c in found:
        names[id(c)] = name = f"(list {c.lineno}:{c.col_offset})"
        out += _loop(name, c)

    class Named(ast.NodeTransformer):
        def visit(self, node: ast.AST) -> ast.AST:
            if id(node) in names:
                return ast.copy_location(ast.Name(names[id(node)], ast.Load()), node)
            # the program's own nodes aren't changed
            return self.generic_visit(copy.copy(_unshared(node)))

    s = copy.copy(s)
    s.value = Named().visit(value)
    return s


def _unshared(node: ast.AST) -> ast.AST:
    """A copy of node with its own lists of children."""
    node = copy.copy(node)
    for k, v in ast.iter_fields(node):
        if isinstance(v, list):
            setattr(node, k, list(v))
    return node


def _always(e: ast.AST) -> Iterator[ast.AST]:
    """The parts of e that are evaluated, once, whenever e is."""
    yield e
    if isinstance(e, ast.IfExp):
        yield from _always(e.test)
    elif isinstance(e, ast.BoolOp):
        yield from _always(e.values[0])
    elif not isinstance(
        e, (ast.Lambda, ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp, ast.Compare)
    ):
        for x in ast.iter_child_nodes(e):
            yield from _always(x)


def _of_arrays(c: ast.ListComp) -> bool:
    """Whether c is over what a comprehension of ints isn't: those are over
    shapes (see Translator.comprehension)."""
    over = c.generators[0].iter
    if isinstance(over, ast.Call) and isinstance(over.func, ast.Name):
        if over.func.id == "range":
            return True
        over = over.args[0] if over.func.id == "enumerate" and over.args else over
    # not x.shape
    return isinstance(over, ast.Attribute) and over.attr != "shape"


def _simple(c: ast.ListComp) -> bool:
    """Whether it has one `for` and no `if`, and nothing in it has variables of
    its own."""
    own = (ast.Lambda, ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp, ast.NamedExpr)
    gen = c.generators[0]
    return (
        len(c.generators) == 1
        and not gen.ifs
        and not gen.is_async
        and not any(isinstance(n, own) for n in ast.walk(c) if n is not c)
    )


def _loop(name: str, c: ast.ListComp) -> list[ast.stmt]:
    gen = c.generators[0]
    bound = {n.id for n in ast.walk(gen.target) if isinstance(n, ast.Name)}

    class Renamed(ast.NodeTransformer):
        def visit_Name(self, node: ast.Name) -> ast.Name:
            if node.id in bound:
                node.id += " (item)"
            return node

    # only the variables are renamed, not what's gone over
    target, item = (Renamed().visit(copy.deepcopy(e)) for e in (gen.target, c.elt))

    def at(node: ast.AST, like: ast.AST) -> ast.AST:
        return ast.fix_missing_locations(ast.copy_location(node, like))

    empty = at(ast.Assign([ast.Name(name, ast.Store())], ast.List([], ast.Load())), c)
    append = ast.Attribute(ast.Name(name, ast.Load()), "append", ast.Load())
    add = at(ast.Expr(ast.Call(append, [item], [])), c.elt)
    return [empty, at(ast.For(target, gen.iter, [add], []), c)]
