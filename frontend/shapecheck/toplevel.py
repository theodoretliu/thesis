"""The code at the top level of a file, which runs when the file does.

It's checked like the body of a function that nothing calls, and `if __name__ ==
"__main__":` is taken to hold. A script has much that isn't about shapes, so a
statement that isn't supported is skipped, and not an error. What it assigns isn't
known then, so the statements that use that are skipped too, and a note says which
lines were. What's an error in the others is one whatever the skipped ones do.

A number or a string that a name is given once, at the top level, is read as that
where a function uses the name.
"""

from __future__ import annotations

import ast
import builtins
import copy
from collections.abc import Callable, Iterable

NAME = "the top level"
DEFINITIONS = (ast.Import, ast.ImportFrom, ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)
# methods that don't change what a module is made of
HARMLESS = {
    "parameters", "named_parameters", "state_dict", "load_state_dict", "train", "eval", "to",
    "cuda", "cpu", "zero_grad", "modules", "named_modules", "children", "buffers",
}  # fmt: skip


def is_main(test: ast.expr) -> bool:
    return ast.unparse(test) in ("__name__ == '__main__'", "'__main__' == __name__")


def dynamic(tree: ast.AST) -> bool:
    """Whether code may change the file's names in ways that can't be read."""
    return uses(tree, {"exec", "eval", "globals", "setattr", "vars"})


def dynamic_names(tree: ast.AST) -> bool:
    """The same, but for vars(args), which is read more often than it's changed."""
    return uses(tree, {"exec", "eval", "globals", "setattr"})


def uses(tree: ast.AST, builtin: set[str]) -> bool:
    return any(isinstance(n, ast.Name) and n.id in builtin for n in ast.walk(tree))


def function(tree: ast.Module) -> ast.FunctionDef | None:
    """The function that runs the top level, or None if there's nothing to run,
    or a function assigns one of its names."""
    if any(isinstance(n, ast.Global) for n in ast.walk(tree)):
        return None
    body: list[ast.stmt] = []
    for s in tree.body:
        if isinstance(s, ast.If) and is_main(s.test):
            body += s.body
        elif not isinstance(s, DEFINITIONS):
            body.append(s)
    body = [s for s in body if not (isinstance(s, ast.Expr) and isinstance(s.value, ast.Constant))]
    if not body:
        return None
    fn = ast.FunctionDef(
        name=NAME,
        args=ast.arguments(
            posonlyargs=[], args=[], vararg=None, kwonlyargs=[], kw_defaults=[], kwarg=None,
            defaults=[],
        ),
        body=body,
        decorator_list=[],
        returns=ast.Constant(None),
    )  # fmt: skip
    ast.copy_location(fn, body[0])
    ast.copy_location(fn.returns, body[0])
    return fn


def skipped(s: ast.stmt, message: str) -> ast.stmt:
    """A statement to skip in place of s."""
    new = ast.copy_location(ast.Pass(), s)
    new.skipped = (s, message)
    return new


def leaves_loop(s: ast.AST) -> bool:
    """Whether s may break out of or continue a loop around it."""
    if isinstance(s, (ast.Break, ast.Continue)):
        return True
    if isinstance(s, (ast.For, ast.While)):
        return any(map(leaves_loop, s.orelse))
    return any(map(leaves_loop, ast.iter_child_nodes(s)))


def may_stop(s: ast.stmt) -> bool:
    """Whether the program may end in s, so that what follows it relies on
    that it didn't."""
    return any(
        isinstance(n, (ast.Assert, ast.Raise, ast.Return))
        or (isinstance(n, ast.Call) and last_name(n.func) in ("exit", "quit", "_exit"))
        for n in ast.walk(s)
    )


def last_name(f: ast.expr) -> str | None:
    return f.attr if isinstance(f, ast.Attribute) else getattr(f, "id", None)


def names(s: ast.AST) -> set[str]:
    return {n.id for n in ast.walk(s) if isinstance(n, ast.Name)}


def stored(s: ast.AST) -> set[str]:
    """The names that s assigns or deletes."""
    out = {n.id for n in ast.walk(s) if isinstance(n, ast.Name) and not is_load(n)}
    for n in ast.walk(s):
        if isinstance(n, (ast.FunctionDef, ast.ClassDef)):
            out.add(n.name)
        elif isinstance(n, ast.ExceptHandler) and n.name:
            out.add(n.name)
        elif isinstance(n, (ast.Import, ast.ImportFrom)):
            out |= {a.asname or a.name.split(".")[0] for a in n.names}
    return out


def visible(tree: ast.Module) -> set[str]:
    """The names that functions can read, of those that the file defines."""
    defined = [s.name for s in tree.body if isinstance(s, DEFINITIONS[2:])]
    rest = [s for s in tree.body if not isinstance(s, DEFINITIONS[2:])]
    return {*defined, *(x for s in rest for x in stored(s))}


def everything(tree: ast.Module) -> set[str] | None:
    """Every name that some code in the file gives a value, or None if it can't
    be read which."""
    if dynamic(tree) or any(isinstance(n, ast.alias) and n.name == "*" for n in ast.walk(tree)):
        return None
    args = {n.arg for n in ast.walk(tree) if isinstance(n, ast.arg)}
    return stored(tree) | args | {*dir(builtins), "__file__", "__name__", "__doc__", "__class__"}


def is_load(n: ast.Name) -> bool:
    return isinstance(n.ctx, ast.Load)


def sets_part(s: ast.AST) -> bool:
    """Whether s assigns an attribute or an item of something."""
    return any(
        isinstance(n, (ast.Attribute, ast.Subscript)) and not isinstance(n.ctx, ast.Load)
        for n in ast.walk(s)
    )


def exposed(s: ast.AST) -> set[str]:
    """The names whose objects s may change: those it uses in any way but to
    call them, read a field, print them, or call a method in HARMLESS."""
    harmless = set()
    for n in ast.walk(s):
        if isinstance(n, ast.Call):
            harmless.add(id(n.func))
            if isinstance(n.func, ast.Attribute):
                if n.func.attr in HARMLESS:
                    harmless.add(id(n.func.value))
            elif last_name(n.func) in ("print", "len", "type", "id"):
                harmless |= {id(a) for a in n.args}
    called = {id(n.func) for n in ast.walk(s) if isinstance(n, ast.Call)}
    for n in ast.walk(s):
        if isinstance(n, ast.Attribute) and isinstance(n.ctx, ast.Load) and id(n) not in called:
            harmless.add(id(n.value))
    return {n.id for n in ast.walk(s) if isinstance(n, ast.Name) and id(n) not in harmless}


def lines(numbers: Iterable[tuple[int, int]]) -> str:
    """The lines of some statements, each from a first to a last one."""
    all_lines = sorted({n for a, b in numbers for n in range(a, b + 1)})
    runs: list[list[int]] = []
    for n in all_lines:
        if runs and n == runs[-1][1] + 1:
            runs[-1][1] = n
        else:
            runs.append([n, n])
    text = ", ".join(str(a) if a == b else f"{a}-{b}" for a, b in runs)
    return f"line{'' if len(all_lines) == 1 else 's'} {text}"


def undefined(tree: ast.Module, given: Iterable[str] = ()) -> list[ast.Name]:
    """The first use of each name that the top level uses before anything
    could have defined it. That's an error whatever else is skipped. Or the same for
    a function's body, where the names in given are defined."""
    if dynamic(tree) or any(
        isinstance(n, ast.Global) or (isinstance(n, ast.alias) and n.name == "*")
        for n in ast.walk(tree)
    ):
        return []
    known = {*dir(builtins), "__file__", "__name__", "__doc__", "__spec__", "__annotations__"}
    known.update(given)
    out: dict[str, ast.Name] = {}

    def bound(s: ast.AST) -> set[str]:
        """What s assigns, without the variables of its comprehensions."""
        gens = [g for g in ast.walk(s) if isinstance(g, ast.comprehension)]
        own = {id(n) for g in gens for n in ast.walk(g.target)}
        new = {n.id for n in ast.walk(s) if isinstance(n, ast.Name) and id(n) in own}
        kept = {
            n.id
            for n in ast.walk(s)
            if isinstance(n, ast.Name) and not is_load(n) and id(n) not in own
        }
        return (stored(s) - new) | kept

    def use(e: ast.AST, own: set[str]) -> None:
        if isinstance(e, ast.Name) and is_load(e) and e.id not in known | own:
            out.setdefault(e.id, e)
        if isinstance(e, ast.Lambda):
            return  # it may be called later
        if isinstance(e, (ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)):
            own = own | {x for g in e.generators for x in stored(g.target)}
        for child in ast.iter_child_nodes(e):
            use(child, own)

    def run(stmts: list[ast.stmt]) -> None:
        for s in stmts:
            if isinstance(s, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
                known.add(s.name)
                continue
            if isinstance(s, (ast.For, ast.While, ast.With, ast.If)):
                # a loop's iterable is evaluated before its target is bound
                fields = sorted(ast.iter_fields(s), key=lambda f: f[0] != "iter")
                for name, x in fields:
                    if name not in ("body", "orelse"):
                        for e in x if isinstance(x, list) else [x]:
                            if isinstance(e, ast.AST):
                                use(e, set())
                                known.update(bound(e))
                run(s.body)
                run(getattr(s, "orelse", []))
                continue
            if isinstance(s, DEFINITIONS) or type(s).__name__ in ("Try", "TryStar", "Match"):
                known.update(bound(s))
                continue
            # (x := f()) may come later in s than where it's used
            known.update(
                n.target.id
                for n in ast.walk(s)
                if isinstance(n, ast.NamedExpr) and isinstance(n.target, ast.Name)
            )
            # an annotation may not be evaluated
            for e in [s.value] if isinstance(s, ast.AnnAssign) else [s]:
                if e is not None:
                    use(e, set())
            if isinstance(s, ast.AugAssign) and isinstance(s.target, ast.Name):
                use(ast.copy_location(ast.Name(s.target.id, ast.Load()), s), set())
            known.update(bound(s))

    run(tree.body)
    return list(out.values())


# ---- constants that functions use ----

ARITHMETIC: dict[type, Callable] = {
    ast.Add: lambda a, b: a + b,
    ast.Sub: lambda a, b: a - b,
    ast.Mult: lambda a, b: a * b,
    ast.FloorDiv: lambda a, b: a // b,
    ast.Mod: lambda a, b: a % b,
    ast.Div: lambda a, b: a / b,
}
NUMBERS = (int, float)


def value(e: ast.expr, known: dict[str, object]) -> object | None:
    """e's value, if it's a number, a bool or a string that's written out, or
    arithmetic on numbers."""
    if isinstance(e, ast.Constant):
        return e.value if type(e.value) in (int, float, bool, str) else None
    if isinstance(e, ast.Name):
        return known.get(e.id)
    if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.USub):
        x = value(e.operand, known)
        return -x if type(x) in NUMBERS else None
    if isinstance(e, ast.BinOp) and type(e.op) in ARITHMETIC:
        a, b = value(e.left, known), value(e.right, known)
        if type(a) in NUMBERS and type(b) in NUMBERS:
            try:
                return ARITHMETIC[type(e.op)](a, b)
            except (ArithmeticError, ValueError):
                return None
    return None


def constants(tree: ast.Module, bound: dict[str, int]) -> dict[str, object]:
    """The names at the top level that are only ever one number or string.
    bound is how many times each is assigned."""
    out: dict[str, object] = {}
    if dynamic(tree):
        return out
    for s in tree.body:
        target = None
        if isinstance(s, ast.Assign) and len(s.targets) == 1:
            target = s.targets[0]
        elif isinstance(s, ast.AnnAssign) and s.value is not None:
            target = s.target
        if isinstance(target, ast.Name) and bound.get(target.id) == 1:
            v = value(s.value, out)
            if v is not None:
                out[target.id] = v
    return out


def inlined(tree: ast.Module, known: dict[str, object]) -> ast.Module:
    """The program, where functions have the constants' values in place of
    their names."""

    class Inline(ast.NodeTransformer):
        def __init__(self, own: set[str]):
            self.own = own

        def visit_Name(self, n: ast.Name) -> ast.AST:
            if is_load(n) and n.id in known and n.id not in self.own:
                return ast.copy_location(ast.Constant(known[n.id]), n)
            return n

        def visit_FunctionDef(self, n: ast.FunctionDef) -> ast.AST:
            args = n.args
            own = stored(n) | {
                a.arg
                for a in [*args.posonlyargs, *args.args, *args.kwonlyargs, args.vararg, args.kwarg]
                if a is not None
            }
            inner = Inline(self.own | own)
            n.body = [inner.visit(s) for s in n.body]
            args.defaults = [self.visit(d) for d in args.defaults]
            args.kw_defaults = [d and self.visit(d) for d in args.kw_defaults]
            return n

        def visit_ClassDef(self, n: ast.ClassDef) -> ast.AST:
            # a method doesn't see the class's own names
            own = {x for s in n.body if not isinstance(s, DEFINITIONS) for x in stored(s)}
            inner = Inline(self.own | own)
            n.body = [(self if isinstance(s, ast.FunctionDef) else inner).visit(s) for s in n.body]
            return n

    if not known:
        return tree
    new = copy.copy(tree)
    new.body = [
        Inline(set()).visit(copy.deepcopy(s))
        if isinstance(s, (ast.FunctionDef, ast.ClassDef)) and names(s) & known.keys()
        else s
        for s in tree.body
    ]
    return new
