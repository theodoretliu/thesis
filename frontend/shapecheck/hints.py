"""Type hints for constructors that have none, from how the file calls them.

    class NeuralNet(nn.Module):
        def __init__(self, input_size, hidden_size, num_classes=10): ...

    NeuralNet(784, args.hidden)

input_size is given an int, and hidden_size one if --hidden has type=int, so the
constructor is checked as if it said so. This is only for files that say no shapes.
"""

from __future__ import annotations

import ast
from collections import defaultdict

Types = dict[str, "str | None"]  # a name's type, or None if it isn't one of these

NUMBERS = ("bool", "int", "float")
PARSED = "the arguments"  # what parser.parse_args() gives


def joined(types: list[str | None]) -> str | None:
    """What a parameter is that's given each of these."""
    if not types or None in types:
        return None
    if len(set(types)) == 1:
        return types[0]
    return "float" if set(types) == {"int", "float"} else None


def type_of(e: ast.expr, names: Types, options: Types) -> str | None:
    if isinstance(e, ast.Constant):
        return type(e.value).__name__ if type(e.value).__name__ in NUMBERS else None
    if isinstance(e, ast.Name):
        return names.get(e.id)
    if isinstance(e, ast.Attribute) and isinstance(e.value, ast.Name):
        return options.get(e.attr) if names.get(e.value.id) == PARSED else None
    if isinstance(e, ast.Call) and isinstance(e.func, ast.Attribute):
        return PARSED if e.func.attr == "parse_args" else None
    if isinstance(e, ast.UnaryOp):
        of = type_of(e.operand, names, options)
        return "bool" if isinstance(e.op, ast.Not) else of if of in ("int", "float") else None
    if isinstance(e, ast.BinOp):
        sides = [type_of(x, names, options) for x in (e.left, e.right)]
        if not set(sides) <= {"int", "float"}:
            return None
        return "float" if isinstance(e.op, (ast.Div, ast.Pow)) else joined(sides)
    if isinstance(e, ast.Call) and isinstance(e.func, ast.Name) and e.func.id in ("int", "len"):
        return "int"
    if isinstance(e, ast.Subscript) and isinstance(e.value, ast.Attribute):
        return "int" if e.value.attr == "shape" and not isinstance(e.slice, ast.Slice) else None
    return None


def options_of(tree: ast.Module) -> Types:
    """The arguments of the program: parser.add_argument("--hidden", type=int)."""
    found: dict[str, list[str | None]] = defaultdict(list)
    for n in ast.walk(tree):
        if not (isinstance(n, ast.Call) and isinstance(n.func, ast.Attribute)):
            continue
        flags = [a.value for a in n.args if isinstance(a, ast.Constant)]
        flags = [f for f in flags if isinstance(f, str)]
        if n.func.attr != "add_argument" or not flags:
            continue
        given = {k.arg: k.value for k in n.keywords}
        long = [f for f in flags if f.startswith("--")] or flags
        name = long[0].lstrip("-").replace("-", "_")
        if isinstance(given.get("dest"), ast.Constant):
            name = given["dest"].value
        action, kind = given.get("action"), given.get("type")
        if isinstance(action, ast.Constant) and action.value in ("store_true", "store_false"):
            found[name].append("bool")
        elif isinstance(kind, ast.Name) and "nargs" not in given and not_none(given):
            found[name].append(kind.id if kind.id in ("int", "float") else None)
        else:
            found[name].append(None)
    return {k: joined(v) for k, v in found.items()}


def not_none(given: dict[str | None, ast.expr]) -> bool:
    default = given.get("default", ast.Constant(None))
    return not (isinstance(default, ast.Constant) and default.value is None)


def assigned(stmts: list[ast.stmt], names: Types, options: Types) -> Types:
    """The names that statements give numbers, each time that they assign them."""
    found: dict[str, list[str | None]] = defaultdict(list)
    known = dict(names)
    todo = list(stmts)
    while todo:
        s = todo.pop(0)
        if isinstance(s, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
            found[s.name].append(None)
            continue
        plain = isinstance(s, ast.Assign) and all(isinstance(t, ast.Name) for t in s.targets)
        if plain:
            for t in s.targets:
                found[t.id].append(type_of(s.value, known, options))
                known[t.id] = joined(found[t.id])
        for n in ast.iter_child_nodes(s):
            if isinstance(n, (ast.stmt, ast.ExceptHandler)):
                todo.append(n)
            elif not plain:
                for x in ast.walk(n):
                    if isinstance(x, ast.Name) and not isinstance(x.ctx, ast.Load):
                        found[x.id].append(None)
    return {**names, **{k: joined(v) for k, v in found.items()}}


def infer(tree: ast.Module) -> set[str]:
    """Gives them to the constructors of the file's classes. The names of those that get
    some: nobody said that they work for every size, so one that doesn't isn't wrong."""
    inits: dict[str, ast.FunctionDef] = {}
    for c in tree.body:
        if isinstance(c, ast.ClassDef) and c.bases and not c.decorator_list:
            found = [m for m in c.body if isinstance(m, ast.FunctionDef) and m.name == "__init__"]
            if len(found) == 1 and not (found[0].args.vararg or found[0].args.kwarg):
                inits[c.name] = found[0]
    if not inits:
        return set()
    hinted = set()
    options = options_of(tree)
    parsed = {  # a function calls them what the program does
        t.id
        for s in ast.walk(tree)
        if isinstance(s, ast.Assign) and type_of(s.value, {}, {}) == PARSED
        for t in s.targets
        if isinstance(t, ast.Name)
    }
    top = assigned(tree.body, {}, options)

    def once() -> bool:
        """Goes over the calls, and says whether that found anything."""
        given: dict[ast.arg, list[str | None]] = defaultdict(list)

        def calls(node: ast.AST, names: Types) -> None:
            for n in ast.iter_child_nodes(node):
                if isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef, ast.Lambda)):
                    params = params_of(n)
                    own = {p.arg: hint(p) for p in params}
                    own.update({x: PARSED for x in own if x in parsed})
                    body = n.body if isinstance(n.body, list) else []
                    calls(n, assigned(body, {**names, **own}, options))
                    continue
                if isinstance(n, ast.Call) and isinstance(n.func, ast.Name) and n.func.id in inits:
                    params = params_of(inits[n.func.id])[1:]
                    by_name = {p.arg: p for p in params}
                    if any(isinstance(a, ast.Starred) for a in n.args) or any(
                        k.arg is None for k in n.keywords
                    ):
                        for p in params:
                            given[p].append(None)
                    for p, a in zip(params, n.args):
                        given[p].append(type_of(a, names, options))
                    for k in n.keywords:
                        if k.arg in by_name:
                            given[by_name[k.arg]].append(type_of(k.value, names, options))
                calls(n, names)

        calls(tree, top)
        new = False
        for name, init in inits.items():
            for p, default in with_defaults(init):
                if p.annotation is not None or p.arg == init.args.args[0].arg:
                    continue
                types = list(given[p])
                if default is not None:
                    types.append(type_of(default, top, options))
                t = joined(types)
                if t in NUMBERS:
                    p.annotation = ast.copy_location(ast.Name(t, ast.Load()), p)
                    hinted.add(name)
                    new = True
        return new

    while once():
        pass
    return hinted


def hint(p: ast.arg) -> str | None:
    a = p.annotation
    return a.id if isinstance(a, ast.Name) and a.id in NUMBERS else None


def params_of(f: ast.FunctionDef | ast.Lambda) -> list[ast.arg]:
    return [*f.args.posonlyargs, *f.args.args, *f.args.kwonlyargs]


def with_defaults(f: ast.FunctionDef) -> list[tuple[ast.arg, ast.expr | None]]:
    a = f.args
    first = [*a.posonlyargs, *a.args]
    pad: list[ast.expr | None] = [None] * (len(first) - len(a.defaults))
    return [*zip(first, [*pad, *a.defaults]), *zip(a.kwonlyargs, a.kw_defaults)]
