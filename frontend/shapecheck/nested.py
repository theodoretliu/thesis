"""Unpacking a tuple in a tuple, as two statements.

    out, (h, c) = self.lstm(x)

is out, both = self.lstm(x), and then h, c = both. No name in a program can be the one
that's added, which is what's written: "(h, c)".
"""

from __future__ import annotations

import ast


class Flat(ast.NodeTransformer):
    def visit_Assign(self, s: ast.Assign) -> ast.stmt | list[ast.stmt]:
        if len(s.targets) != 1 or not isinstance(s.targets[0], (ast.Tuple, ast.List)):
            return s
        return unpacked(s.targets[0], s.value, s)


def is_plain(target: ast.expr) -> bool:
    if isinstance(target, (ast.Tuple, ast.List)):
        return bool(target.elts) and all(map(is_plain, target.elts))
    return isinstance(target, ast.Name)


def unpacked(target: ast.expr, value: ast.expr, s: ast.Assign) -> ast.stmt | list[ast.stmt]:
    inner = [x for x in target.elts if isinstance(x, (ast.Tuple, ast.List))]
    if not inner or not is_plain(target):
        return s
    out: list[ast.stmt] = []
    names: list[ast.expr] = []
    for i, x in enumerate(target.elts):
        if not isinstance(x, (ast.Tuple, ast.List)):
            names.append(x)
            continue
        name = ast.unparse(x)
        if any(ast.unparse(y) == name for y in target.elts[:i]):
            name += f" {i}"
        names.append(ast.copy_location(ast.Name(name, ast.Store()), x))
        both = ast.copy_location(ast.Name(name, ast.Load()), x)
        rest = ast.copy_location(ast.Assign([x], both), s)
        more = unpacked(x, both, rest)
        out += more if isinstance(more, list) else [more]
    first = ast.copy_location(
        ast.Assign([ast.copy_location(ast.Tuple(names, ast.Store()), target)], value), s
    )
    return [first, *out]


def without_nested(tree: ast.Module) -> None:
    Flat().visit(tree)
