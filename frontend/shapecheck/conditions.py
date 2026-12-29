"""Conditions on a module's settings, as the cases that a method is checked in.

A module often makes a layer only if a setting says so:

    self.up = nn.Linear(d, d_emb) if d_emb != 0 else None

What `self.up` is then depends on the condition, so a method that uses it is
checked once where `d_emb != 0` holds and once where it doesn't, like for a
flag. Each case assumes its condition. The conditions are comparisons of ints
that are fixed once the module is made, so one case or the other covers every
instance.

A condition has a key, which is the same for each way to write it, so that
`if d_emb > 0` in __init__ and `if self.d_emb >= 1` in forward agree."""

from __future__ import annotations

import ast
import copy
import re
from collections.abc import Callable

from . import ir
from .ir import Json

# a key that's a condition. No other flag's name has a space
CONDITION = re.compile(r"(.+) (==|<) (.+)", re.S)

SYMBOLS = {
    "operator.add": "+", "operator.sub": "-", "operator.mul": "*", "operator.floordiv": "//",
    "operator.mod": "%",
}  # fmt: skip


def show(t: Json, ints: set[str]) -> str | None:
    """A term over the instance dims ints, without spaces. None if it isn't one."""
    if t[0] == "Var":
        return t[1] if t[1] in ints else None
    if t[0] == "Lit":
        return str(t[1])
    if t[0] == "Call" and len(t[2]) == 2:
        op = t[1].split(" ")[0]
        parts = [show(a, ints) for a in t[2]]
        if None in parts:
            return None
        if op in ("builtins.min", "builtins.max"):
            return f"{op.split('.')[1]}({parts[0]},{parts[1]})"
        if op in SYMBOLS:
            return f"({parts[0]}{SYMBOLS[op]}{parts[1]})"
    return None


def canonical(c: Json, ints: set[str]) -> tuple[str, Json, bool] | None:
    """For a comparison of terms over ints: its key, the condition that the key
    stands for, and whether c is that or its negation."""
    if c[0] == "Not":
        inner = canonical(c[1], ints)
        return None if inner is None else (inner[0], inner[1], not inner[2])
    if c[0] not in ("Eq", "Lt", "Le"):
        return None
    op, a, b = c
    holds = True
    if op == "Eq" and a[0] == "Lit":
        a, b = b, a
    # a <= b is not b < a
    if op == "Le":
        op, a, b, holds = "Lt", b, a, False
    # x < n is not n - 1 < x, for ints
    if op == "Lt" and b[0] == "Lit" and a[0] != "Lit":
        a, b, holds = ir.Lit(b[1] - 1), a, not holds
    x, y = show(a, ints), show(b, ints)
    if x is None or y is None:
        return None
    return f"{x} {'==' if op == 'Eq' else '<'} {y}", ir.Compare(op, a, b), holds


def label(key: str, value: bool) -> str | None:
    """How a case is named, e.g. d_emb!=0. None if key isn't a condition."""
    m = CONDITION.fullmatch(key)
    if m is None:
        return None
    a, op, b = m.groups()
    if op == "==":
        return f"{a}{'=' if value else '!='}{b}"
    if re.fullmatch(r"-?\d+", a):
        return f"{b}{'>' if value else '<='}{a}"
    return f"{a}{'<' if value else '>='}{b}"


def possible(case: dict[str, bool]) -> bool:
    """Whether some ints meet a case's conditions, as far as comparing one term
    with numbers tells: not where x == 0 and 0 < x."""
    known: dict[str, list[tuple[str, int, bool]]] = {}
    for key, value in case.items():
        m = CONDITION.fullmatch(key)
        if m is None:
            continue
        a, op, b = m.groups()
        if op == "==" and re.fullmatch(r"-?\d+", b):
            known.setdefault(a, []).append((op, int(b), value))
        elif op == "<" and re.fullmatch(r"-?\d+", a):
            known.setdefault(b, []).append((op, int(a), value))
    for cs in known.values():
        # if any int does, one next to a number that's named does
        near = {n + d for _, n, _ in cs for d in (-1, 0, 1)}
        # x != 0, x != 1, ...: those further away do too
        near |= {min(near) - 1, max(near) + 1}
        if not any(all((x == n if op == "==" else n < x) == v for op, n, v in cs) for x in near):
            return False
    return True


class Branches(ast.NodeTransformer):
    """In __init__, self.f = A if c else B as an `if` with an assignment in each
    branch, where A or B makes a module; and self.f = self.g = None as two
    assignments."""

    def __init__(self, makes: Callable[[ast.expr], bool]):
        self.makes = makes

    def module(self, e: ast.expr) -> bool:
        if isinstance(e, ast.IfExp):
            return self.module(e.body) or self.module(e.orelse)
        return isinstance(e, ast.Call) and self.makes(e.func)

    def visit_FunctionDef(self, n: ast.FunctionDef) -> ast.AST:
        return n  # one inside __init__

    visit_Lambda = visit_ClassDef = visit_FunctionDef

    def visit_Assign(self, s: ast.Assign) -> ast.AST | list[ast.stmt]:
        if len(s.targets) > 1 and isinstance(s.value, ast.Constant):
            if all(isinstance(t, ast.Attribute) for t in s.targets):
                return [
                    ast.copy_location(ast.Assign([t], copy.copy(s.value)), s) for t in s.targets
                ]
        if len(s.targets) == 1 and isinstance(s.targets[0], ast.Attribute):
            return self.split(s.targets[0], s.value, s)
        return s

    def visit_AnnAssign(self, s: ast.AnnAssign) -> ast.AST | list[ast.stmt]:
        if s.value is None or not isinstance(s.target, ast.Attribute) or not self.module(s.value):
            return s
        return self.split(s.target, s.value, s)

    def split(self, target: ast.Attribute, value: ast.expr, s: ast.stmt) -> ast.stmt:
        if not (isinstance(value, ast.IfExp) and self.module(value)):
            return s if value is s.value else ast.copy_location(ast.Assign([target], value), s)
        body = self.split(copy.copy(target), value.body, s)
        orelse = self.split(copy.copy(target), value.orelse, s)
        return ast.copy_location(ast.If(value.test, [body], [orelse]), s)


def branched(init: ast.FunctionDef, makes: Callable[[ast.expr], bool]) -> ast.FunctionDef:
    """__init__, with the layers it may make in `if`s."""
    new = copy.copy(init)
    visitor = Branches(makes)
    new.body = []
    for s in copy.deepcopy(init.body):
        x = visitor.visit(s)
        new.body += x if isinstance(x, list) else [x]
    return new
