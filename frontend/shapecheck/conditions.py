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


OPERATORS = {
    ast.Add: "operator.add", ast.Sub: "operator.sub", ast.Mult: "operator.mul",
    ast.FloorDiv: "operator.floordiv", ast.Mod: "operator.mod",
}  # fmt: skip
COMPARISONS = {
    ast.Eq: "Eq", ast.NotEq: "Eq", ast.Lt: "Lt", ast.Gt: "Lt", ast.LtE: "Le", ast.GtE: "Le",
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


def _linear(t: Json, ints: set[str]) -> tuple[str | None, int, int] | None:
    """x, k and n, for a term that's k * x + n. x is None if k is 0."""
    if t[0] == "Var":
        return (t[1], 1, 0) if t[1] in ints else None
    if t[0] == "Lit":
        return None, 0, t[1]
    if t[0] != "Call" or len(t[2]) != 2:
        return None
    op = t[1].split(" ")[0]
    a, b = (_linear(x, ints) for x in t[2])
    if a is None or b is None or op not in ("operator.add", "operator.sub", "operator.mul"):
        return None
    if op == "operator.mul":
        if a[0] is not None:
            a, b = b, a
        return None if a[0] is not None else _term(b[0], a[2] * b[1], a[2] * b[2])
    if a[0] is not None and b[0] is not None and a[0] != b[0]:
        return None
    sign = 1 if op == "operator.add" else -1
    return _term(a[0] or b[0], a[1] + sign * b[1], a[2] + sign * b[2])


def _term(x: str | None, k: int, n: int) -> tuple[str | None, int, int]:
    return (x if k else None), k, n


def _solved(c: Json, ints: set[str]) -> tuple[str, Json, bool] | None:
    """canonical, for a comparison that only depends on one int: x == n, or
    n < x. So w == 4 * w is w == 0."""
    op, a, b = c
    found = _linear(ir.Call("operator.sub", [a, b]), ints)
    if found is None or found[0] is None:
        return None
    x, k, n = found  # k * x + n is compared with 0
    if op == "Eq":
        if n % k:
            return None  # it never holds
        return f"{x} == {-n // k}", ir.Compare("Eq", ir.Var(x), ir.Lit(-n // k)), True
    if op == "Le":
        n -= 1  # it's an int, so <= 0 is < 1
    # m < x, or not
    m = (-n + k - 1) // k - 1 if k > 0 else n // -k
    return f"{m} < {x}", ir.Compare("Lt", ir.Lit(m), ir.Var(x)), k < 0


def constant(c: Json, ints: set[str]) -> bool | None:
    """Whether a comparison holds for all ints, or none, like w == w. None if
    it depends on them, or on something else."""
    if c[0] == "Not":
        inner = constant(c[1], ints)
        return None if inner is None else not inner
    if c[0] not in ("Eq", "Lt", "Le"):
        return None
    op, a, b = c
    found = _linear(ir.Call("operator.sub", [a, b]), ints)
    if found is None or found[0] is not None:
        return None
    n = found[2]
    return n == 0 if op == "Eq" else n < 0 if op == "Lt" else n <= 0


def canonical(c: Json, ints: set[str]) -> tuple[str, Json, bool] | None:
    """For a comparison of terms over ints: its key, the condition that the key
    stands for, and whether c is that or its negation."""
    if c[0] == "Not":
        inner = canonical(c[1], ints)
        return None if inner is None else (inner[0], inner[1], not inner[2])
    if c[0] not in ("Eq", "Lt", "Le"):
        return None
    simple = _solved(c, ints)
    if simple is not None:
        return simple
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


def of_float(e: ast.Compare, floats: set[str]) -> tuple[str, ast.expr, bool] | None:
    """canonical, for a float compared with a number: p == 0.0, or 0.0 < p.
    Floats other than nan, which these comparisons take for greater or less."""
    op, a, b = type(e.ops[0]), e.left, e.comparators[0]
    if op not in COMPARISONS:
        return None

    def number(x: ast.expr) -> ast.expr | None:
        if isinstance(x, ast.Constant) and type(x.value) in (int, float):
            return ast.Constant(float(x.value))
        return x if isinstance(x, ast.Name) and x.id in floats else None

    a, b = number(a), number(b)
    if a is None or b is None or isinstance(a, ast.Constant) == isinstance(b, ast.Constant):
        return None
    if op in (ast.Eq, ast.NotEq):
        a, b = (b, a) if isinstance(a, ast.Constant) else (a, b)
        new, holds = ast.Compare(a, [ast.Eq()], [b]), op is ast.Eq
    else:
        if op in (ast.Gt, ast.GtE):
            a, b = b, a
        # a <= b is not b < a
        strict = op in (ast.Lt, ast.Gt)
        new = ast.Compare(a, [ast.Lt()], [b]) if strict else ast.Compare(b, [ast.Lt()], [a])
        holds = strict
    return ast.unparse(new), ast.fix_missing_locations(ast.copy_location(new, e)), holds


def of_test(
    e: ast.expr, ints: set[str], floats: set[str] = frozenset()
) -> tuple[str, ast.expr, bool] | None:
    """canonical, for an expression over the names in ints: a comparison, or an
    int that's true unless it's 0. Or a comparison of one of floats with a
    number."""

    def term(e: ast.expr) -> Json | None:
        if isinstance(e, ast.Name):
            return ir.Var(e.id)
        if isinstance(e, ast.Constant) and type(e.value) is int:
            return ir.Lit(e.value)
        if isinstance(e, ast.BinOp) and type(e.op) in OPERATORS:
            parts = term(e.left), term(e.right)
            return None if None in parts else ir.Call(OPERATORS[type(e.op)], list(parts))
        if isinstance(e, ast.Call) and isinstance(e.func, ast.Name) and len(e.args) == 2:
            if e.func.id in ("min", "max") and not e.keywords:
                parts = [term(x) for x in e.args]
                return None if None in parts else ir.Call(f"builtins.{e.func.id}", parts)
        return None

    if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.Not):
        inner = of_test(e.operand, ints, floats)
        return None if inner is None else (inner[0], inner[1], not inner[2])
    if isinstance(e, ast.Compare) and len(e.ops) == 1 and floats:
        found = of_float(e, floats)
        if found is not None:
            return found
    if isinstance(e, ast.Compare) and len(e.ops) == 1 and type(e.ops[0]) in COMPARISONS:
        op, a, b = type(e.ops[0]), term(e.left), term(e.comparators[0])
        if a is None or b is None:
            return None
        if op in (ast.Gt, ast.GtE):
            a, b = b, a
        test = ir.Compare(COMPARISONS[op], a, b)
        found = canonical(ir.Not(test) if op is ast.NotEq else test, ints)
    else:
        a = term(e)
        if a is None or a[0] == "Lit":
            return None
        found = canonical(ir.Not(ir.Compare("Eq", a, ir.Lit(0))), ints)
    if found is None:
        return None

    def written(t: Json) -> ast.expr:
        if t[0] == "Var":
            return ast.Name(t[1], ast.Load())
        if t[0] == "Lit":
            return ast.Constant(t[1])
        if t[1].startswith("builtins."):
            f = ast.Name(t[1].partition(".")[2], ast.Load())
            return ast.Call(f, [written(x) for x in t[2]], [])
        op = next(k for k, v in OPERATORS.items() if v == t[1])
        return ast.BinOp(written(t[2][0]), op(), written(t[2][1]))

    key, (op, a, b), holds = found
    test = ast.Compare(written(a), [ast.Eq() if op == "Eq" else ast.Lt()], [written(b)])
    return key, ast.fix_missing_locations(ast.copy_location(test, e)), holds


def implied(key: str, case: dict[str, bool]) -> bool | None:
    """Whether the condition key holds in a case, if what the case says of
    others settles it: not 0 < x, where x == 0."""
    if key in case:
        return case[key]
    for value in (True, False):
        if not possible({**case, key: not value}):
            return value
    return None


def label(key: str, value: bool) -> str | None:
    """How a case is named, e.g. d_emb!=0. None if key isn't a condition."""
    m = CONDITION.fullmatch(key)
    if m is None:
        return None
    a, op, b = m.groups()
    if op == "==":
        return f"{a}{'=' if value else '!='}{b}"
    if re.fullmatch(r"-?[\d.]+", a):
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
    branch, where A or B makes a module; and self.f = self.g = None, and
    self.f, self.g = a, b, as two assignments."""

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
        if len(s.targets) == 1 and one_by_one(s.targets[0], s.value):
            return [
                self.split(t, v, ast.copy_location(ast.Assign([t], v), s))
                for t, v in zip(s.targets[0].elts, s.value.elts)
            ]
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


def one_by_one(target: ast.expr, value: ast.expr) -> bool:
    """Whether self.f, self.g = a, b may assign one after the other: it does if
    a and b don't read self.f or self.g, themselves or in a method."""
    if not (isinstance(target, ast.Tuple) and isinstance(value, ast.Tuple)):
        return False
    if len(target.elts) != len(value.elts):
        return False
    fields = set()
    for t in target.elts:
        if not (isinstance(t, ast.Attribute) and isinstance(t.value, ast.Name)):
            return False
        fields.add((t.value.id, t.attr))
    objects = {x for x, _ in fields}
    reads = [n for v in value.elts for n in ast.walk(v)]
    if any(isinstance(n, (ast.Starred, ast.NamedExpr)) for n in reads):
        return False
    called = {id(n.func) for n in reads if isinstance(n, ast.Call)}
    # self may only be read as self.x, for another x that isn't called
    known = {
        id(n.value)
        for n in reads
        if isinstance(n, ast.Attribute)
        and isinstance(n.value, ast.Name)
        and (n.value.id, n.attr) not in fields
        and id(n) not in called
    }
    return all(id(n) in known for n in reads if isinstance(n, ast.Name) and n.id in objects)


def branched(init: ast.FunctionDef, makes: Callable[[ast.expr], bool]) -> ast.FunctionDef:
    """__init__, with the layers it may make in `if`s."""
    new = copy.copy(init)
    visitor = Branches(makes)
    new.body = []
    for s in copy.deepcopy(init.body):
        x = visitor.visit(s)
        new.body += x if isinstance(x, list) else [x]
    return new
