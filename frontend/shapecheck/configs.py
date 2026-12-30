"""What a dataclass's __post_init__ leaves in its fields.

A config is only seen once it's built, so a field stands for its value after
__post_init__. That may add fields, replace a None or an "auto" by a number,
and assert things:

    def __post_init__(self):
        self.d_inner = int(self.expand * self.d_model)     # an int field
        if self.dt_rank == "auto":
            self.dt_rank = math.ceil(self.d_model / 16)    # now always an int
        assert self.d_model % self.n_head == 0             # true of any config

So this gives each field's kind afterwards, and the facts about the fields
that hold of every config."""

from __future__ import annotations

import ast
import copy
import math
import operator
from collections.abc import Callable, Iterable

from .signatures import is_none, optional_inner

Kinds = dict[str, str]  # field -> its kind, see ConfigClass

OR_STR = "|str"  # a number or a string, like Union[int, str]
LOCAL = "local "  # and then its name: a variable of __post_init__, among the fields
TO_INT = ("int", "len", "round")
MATH = ("floor", "ceil", "gcd", "isqrt", "prod")


def number_or_str(ann: ast.expr) -> str | None:
    """int|str for Union[int, str] or int | str: a number that may be given
    as a string like "auto"."""
    if isinstance(ann, ast.Subscript) and isinstance(ann.value, (ast.Name, ast.Attribute)):
        name = ann.value.id if isinstance(ann.value, ast.Name) else ann.value.attr
        elts = ann.slice.elts if name == "Union" and isinstance(ann.slice, ast.Tuple) else []
    elif isinstance(ann, ast.BinOp) and isinstance(ann.op, ast.BitOr):
        elts = [ann.left, ann.right]
    else:
        return None
    names = {e.id for e in elts if isinstance(e, ast.Name)}
    if len(elts) != 2 or len(names) != 2 or "str" not in names or optional_inner(ann) is not None:
        return None
    (number,) = names - {"str"}
    return number + OR_STR if number in ("int", "float") else None


class PostInit:
    """Runs __post_init__ on the fields' kinds."""

    def __init__(self, init: ast.FunctionDef, kinds: Kinds, methods: dict[str, ast.FunctionDef]):
        self.self_name = init.args.args[0].arg
        self.methods = methods
        # a fact, and the fields it's about, while they keep their values
        self.facts: list[tuple[ast.expr, set[str]]] = []
        after, _ = self.run(init.body, dict(kinds), top=True)
        self.kinds = {f: k for f, k in after.items() if not f.startswith(LOCAL)}

    def field(self, e: ast.AST) -> str | None:
        """f, for self.f."""
        if isinstance(e, ast.Attribute) and isinstance(e.value, ast.Name):
            return e.attr if e.value.id == self.self_name else None
        return None

    def fields(self, e: ast.AST) -> set[str]:
        return {f for n in ast.walk(e) if (f := self.field(n)) is not None}

    def about_fields(self, e: ast.expr) -> bool:
        """Whether e's value depends on nothing but the fields: a local's name
        could be anything where the fact is stated."""
        ok = {self.self_name, "int", "min", "max", "math"}
        return all(n.id in ok for n in ast.walk(e) if isinstance(n, ast.Name))

    def kind(self, e: ast.expr, kinds: Kinds) -> str:
        """The kind of e's value, or "other"."""

        def both(es: Iterable[ast.expr]) -> str:
            return join({self.kind(x, kinds) for x in es})

        if isinstance(e, ast.Constant):
            return {bool: "bool", int: "int", float: "float"}.get(type(e.value), "other")
        if (f := self.field(e)) is not None:
            return kinds.get(f, "other")
        if isinstance(e, ast.Name):
            return kinds.get(LOCAL + e.id, "other")
        if isinstance(e, (ast.Compare, ast.UnaryOp)) and (
            isinstance(e, ast.Compare) or isinstance(e.op, ast.Not)
        ):
            return "bool"
        if isinstance(e, ast.UnaryOp):
            return self.kind(e.operand, kinds)
        if isinstance(e, ast.IfExp):
            return join({
                self.kind(e.body, self.given(e.test, True, kinds)),
                self.kind(e.orelse, self.given(e.test, False, kinds)),
            })  # fmt: skip
        if isinstance(e, ast.BoolOp) and isinstance(e.op, ast.Or) and len(e.values) == 2:
            # n or m: n is only used if it's true, so not None
            a, b = (self.kind(x, kinds) for x in e.values)
            return join({a.removesuffix("?"), b})
        if isinstance(e, ast.BinOp):
            k = both([e.left, e.right])
            if k not in ("int", "float"):
                return "other"
            if isinstance(e.op, ast.Pow) and not isinstance(e.right, ast.Constant):
                return "other"  # an int or, for a negative power, a float
            return "float" if isinstance(e.op, ast.Div) else k
        if isinstance(e, ast.Call):
            f = e.func
            if isinstance(f, ast.Name) and f.id in TO_INT and len(e.args) == 1:
                return "int"
            if isinstance(f, ast.Name) and f.id in ("min", "max") and len(e.args) > 1:
                return both(e.args)
            if isinstance(f, ast.Name) and f.id in ("float", "bool"):
                return f.id
            if isinstance(f, ast.Attribute) and isinstance(f.value, ast.Name):
                if f.value.id == "math":
                    return "int" if f.attr in MATH[:4] else "float"
        return "other"

    def given(self, test: ast.expr, value: bool, kinds: Kinds) -> Kinds:
        """The kinds where a test has this value: a field that isn't None is a
        number, and so is one that isn't a certain string. (It could be another
        string, but then the arithmetic on it fails.)"""
        if isinstance(test, ast.UnaryOp) and isinstance(test.op, ast.Not):
            return self.given(test.operand, not value, kinds)
        if isinstance(test, ast.BoolOp):
            # all are true, or all are false
            if value == isinstance(test.op, ast.And):
                for t in test.values:
                    kinds = self.given(t, value, kinds)
            return kinds
        f = self.field(test)
        if f is not None and value and kinds.get(f, "").endswith("?"):
            return {**kinds, f: kinds[f][:-1]}  # if self.f:
        if not (isinstance(test, ast.Compare) and len(test.ops) == 1):
            return kinds
        f, op, other = self.field(test.left), test.ops[0], test.comparators[0]
        k = kinds.get(f, "") if f is not None else ""
        same = isinstance(op, (ast.Is, ast.Eq))
        if not same and not isinstance(op, (ast.IsNot, ast.NotEq)):
            return kinds
        if same != value:
            if is_none(other) and k.endswith("?"):
                return {**kinds, f: k[:-1]}
            if k.endswith(OR_STR) and isinstance(other, ast.Constant) and type(other.value) is str:
                return {**kinds, f: k.removesuffix(OR_STR)}
        return kinds

    def exact(self, e: ast.expr, kinds: Kinds) -> ast.expr:
        """e without the calls of int that do nothing: int(2 * self.d)."""
        while (
            isinstance(e, ast.Call)
            and isinstance(e.func, ast.Name)
            and e.func.id == "int"
            and len(e.args) == 1
            and self.kind(e.args[0], kinds) == "int"
        ):
            e = e.args[0]
        return e

    def changed(self, name: str) -> None:
        self.facts = [(e, fs) for e, fs in self.facts if name not in fs]

    def state(self, e: ast.expr) -> None:
        """e is true from here on."""
        if self.about_fields(e):
            self.facts.append((e, self.fields(e)))

    def run(self, stmts: list[ast.stmt], kinds: Kinds, top: bool) -> tuple[Kinds, bool]:
        """The kinds after the statements, and whether they return or raise.
        top is whether they always run."""
        for i, s in enumerate(stmts):
            if isinstance(s, (ast.Return, ast.Raise)):
                return kinds, True
            if isinstance(s, ast.Assert):
                kinds = self.given(s.test, True, kinds)
                if top:
                    self.state(s.test)
                continue
            if isinstance(s, ast.If):
                a, a_ends = self.run(s.body, self.given(s.test, True, kinds), False)
                b, b_ends = self.run(s.orelse, self.given(s.test, False, kinds), False)
                if a_ends and b_ends:
                    return kinds, True
                raises = len(s.body) == 1 and isinstance(s.body[0], ast.Raise)
                if a_ends and raises and top and not s.orelse:
                    # if self.n % self.h != 0: raise ...
                    self.state(ast.copy_location(ast.UnaryOp(ast.Not(), s.test), s.test))
                elif a_ends or b_ends:
                    top = False  # it may have returned, so what follows may not run
                    if any(isinstance(n, ast.Return) for n in ast.walk(s)):
                        # and then the fields are as they are here
                        after, ends = self.run(stmts[i + 1 :], dict(b if a_ends else a), False)
                        here = a if a_ends else b
                        return (here if ends else join_kinds(here, after)), False
                kinds = b if a_ends else a if b_ends else join_kinds(a, b)
                continue
            target, value = assignment(s, self.self_name)
            if isinstance(target, ast.Name) and value is not None:
                k = self.kind(self.exact(value, kinds), kinds)
                kinds = {**self.unknown(s, kinds), LOCAL + target.id: k}
                continue
            f = None if target is None else self.field(target)
            if f is None or value is None:
                kinds = self.unknown(s, kinds)
                continue
            value = self.exact(value, kinds)
            k = self.kind(value, kinds)
            self.changed(f)
            kinds = {**kinds, f: k}
            if top and k == "int" and f not in self.fields(value):
                eq = ast.Compare(
                    ast.Attribute(ast.Name(self.self_name, ast.Load()), f, ast.Load()),
                    [ast.Eq()],
                    [value],
                )
                self.state(ast.fix_missing_locations(ast.copy_location(eq, s)))
        return kinds, False

    def unknown(self, s: ast.stmt, kinds: Kinds, seen: frozenset[str] = frozenset()) -> Kinds:
        """A statement that isn't modeled may do anything to the fields it, or
        a method it calls, assigns."""
        for n in ast.walk(s):
            if isinstance(n, ast.Name) and not isinstance(n.ctx, ast.Load):
                kinds = {**kinds, LOCAL + n.id: "other"}
            f = self.field(n)
            if f is not None and isinstance(n.ctx, (ast.Store, ast.Del)):
                self.changed(f)
                kinds = {**kinds, f: "other"}
            if f in self.methods and f not in seen and isinstance(n.ctx, ast.Load):
                for x in self.methods[f].body:
                    kinds = self.unknown(x, kinds, seen | {f})
            if isinstance(n, ast.Call):
                args = [*n.args, *(k.value for k in n.keywords)]
                inherited = isinstance(n.func, ast.Name) and n.func.id == "super"
                if inherited or any(
                    isinstance(x, ast.Name) and x.id == self.self_name for x in args
                ):
                    # setattr(self, name, value), a function that may do so, or
                    # the parent's __post_init__
                    self.facts = []
                    kinds = dict.fromkeys(kinds, "other")
        return kinds


def assignment(s: ast.stmt, self_name: str) -> tuple[ast.expr | None, ast.expr | None]:
    """The target and value of target = value, target += value, or
    object.__setattr__(self, "f", value), which a frozen dataclass needs."""
    if isinstance(s, ast.Assign) and len(s.targets) == 1:
        return s.targets[0], s.value
    if isinstance(s, ast.AnnAssign):
        return s.target, s.value
    if isinstance(s, ast.AugAssign) and isinstance(s.target, ast.Attribute):
        x = ast.copy_location(ast.Attribute(s.target.value, s.target.attr, ast.Load()), s)
        return s.target, ast.copy_location(ast.BinOp(x, s.op, s.value), s)
    if (
        isinstance(s, ast.Expr)
        and isinstance(s.value, ast.Call)
        and ast.unparse(s.value.func) == "object.__setattr__"
        and len(s.value.args) == 3
        and isinstance(s.value.args[0], ast.Name)
        and s.value.args[0].id == self_name
        and isinstance(s.value.args[1], ast.Constant)
    ):
        me, name, value = s.value.args
        return ast.copy_location(ast.Attribute(me, name.value, ast.Store()), s), value
    return None, None


def join(kinds: set[str]) -> str:
    """The kind of a value that has one of these."""
    if len(kinds) == 1:
        return next(iter(kinds))
    if kinds <= {"int", "bool"}:
        return "int"
    return "float" if kinds <= {"int", "bool", "float"} else "other"


def join_kinds(a: Kinds, b: Kinds) -> Kinds:
    """The kinds after an `if`. A field that only one branch adds may not be
    there at all."""
    return {f: join({a.get(f, "other"), b.get(f, "other")}) for f in {**a, **b}}


def dataclass_fields(node: ast.ClassDef) -> tuple[list[tuple[str, ast.expr | None, bool]], str]:
    """The parameters of a dataclass's constructor, each with its default and
    whether it's keyword-only, and why they aren't known, if they aren't."""
    problem = ""
    if node.bases or node.keywords:
        problem = "it has a base class"
    if any(isinstance(s, ast.FunctionDef) and s.name in ("__init__", "__new__") for s in node.body):
        problem = "it has an `__init__` of its own"
    keyword = False
    for d in node.decorator_list:
        for k in d.keywords if isinstance(d, ast.Call) else []:
            if k.arg == "kw_only":
                keyword = not (isinstance(k.value, ast.Constant) and k.value.value is False)
            elif k.arg == "init" or k.arg is None:
                problem = f"it's a `@{ast.unparse(d)}`"
    out: list[tuple[str, ast.expr | None, bool]] = []
    for s in node.body:
        if not (isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name)):
            continue
        name, default, only = s.target.id, s.value, keyword
        ann = ast.unparse(s.annotation)
        if "ClassVar" in ann or "InitVar" in ann or "KW_ONLY" in ann:
            problem = f"`{name}` is a `{ann}`"
        if (
            isinstance(default, ast.Call)
            and ast.unparse(default.func).rpartition(".")[2] == "field"
        ):
            given = {k.arg: k.value for k in default.keywords}
            default = given.get("default")
            if "default_factory" in given:
                default = ast.copy_location(ast.Call(given["default_factory"], [], []), s)
            if "init" in given or None in given:
                problem = f"`{name}` is a `{ast.unparse(s.value)}`"
            if "kw_only" in given:
                k = given["kw_only"]
                only = not (isinstance(k, ast.Constant) and k.value is False)
        out.append((name, default, only))
    return out, problem


def constant(e: ast.expr | None) -> ast.Constant | None:
    """e's value, if it's a number, a string, a bool or None, written out."""
    if isinstance(e, ast.Constant):
        return e
    if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.USub):
        x = constant(e.operand)
        if x is not None and type(x.value) in (int, float):
            return ast.copy_location(ast.Constant(-x.value), e)
    return None


class Unmodeled(Exception):
    """Something in __post_init__ that isn't followed."""


def moved(node: ast.AST, call: ast.Call) -> ast.AST:
    """A copy of some of the class's code, for the call that runs it: errors in
    it are about the call, and show what's written in the class."""
    node = copy.deepcopy(node)
    for n in ast.walk(node):
        if isinstance(n, (ast.expr, ast.stmt)):
            n.shown = ast.unparse(n).splitlines()[0]
            if isinstance(n, ast.stmt):
                n.shown = f"{ast.unparse(call)}: {n.shown}"
    for n in ast.walk(node):
        if isinstance(n, (ast.expr, ast.stmt)):
            ast.copy_location(n, call)
    return node


def like(new, old):
    """new, at old's place in the source, and shown like it."""
    if hasattr(old, "shown") and not hasattr(new, "shown"):
        new.shown = old.shown
    return ast.copy_location(new, old)


class Building:
    """__post_init__'s statements for a config that's being made, with the
    fields as variables. A field whose value is written out is that value, so a
    test like `self.rank == "auto"` is decided here."""

    def __init__(self, label: str, others: set[str]):
        self.label = label
        self.others = others  # fields whose values aren't followed
        self.known: dict[str, ast.Constant] = {}
        self.assigned: set[str] = set()  # the fields that are variables
        self.names: set[str] = set()  # those of __post_init__'s own variables

    def variable(self, field: str) -> str:
        return f"{self.label}.{field}"

    def set(self, field: str, value: ast.expr, certain: bool = True) -> list[ast.stmt]:
        """self.field = value. certain is whether it's sure to run."""
        self.known.pop(field, None)
        self.assigned.discard(field)
        if field in self.others:
            return []
        c = constant(value)
        if c is not None and certain:
            self.known[field] = c
            return []
        self.assigned.add(field)
        target = like(ast.Name(self.variable(field), ast.Store()), value)
        return [like(ast.Assign([target], value), value)]

    def value(self, field: str) -> ast.expr | None:
        if field in self.known:
            return self.known[field]
        return ast.Name(self.variable(field), ast.Load()) if field in self.assigned else None

    def run(self, init: ast.FunctionDef) -> list[ast.stmt]:
        self.self_name = init.args.args[0].arg
        self.names = {
            n.id for n in ast.walk(init) if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)
        }
        out, _ = self.block(init.body, True)
        return out

    def expr(self, e: ast.expr) -> ast.expr:
        """e over the variables, with the tests in it that are known decided."""
        me = self

        class Fields(ast.NodeTransformer):
            def visit_Attribute(self, n: ast.Attribute) -> ast.expr:
                if isinstance(n.value, ast.Name) and n.value.id == me.self_name:
                    v = me.value(n.attr)
                    if v is None:
                        raise Unmodeled(f"what `{ast.unparse(n)}` is isn't known")
                    return like(copy.deepcopy(v), n)
                return self.generic_visit(n)

            def visit_Name(self, n: ast.Name) -> ast.expr:
                if n.id == me.self_name:
                    raise Unmodeled(f"it uses `{n.id}` itself")
                if n.id in me.names:
                    return like(ast.Name(f"{me.label}: {n.id}", n.ctx), n)
                return n

            def visit_BinOp(self, n: ast.BinOp) -> ast.expr:
                n = self.generic_visit(n)
                a, b, f = constant(n.left), constant(n.right), ARITHMETIC.get(type(n.op))
                return n if a is None or b is None or f is None else computed(n, f, [a, b])

            def visit_Call(self, n: ast.Call) -> ast.expr:
                n = self.generic_visit(n)
                f = CALLS.get(ast.unparse(n.func))
                args = [constant(a) for a in n.args]
                if f is None or n.keywords or None in args:
                    return n
                return computed(n, f, args)

            def visit_IfExp(self, n: ast.IfExp) -> ast.expr:
                known = decided(self.visit(copy.deepcopy(n.test)))
                if known is not None:
                    return self.visit(n.body if known else n.orelse)
                return self.generic_visit(n)

            def visit_BoolOp(self, n: ast.BoolOp) -> ast.expr:
                # self.hidden or 4 * self.dim, where hidden is None
                values = [self.visit(copy.deepcopy(n.values[0]))]
                for x in n.values[1:]:
                    known = decided(values[-1])
                    if known is isinstance(n.op, ast.Or):
                        break
                    if known is not None:
                        values.pop()
                    values.append(self.visit(copy.deepcopy(x)))
                if len(values) == 1:
                    return values[0]
                return like(ast.BoolOp(n.op, values), n)

        return Fields().visit(copy.deepcopy(e))

    def block(self, stmts: list[ast.stmt], certain: bool) -> tuple[list[ast.stmt], bool]:
        """What's left of the statements, and whether they return."""
        out: list[ast.stmt] = []
        for s in stmts:
            if isinstance(s, ast.Pass) or (
                isinstance(s, ast.Expr) and isinstance(s.value, ast.Constant)
            ):
                continue
            if isinstance(s, ast.Return) and certain:
                return out, True
            if isinstance(s, ast.Raise):
                return [*out, s], True
            if isinstance(s, ast.Assert):
                test = self.expr(s.test)
                if decided(test) is False:
                    return [*out, like(ast.Raise(), s)], True
                if decided(test) is None:
                    out.append(like(ast.Assert(test, None), s))
                continue
            if isinstance(s, ast.If):
                test = self.expr(s.test)
                known = decided(test)
                if known is not None:
                    inner, ends = self.block(s.body if known else s.orelse, certain)
                    out += inner
                    if ends:
                        return out, True
                    continue
                for f in sorted(self.changed([s]) & self.known.keys()):
                    # either branch may leave it as it is
                    out += self.set(f, self.known[f], certain=False)
                body, _ = self.block(s.body, False)
                orelse, _ = self.block(s.orelse, False)
                left = body or [like(ast.Pass(), s)]
                out.append(like(ast.If(test, left, orelse), s))
                continue
            target, value = assignment(s, self.self_name)
            if target is None or value is None:
                raise Unmodeled(f"`{ast.unparse(s).splitlines()[0]}` isn't supported there")
            if isinstance(target, ast.Attribute) and isinstance(target.value, ast.Name):
                if target.value.id == self.self_name:
                    if target.attr not in self.others:
                        out += self.set(target.attr, self.expr(value), certain)
                    continue
            if not isinstance(target, ast.Name):
                raise Unmodeled(f"`{ast.unparse(s).splitlines()[0]}` isn't supported there")
            out.append(like(ast.Assign([self.expr(target)], self.expr(value)), s))
        return out, False

    def changed(self, stmts: list[ast.stmt]) -> set[str]:
        """The fields that the statements may assign."""
        out = set()
        for s in stmts:
            for n in ast.walk(s):
                t = assignment(n, self.self_name)[0] if isinstance(n, ast.stmt) else None
                if isinstance(t, ast.Attribute):
                    out.add(t.attr)
        return out


def computed(e: ast.expr, f: Callable, args: list[ast.Constant]) -> ast.expr:
    """f of numbers that are written out, unless that's an error or isn't one."""
    values = [a.value for a in args]
    if not all(type(v) in (int, float, bool) for v in values):
        return e
    try:
        v = f(*values)
    except (ArithmeticError, TypeError, ValueError):
        return e
    return like(ast.Constant(v), e) if type(v) in (int, float) else e


def decided(test: ast.expr) -> bool | None:
    """The value of a test, if it only depends on constants that are written
    out."""
    c = constant(test)
    if c is not None:
        return bool(c.value)
    if isinstance(test, ast.UnaryOp) and isinstance(test.op, ast.Not):
        x = decided(test.operand)
        return None if x is None else not x
    if isinstance(test, ast.BoolOp):
        stop = isinstance(test.op, ast.Or)
        values = [decided(x) for x in test.values]
        return stop if stop in values else None if None in values else not stop
    if not (isinstance(test, ast.Compare) and len(test.ops) == 1):
        return None
    a, b, op = constant(test.left), constant(test.comparators[0]), test.ops[0]
    if a is None or b is None:
        # a variable is a number, and never a string
        if (a or b) and type((a or b).value) is str:
            return {ast.Eq: False, ast.NotEq: True}.get(type(op))
        return None
    if isinstance(op, (ast.Is, ast.IsNot)) and None in (a.value, b.value):
        return (a.value is b.value) == isinstance(op, ast.Is)
    if isinstance(op, (ast.Eq, ast.NotEq)):
        return (a.value == b.value) == isinstance(op, ast.Eq)
    numbers = all(type(x.value) in (int, float, bool) for x in (a, b))
    if numbers and type(op) in ORDER:
        return ORDER[type(op)](a.value, b.value)
    return None


ORDER = {ast.Lt: operator.lt, ast.LtE: operator.le, ast.Gt: operator.gt, ast.GtE: operator.ge}
ARITHMETIC = {
    ast.Add: operator.add, ast.Sub: operator.sub, ast.Mult: operator.mul, ast.Mod: operator.mod,
    ast.FloorDiv: operator.floordiv, ast.Div: operator.truediv,
}  # fmt: skip
CALLS = {
    "int": int, "min": min, "max": max, "abs": abs, "math.ceil": math.ceil,
    "math.floor": math.floor, "math.sqrt": math.sqrt,
}  # fmt: skip
