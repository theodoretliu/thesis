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
from collections.abc import Iterable

from .signatures import is_none, optional_inner

Kinds = dict[str, str]  # field -> its kind, see ConfigClass

OR_STR = "|str"  # a number or a string, like Union[int, str]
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
        self.kinds, _ = self.run(init.body, dict(kinds), top=True)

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
