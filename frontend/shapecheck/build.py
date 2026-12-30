"""Networks as a script makes them: their constructors are run, on what they're given.

    model = ResNet(ResidualBlock, [2, 2, 2])

ResNet's __init__ may call functions and methods, loop, and make layers from a class
that it's given. All that it's given is known here, so it can be run, on numbers,
strings, lists and classes as they are. A layer stands for the call that makes it. What
is left is a class of its own, whose __init__ only makes layers:

    class ResNet:
        def __init__(self):
            super().__init__()
            self.conv = nn.Conv2d(3, 16, kernel_size=3, padding=1, bias=False)
            self.layer1 = nn.Sequential(ResidualBlock(16, 16, 1), ...)

and whose methods have the settings, like self.num_layers, in place. Each layer there is
checked like any other. This is only for files that say no shapes, whose constructors
would otherwise be checked for every size (see hints.py). One that can't be run is left
as it is.
"""

from __future__ import annotations

import ast
import builtins
import copy
import math
import operator
from collections.abc import Callable, Iterator
from dataclasses import dataclass, field
from typing import Any

from . import calls, toplevel

MAX_STEPS = 50_000  # that running all constructors in a file takes
MAX_ITEMS = 10_000
MAX_DEPTH = 40
MODULE = "torch.nn.Module"
SEQUENTIAL, MODULE_LIST = "torch.nn.Sequential", "torch.nn.ModuleList"
CONTAINERS = (SEQUENTIAL, MODULE_LIST)
# loops over these, and apply, only see modules and parameters that exist already
WALKS = {"modules", "named_modules", "children", "named_children"}
WALKS |= {"parameters", "named_parameters", "buffers"}
REGISTERS = {"register_buffer", "register_parameter"}

OPERATORS: dict[type, Callable] = {
    ast.Add: operator.add, ast.Sub: operator.sub, ast.Mult: operator.mul,
    ast.Div: operator.truediv, ast.FloorDiv: operator.floordiv, ast.Mod: operator.mod,
    ast.Pow: operator.pow, ast.LShift: operator.lshift, ast.RShift: operator.rshift,
    ast.BitAnd: operator.and_, ast.BitOr: operator.or_, ast.BitXor: operator.xor,
    ast.USub: operator.neg, ast.UAdd: operator.pos, ast.Invert: operator.invert,
    ast.Eq: operator.eq, ast.NotEq: operator.ne, ast.Lt: operator.lt, ast.LtE: operator.le,
    ast.Gt: operator.gt, ast.GtE: operator.ge,
}  # fmt: skip
FUNCTIONS: dict[str, Callable] = {
    "len": len, "int": int, "float": float, "bool": bool, "str": str, "min": min, "max": max,
    "sum": sum, "abs": abs, "round": round, "divmod": divmod, "any": any, "all": all,
    "list": lambda *x: list(*x), "tuple": lambda *x: tuple(*x),
    "dict": lambda *x, **k: dict(*x, **k),
    "zip": lambda *x: list(zip(*x)), "enumerate": lambda *x, **k: list(enumerate(*x, **k)),
    "reversed": lambda x: list(reversed(x)), "sorted": lambda x: sorted(x),
}  # fmt: skip
TYPES = {"int": int, "float": float, "bool": bool, "str": str, "list": list, "tuple": tuple}
TYPES["dict"] = dict
METHODS: dict[type, set[str]] = {
    list: {"append", "extend", "insert", "pop", "reverse", "index", "count", "copy"},
    tuple: {"index", "count"},
    dict: {"get", "items", "keys", "values", "update", "pop", "copy", "setdefault"},
    str: {
        "lower",
        "upper",
        "startswith",
        "endswith",
        "split",
        "strip",
        "format",
        "join",
        "replace",
    },
}


class Stop(Exception):
    """Something that can't be run, with why."""

    def __init__(self, why: str, node: ast.AST | None = None):
        super().__init__(why)
        self.why, self.node = why, node


class Mistake(Stop):
    """An error that it raises when it's run."""


@dataclass(eq=False)
class Code:
    """What isn't a value here, like a layer or an array: the code that makes it, or that
    reads it."""

    expr: ast.expr
    module: bool = False
    of: str | None = None  # the library's class that a module is one of
    made: Made | None = None  # or what one of the file's classes became
    items: list[Any] | None = None  # the modules in a Sequential or a ModuleList
    call: ast.Call | None = None  # what made it, to which append adds more


@dataclass(eq=False)
class Made:
    """An instance of one of the file's classes, while its constructor runs and after."""

    cls: Cls
    name: str = ""
    attrs: dict[str, Any] = field(default_factory=dict)
    out: list[ast.stmt] = field(default_factory=list)  # the constructor that's left
    called: set[str] = field(default_factory=set)  # its methods that the constructor calls
    taken: set[str] = field(default_factory=set)  # the names of out's locals


@dataclass(frozen=True, eq=False)
class Cls:
    node: ast.ClassDef


@dataclass(frozen=True, eq=False)
class Fn:
    node: ast.FunctionDef | ast.Lambda
    own: Made | None = None  # what it's a method of
    outer: dict[str, Any] | None = None


@dataclass(frozen=True)
class Lib:
    name: str  # torch.nn.Conv2d


@dataclass(eq=False)
class Partial:
    of: Any
    args: list[Any]
    keywords: dict[str, Any]


class Return(Exception):
    def __init__(self, value: Any):
        super().__init__()
        self.value = value


class Break(Exception):
    pass


class Continue(Exception):
    pass


class Size(int):
    """A number that stands for one that isn't known, like an argument that nothing gives:
    it's run as this one, and written as the code that computes it."""

    def __new__(cls, value: int, expr: ast.expr):
        out = super().__new__(cls, value)
        out.expr = expr
        return out

    def __deepcopy__(self, memo: Any) -> Size:
        return self


class Rate(float):
    """The same, for a float."""

    def __new__(cls, value: float, expr: ast.expr):
        out = super().__new__(cls, value)
        out.expr = expr
        return out

    def __deepcopy__(self, memo: Any) -> Rate:
        return self


OPEN = (Size, Rate)


def unknown(name: str, value: float) -> Any:
    """An argument with this name, and a value to run with."""
    expr = ast.Name(name, ast.Load())
    out = (Size if isinstance(value, int) else Rate)(value, expr)
    expr.argument = out
    return out


def arguments_in(e: ast.AST) -> dict[str, Any]:
    """The arguments that aren't known that code reads."""
    return {n.id: n.argument for n in ast.walk(e) if hasattr(n, "argument")}


def is_open_value(v: Any) -> bool:
    """Whether some of it stands for what isn't known."""
    if isinstance(v, (tuple, list)):
        return any(map(is_open_value, v))
    if isinstance(v, dict):
        return any(map(is_open_value, v.values()))
    return isinstance(v, OPEN)


@dataclass(eq=False)
class Config:
    """An argument with settings, like config.hidden_size, that aren't known."""

    name: str
    guess: Callable[[str], Any]  # a setting's value, by its name
    known: dict[str, Any] = field(default_factory=dict)

    def get(self, name: str, node: ast.AST) -> Any:
        if name not in self.known:
            v = self.guess(name)
            if v is None:
                raise Stop(f"`{self.name}.{name}` isn't known", node)
            number = isinstance(v, (int, float)) and not isinstance(v, bool)
            self.known[name] = unknown(f"{self.name}_{name}", v) if number else v
        return self.known[name]


def is_static(v: Any) -> bool:
    """Whether a value is only numbers, strings and what holds them."""
    if isinstance(v, (tuple, list)):
        return all(map(is_static, v))
    if isinstance(v, dict):
        return all(is_static(k) and is_static(x) for k, x in v.items())
    return v is None or v is Ellipsis or isinstance(v, (int, float, str, range))


class Builder:
    def __init__(self, tree: ast.Module, qualname: Callable[[ast.expr], str | None], stubs: Any):
        self.tree, self.qualname, self.stubs = tree, qualname, stubs
        self.mistakes: dict[str, tuple[str, Mistake]] = {}  # by class, with what it's given
        self.classes = {s.name: s for s in tree.body if isinstance(s, ast.ClassDef)}
        self.functions = {s.name: s for s in tree.body if isinstance(s, ast.FunctionDef)}
        self.script = [s for s in tree.body if not isinstance(s, toplevel.DEFINITIONS)]
        self.stored = assigned(self.script)
        self.changed = changed_in(tree)
        self.set_outside = {  # the attributes that something sets on another, like net.depth = 3
            n.attr
            for n in ast.walk(tree)
            if isinstance(n, ast.Attribute) and not is_load(n) and last(n.value) != "self"
        }
        self.globals: dict[str, Any] = {}
        self.steps = self.depth = 0
        self.new: dict[str, ast.ClassDef] = {}  # by name
        self.same: dict[str, str] = {}  # a class's code, and its name
        self.origin: dict[str, str] = {}
        self.made_in: dict[str, Made] = {}
        self.given: dict[str, dict[str, Any]] = {}  # the arguments of each that aren't known
        self.forms: dict[str, str] = {}  # the code of each, for any numbers
        self.asked: dict[str, list[str]] = {}  # what each class became, for unrun.py

    # ---- names ----

    def is_builtin(self, n: ast.Name, name: str, f: Frame) -> bool:
        return n.id == name and n.id not in f.names and self.global_name(n) == Lib(name)

    def global_name(self, n: ast.Name) -> Any:
        x = n.id
        if x in self.globals:
            v = self.globals[x]
            if v is Ellipsis:
                raise Stop(f"`{x}` isn't known", n)
            return v
        if x in self.stored:
            values = self.stored[x]
            if x in self.classes or x in self.functions or len(values) != 1 or values[0] is None:
                raise Stop(f"`{x}` isn't one value", n)
            self.globals[x] = Ellipsis
            v = self.value(values[0], Frame({}, None))
            if not is_static(v) or isinstance(v, (list, dict)) and x in self.changed:
                raise Stop(f"`{x}` isn't known", n)
            self.globals[x] = v
            return v
        if x in self.classes:
            return Cls(self.classes[x])
        if x in self.functions:
            return Fn(self.functions[x])
        q = self.qualname(n)
        if q is not None:
            return Lib(q)
        if x in FUNCTIONS or x in (
            "range",
            "isinstance",
            "getattr",
            "hasattr",
            "setattr",
            "super",
            "print",
        ):
            return Lib(x)
        raise Stop(f"`{x}` isn't known", n)

    # ---- statements ----

    def run(self, stmts: list[ast.stmt], f: Frame) -> None:
        for s in stmts:
            self.steps += 1
            if self.steps > MAX_STEPS:
                raise Stop("it takes too long", s)
            self.statement(s, f)

    def statement(self, s: ast.stmt, f: Frame) -> None:
        if isinstance(s, ast.Expr):
            if not isinstance(s.value, ast.Constant):
                self.expression(s, f)
        elif isinstance(s, ast.Assign):
            v = self.value(s.value, f)
            for t in s.targets:
                self.assign(t, v, f, s)
        elif isinstance(s, ast.AnnAssign):
            if s.value is not None:
                self.assign(s.target, self.value(s.value, f), f, s)
        elif isinstance(s, ast.AugAssign):
            old = self.value(self.loaded(s.target), f)
            new = self.value(s.value, f)
            if (
                isinstance(old, list)
                and isinstance(s.op, ast.Add)
                and isinstance(new, (list, tuple))
            ):
                old.extend(new)
            elif isinstance(old, Code) and old.items is not None and isinstance(s.op, ast.Add):
                self.add_items(old, list(self.items(new, s)), s)
            else:
                self.assign(s.target, self.operate(s.op, [old, new], s), f, s)
        elif isinstance(s, ast.If):
            self.run(s.body if self.truth(s.test, f) else s.orelse, f)
        elif isinstance(s, ast.For):
            self.loop(s, f)
        elif isinstance(s, ast.While):
            while self.truth(s.test, f):
                self.steps += 1
                if self.steps > MAX_STEPS:
                    raise Stop("it takes too long", s)
                try:
                    self.run(s.body, f)
                except Break:
                    break
                except Continue:
                    continue
            else:
                self.run(s.orelse, f)
        elif isinstance(s, ast.Return):
            raise Return(None if s.value is None else self.value(s.value, f))
        elif isinstance(s, ast.Break):
            raise Break
        elif isinstance(s, ast.Continue):
            raise Continue
        elif isinstance(s, ast.Assert):
            if not self.truth(s.test, f):
                raise Mistake(f"`{ast.unparse(s)}` fails", s)
        elif isinstance(s, ast.FunctionDef):
            f.names[s.name] = Fn(s, None, f.names)
        elif isinstance(s, ast.Raise):
            raise Mistake(f"this raises an error: `{ast.unparse(s)}`", s)
        elif not isinstance(s, (ast.Pass, ast.Import, ast.ImportFrom)):
            raise Stop(f"`{ast.unparse(s).splitlines()[0]}` isn't supported", s)

    def loop(self, s: ast.For, f: Frame) -> None:
        e = s.iter
        while isinstance(e, ast.Call) and isinstance(e.func, ast.Name) and e.args:
            e = e.args[0]  # enumerate(self.modules())
        if isinstance(e, ast.Call) and isinstance(e.func, ast.Attribute) and e.func.attr in WALKS:
            if isinstance(e.func.value, ast.Name) and f.is_self(e.func.value):
                return
        for x in list(self.items(self.value(s.iter, f), s)):
            self.assign(s.target, x, f, s)
            try:
                self.run(s.body, f)
            except Break:
                break
            except Continue:
                continue
        else:
            self.run(s.orelse, f)

    def items(self, v: Any, node: ast.AST) -> Iterator[Any]:
        if isinstance(v, Code) and v.items is not None:
            for i, x in enumerate(v.items):
                yield self.item(v, i, x, node)
        elif isinstance(v, (list, tuple, dict, range, str)):
            if len(v) > MAX_ITEMS:
                raise Stop("it's too long", node)
            yield from v
        else:
            raise Stop("what it loops over isn't known", node)

    def item(self, v: Code, i: int, x: Any, node: ast.AST) -> Any:
        expr = ast.Subscript(copy.deepcopy(v.expr), ast.Constant(i), ast.Load())
        return Code(at(expr, node), x.module, x.of, x.made, x.items, x.call)

    def expression(self, s: ast.Expr, f: Frame) -> None:
        e = s.value
        if isinstance(e, ast.Call) and isinstance(e.func, ast.Attribute):
            if e.func.attr == "apply" and f.is_self(e.func.value):
                return
            if e.func.attr == "__init__" and isinstance(e.func.value, ast.Call):
                return self.base(e, f)
        elif isinstance(e, ast.Call) and isinstance(e.func, ast.Name) and e.func.id == "print":
            return None
        v = self.value(e, f)
        if isinstance(v, Code) and not v.module and f.out is not None:
            # a call for what it does, like nn.init.zeros_(self.out.weight)
            f.out.append(ast.copy_location(ast.Expr(v.expr), s))
        return None

    def base(self, e: ast.Call, f: Frame) -> None:
        """super().__init__(...)"""
        here = f.cls
        if f.made is None or here is None or ast.unparse(e.func.value) != "super()":
            raise Stop(f"`{ast.unparse(e)}` isn't supported", e)
        bases = here.node.bases
        if len(bases) != 1:
            raise Stop("it has several bases", e)
        base = self.value(bases[0], Frame({}, None))
        if base == Lib(MODULE):
            return
        if not isinstance(base, Cls):
            raise Stop(f"`{ast.unparse(bases[0])}` isn't one of the file's classes", e)
        init, owner = self.method(base, "__init__")
        if init is not None:
            args, keywords = self.arguments(e, f)
            self.call_function(Fn(init, f.made), args, keywords, e, owner)

    def loaded(self, t: ast.expr) -> ast.expr:
        t = copy.copy(t)
        t.ctx = ast.Load()
        return t

    def assign(self, t: ast.expr, v: Any, f: Frame, s: ast.AST) -> None:
        if isinstance(t, ast.Name):
            if isinstance(v, Code) and not v.module:
                if f.out is None or f.made is None:
                    raise Stop(f"`{t.id}` isn't known", s)
                if not (isinstance(v.expr, ast.Name) and v.expr.id in f.made.taken):
                    name, n = t.id, 1
                    while name in f.made.taken:
                        n += 1
                        name = f"{t.id} {n}"
                    f.made.taken.add(name)
                    f.out.append(at(ast.Assign([ast.Name(name, ast.Store())], v.expr), s))
                    v = Code(at(ast.Name(name, ast.Load()), s))
            f.names[t.id] = v
        elif isinstance(t, (ast.Tuple, ast.List)):
            if any(isinstance(x, ast.Starred) for x in t.elts):
                raise Stop("`*` isn't supported here", s)
            parts = list(self.items(v, s))
            if len(parts) != len(t.elts):
                raise Stop(f"{len(parts)} values for {len(t.elts)} names", s)
            for x, p in zip(t.elts, parts):
                self.assign(x, p, f, s)
        elif isinstance(t, ast.Attribute) and f.is_self(t.value):
            self.set(f, t.attr, v, s)
        elif isinstance(t, ast.Subscript):
            of = self.value(t.value, f)
            if isinstance(of, (list, dict)):
                try:
                    of[self.value(t.slice, f)] = v
                except (IndexError, TypeError, KeyError) as e:
                    raise Stop(str(e), s) from None
            elif isinstance(of, Code) and f.out is not None and of.items is None:
                where = at(ast.Subscript(of.expr, self.slice(t.slice, f), ast.Store()), s)
                f.out.append(at(ast.Assign([where], self.code(v, s)), s))
            else:
                raise Stop("this isn't supported", s)
        elif isinstance(t, ast.Attribute) and isinstance(of := self.value(t.value, f), Code):
            if f.out is None:
                raise Stop("this isn't supported", s)
            where = at(ast.Attribute(of.expr, t.attr, ast.Store()), s)
            f.out.append(at(ast.Assign([where], self.code(v, s)), s))
        else:
            raise Stop("this isn't supported", s)

    def set(self, f: Frame, name: str, v: Any, s: ast.AST) -> None:
        made = f.made
        made.out[:] = [x for x in made.out if not sets(x, name)]  # it's replaced
        made.attrs.pop(name, None)
        if isinstance(v, Code):
            target = ast.Attribute(ast.Name("self", ast.Load()), name, ast.Store())
            made.out.append(at(ast.Assign([target], v.expr), s))
            read = at(ast.Attribute(ast.Name("self", ast.Load()), name, ast.Load()), s)
            v = Code(read, v.module, v.of, v.made, v.items, v.call)
        made.attrs[name] = v

    # ---- expressions ----

    def truth(self, e: ast.expr, f: Frame) -> bool:
        return self.is_true(self.value(e, f), e)

    def is_true(self, v: Any, node: ast.AST) -> bool:
        if isinstance(v, Code):
            if not v.module:
                raise Stop("this test isn't known", node)
            return v.items is None or bool(v.items)
        return (
            bool(v) if isinstance(v, (int, float, str, tuple, list, dict, range)) else v is not None
        )

    def value(self, e: ast.expr, f: Frame) -> Any:
        self.steps += 1
        if self.steps > MAX_STEPS:
            raise Stop("it takes too long", e)
        if isinstance(e, ast.Constant):
            return e.value
        if isinstance(e, ast.Name):
            return f.names[e.id] if e.id in f.names else self.global_name(e)
        if isinstance(e, (ast.Tuple, ast.List)):
            out = []
            for x in e.elts:
                if isinstance(x, ast.Starred):
                    out += self.items(self.value(x.value, f), x)
                else:
                    out.append(self.value(x, f))
            return tuple(out) if isinstance(e, ast.Tuple) else out
        if isinstance(e, ast.Dict):
            found = {}
            for k, x in zip(e.keys, e.values):
                v = self.value(x, f)
                if k is None:
                    if not isinstance(v, dict):
                        raise Stop("this dict isn't known", e)
                    found.update(v)
                else:
                    found[self.hashable(self.value(k, f), k)] = v
            return found
        if isinstance(e, ast.Attribute):
            return self.attribute(e, f)
        if isinstance(e, ast.BinOp):
            return self.operate(e.op, [self.value(e.left, f), self.value(e.right, f)], e)
        if isinstance(e, ast.UnaryOp):
            v = self.value(e.operand, f)
            return (
                not self.is_true(v, e) if isinstance(e.op, ast.Not) else self.operate(e.op, [v], e)
            )
        if isinstance(e, ast.BoolOp):
            stop = isinstance(e.op, ast.Or)
            for x in e.values:
                v = self.value(x, f)
                if self.is_true(v, x) is stop:
                    break
            return v
        if isinstance(e, ast.Compare):
            left = self.value(e.left, f)
            for op, x in zip(e.ops, e.comparators):
                right = self.value(x, f)
                if not self.compare(op, left, right, e):
                    return False
                left = right
            return True
        if isinstance(e, ast.IfExp):
            return self.value(e.body if self.truth(e.test, f) else e.orelse, f)
        if isinstance(e, ast.Subscript):
            return self.subscript(e, f)
        if isinstance(e, ast.Call):
            return self.call(e, f)
        if isinstance(e, ast.Lambda):
            return Fn(e, None, f.names)
        if isinstance(e, (ast.ListComp, ast.GeneratorExp)):
            return self.comprehension(e.elt, e.generators, f)
        if isinstance(e, ast.JoinedStr):
            return "".join(str(self.value(x, f)) for x in e.values)
        if isinstance(e, ast.FormattedValue):
            v = self.value(e.value, f)
            if not is_static(v) or e.format_spec is not None or e.conversion != -1:
                raise Stop("this string isn't known", e)
            return str(v)
        raise Stop(f"`{ast.unparse(e)}` isn't supported", e)

    def comprehension(self, elt: ast.expr, over: list[ast.comprehension], f: Frame) -> list[Any]:
        inner = Frame(dict(f.names), f.made, f.cls, f.out, f.own_name)
        out: list[Any] = []

        def go(k: int) -> None:
            if k == len(over):
                out.append(self.value(elt, inner))
                if len(out) > MAX_ITEMS:
                    raise Stop("it's too long", elt)
                return
            for x in list(self.items(self.value(over[k].iter, inner), elt)):
                self.assign(over[k].target, x, inner, elt)
                if all(self.truth(t, inner) for t in over[k].ifs):
                    go(k + 1)

        go(0)
        return out

    def hashable(self, v: Any, node: ast.AST) -> Any:
        try:
            hash(v)
        except TypeError:
            raise Stop("this isn't a key", node) from None
        return v

    def operate(self, op: ast.AST, args: list[Any], node: ast.AST) -> Any:
        if any(isinstance(a, Code) for a in args):
            exprs = [self.code(a, node) for a in args]
            two = len(exprs) == 2
            return Code(
                at(ast.BinOp(exprs[0], op, exprs[1]) if two else ast.UnaryOp(op, *exprs), node)
            )
        big = [
            abs(a) if isinstance(a, int) else len(a)
            for a in args
            if isinstance(a, (int, str, list, tuple))
        ]
        limit = 64 if isinstance(op, (ast.Pow, ast.LShift)) else 1 << 64
        if (
            not all(isinstance(a, (int, float, str, tuple, list)) for a in args)
            or max(big, default=0) > limit
        ):
            if not (
                isinstance(op, ast.Pow)
                and all(isinstance(a, (int, float)) for a in args[:1])
                and big[-1] <= 8
            ):
                raise Stop("this isn't supported", node)
        if isinstance(op, ast.Mult) and any(isinstance(a, (str, tuple, list)) for a in args):
            n = next((a for a in args if isinstance(a, int)), 0)
            if n * max(len(a) if not isinstance(a, int) else 0 for a in args) > MAX_ITEMS:
                raise Stop("it's too long", node)
        try:
            v = OPERATORS[type(op)](*args)
        except Exception as e:
            raise Stop(str(e), node) from None
        exprs = [self.code(a, node) for a in args] if any(isinstance(a, OPEN) for a in args) else []
        if not exprs or not isinstance(v, (int, float)):
            return v
        two = len(exprs) == 2
        return self.computed(
            v, ast.BinOp(exprs[0], op, exprs[1]) if two else ast.UnaryOp(op, *exprs), node
        )

    def computed(self, v: float, expr: ast.expr, node: ast.AST) -> Any:
        """A number that was computed from what isn't known."""
        return (Rate if isinstance(v, float) else Size)(v, at(expr, node))

    def compare(self, op: ast.cmpop, a: Any, b: Any, node: ast.AST) -> bool:
        if isinstance(op, (ast.Is, ast.IsNot)):
            if a is None or b is None or isinstance(a, bool) and isinstance(b, bool):
                same = a is b
            elif isinstance(a, (Cls, Lib)) and isinstance(b, (Cls, Lib)):
                same = self.same_class(a, b)
            else:
                raise Stop("this test isn't known", node)
            return same is isinstance(op, ast.Is)
        if isinstance(op, (ast.Eq, ast.NotEq)) and isinstance(a, (Cls, Lib)):
            if isinstance(b, (Cls, Lib)) or is_static(b):
                same = not is_static(b) and self.same_class(a, b)
                return same is isinstance(op, ast.Eq)
        if isinstance(op, (ast.Eq, ast.NotEq)) and (a is None or b is None):
            return (a is b) is isinstance(op, ast.Eq)
        if not (is_static(a) and is_static(b)):
            raise Stop("this test isn't known", node)
        try:
            if isinstance(op, (ast.In, ast.NotIn)):
                return (a in b) is isinstance(op, ast.In)
            return bool(OPERATORS[type(op)](a, b))
        except Exception as e:
            raise Stop(str(e), node) from None

    def same_class(self, a: Any, b: Any) -> bool:
        return a.node is b.node if isinstance(a, Cls) and isinstance(b, Cls) else a == b

    def method(self, cls: Cls, name: str) -> tuple[ast.FunctionDef | None, Cls]:
        """A method of a class, or of one of its bases, and which has it."""
        for _ in range(MAX_DEPTH):
            for s in cls.node.body:
                if isinstance(s, ast.FunctionDef) and s.name == name:
                    return s, cls
            bases = [b for b in cls.node.bases if isinstance(b, ast.Name) and b.id in self.classes]
            if not bases:
                break
            cls = Cls(self.classes[bases[0].id])
        return None, cls

    def class_attribute(self, cls: Cls, name: str, node: ast.AST) -> Any:
        for _ in range(MAX_DEPTH):
            values = [
                s.value
                for s in cls.node.body
                if isinstance(s, (ast.Assign, ast.AnnAssign)) and s.value is not None
                for t in (s.targets if isinstance(s, ast.Assign) else [s.target])
                if isinstance(t, ast.Name) and t.id == name
            ]
            if values:
                return self.value(values[-1], Frame({}, None))
            bases = [b for b in cls.node.bases if isinstance(b, ast.Name) and b.id in self.classes]
            if not bases:
                break
            cls = Cls(self.classes[bases[0].id])
        raise Stop(f"`{name}` isn't known", node)

    def attribute(self, e: ast.Attribute, f: Frame) -> Any:
        if f.is_self(e.value):
            return self.of_made(f.made, e.attr, e)
        q = self.qualname(e)
        root = e
        while isinstance(root, ast.Attribute):
            root = root.value
        if q is not None and isinstance(root, ast.Name) and root.id not in f.names:
            if root.id not in self.stored:
                return getattr(math, e.attr) if q in ("math.pi", "math.e", "math.inf") else Lib(q)
        v = self.value(e.value, f)
        if isinstance(v, Config):
            return v.get(e.attr, e)
        if isinstance(v, Cls):
            return self.class_attribute(v, e.attr, e)
        if isinstance(v, Lib):
            return Lib(f"{v.name}.{e.attr}")
        if isinstance(v, Code):
            if v.made is not None and v.items is None:
                inner = self.of_made(v.made, e.attr, e)
                if not isinstance(inner, (Code, Fn)):
                    return inner
                if isinstance(inner, Code):
                    read = at(ast.Attribute(v.expr, e.attr, ast.Load()), e)
                    return Code(read, inner.module, inner.of, inner.made, inner.items, inner.call)
            return Code(at(ast.Attribute(v.expr, e.attr, ast.Load()), e))
        raise Stop(f"`{ast.unparse(e)}` isn't supported", e)

    def of_made(self, made: Made, name: str, node: ast.AST) -> Any:
        if name in made.attrs:
            return made.attrs[name]
        fn, _ = self.method(made.cls, name)
        if fn is not None:
            if any(last(d) != "staticmethod" for d in fn.decorator_list):
                raise Stop(f"`{name}` has a decorator", node)
            made.called.add(name)
            return Fn(fn, None if fn.decorator_list else made)
        return self.class_attribute(made.cls, name, node)

    def slice(self, e: ast.expr, f: Frame) -> ast.expr:
        """An index of an array."""
        if isinstance(e, ast.Slice):
            parts = [x and self.code(self.value(x, f), x) for x in (e.lower, e.upper, e.step)]
            return at(ast.Slice(*parts), e)
        if isinstance(e, ast.Tuple):
            return at(ast.Tuple([self.slice(x, f) for x in e.elts], ast.Load()), e)
        return self.code(self.value(e, f), e)

    def subscript(self, e: ast.Subscript, f: Frame) -> Any:
        of = self.value(e.value, f)
        if isinstance(of, Code) and of.items is None:
            return Code(at(ast.Subscript(of.expr, self.slice(e.slice, f), ast.Load()), e))
        if isinstance(e.slice, ast.Slice):
            parts = [x and self.value(x, f) for x in (e.slice.lower, e.slice.upper, e.slice.step)]
            if isinstance(of, (list, tuple, str)) and all(is_static(p) for p in parts):
                return of[slice(*parts)]
            raise Stop("this isn't supported", e)
        i = self.value(e.slice, f)
        if isinstance(of, Code):
            if not isinstance(i, int) or not -len(of.items) <= i < len(of.items):
                raise Stop("this isn't supported", e)
            i %= len(of.items)
            return self.item(of, i, of.items[i], e)
        if not isinstance(of, (list, tuple, str, dict, range)):
            raise Stop("this isn't supported", e)
        try:
            return of[i]
        except (IndexError, KeyError) as err:
            why = f"has no key {i!r}"
            if isinstance(err, IndexError):
                why = f"has {len(of)} item{'s' * (len(of) != 1)}, so it has no item {i}"
            raise Mistake(f"`{ast.unparse(e.value)}` {why}", e) from None
        except TypeError as err:
            raise Stop(str(err), e) from None

    # ---- calls ----

    def arguments(self, e: ast.Call, f: Frame) -> tuple[list[Any], dict[str, Any]]:
        args: list[Any] = []
        for a in e.args:
            if isinstance(a, ast.Starred):
                args += self.items(self.value(a.value, f), a)
            else:
                args.append(self.value(a, f))
        keywords: dict[str, Any] = {}
        for k in e.keywords:
            v = self.value(k.value, f)
            if k.arg is not None:
                keywords[k.arg] = v
            elif isinstance(v, dict) and all(isinstance(x, str) for x in v):
                keywords.update(v)
            else:
                raise Stop("these arguments aren't known", e)
        return args, keywords

    def call(self, e: ast.Call, f: Frame) -> Any:
        fn = e.func
        given = e.args
        if isinstance(fn, ast.Attribute) and fn.attr == "__setattr__":
            given = [fn.value, *given]
        elif not (isinstance(fn, ast.Name) and self.is_builtin(fn, "setattr", f)):
            given = []
        if len(given) == 3 and f.is_self(given[0]):
            name, v = self.value(given[1], f), self.value(given[2], f)
            if not isinstance(name, str):
                raise Stop("this attribute isn't known", e)
            return self.set(f, name, v, e)
        if isinstance(fn, ast.Attribute):
            if f.is_self(fn.value) and fn.attr not in f.made.attrs:
                if fn.attr in REGISTERS or fn.attr == "add_module":
                    if self.method(f.made.cls, fn.attr)[0] is None:
                        return self.register(e, f)
            q = self.qualname(fn)
            root = fn
            while isinstance(root, ast.Attribute):
                root = root.value
            library = q is not None and isinstance(root, ast.Name) and root.id not in f.names
            if not (library and root.id not in self.stored) and not f.is_self(fn.value):
                of = self.value(fn.value, f)
                if isinstance(of, tuple(METHODS)):
                    return self.value_method(of, fn.attr, e, f)
                if isinstance(of, Code) and of.items is not None and of.call is not None:
                    if fn.attr in ("append", "extend", "add_module"):
                        args, _ = self.arguments(e, f)
                        more = list(self.items(args[-1], e)) if fn.attr == "extend" else args[-1:]
                        self.add_items(of, more, e)
                        return None
        target = self.value(fn, f)
        args, keywords = self.arguments(e, f)
        return self.apply(target, args, keywords, e, f)

    def value_method(self, of: Any, name: str, e: ast.Call, f: Frame) -> Any:
        kind = next(t for t in METHODS if isinstance(of, t))
        args, keywords = self.arguments(e, f)
        if name not in METHODS[kind]:
            raise Stop(f"`{name}` isn't supported", e)
        if kind is str and not all(is_static(a) for a in [*args, *keywords.values()]):
            raise Stop("this string isn't known", e)
        if name == "extend":
            args = [list(self.items(args[0], e))]
        try:
            v = getattr(of, name)(*args, **keywords)
        except Exception as err:
            raise Stop(str(err), e) from None
        return list(v) if kind is dict and name in ("items", "keys", "values") else v

    def register(self, e: ast.Call, f: Frame) -> None:
        args, keywords = self.arguments(e, f)
        name = args[0] if args else keywords.get("name")
        if not isinstance(name, str) or not name.isidentifier():
            raise Stop("its name isn't known", e)
        rest = [*args[1:], *(v for k, v in keywords.items() if k not in ("name", "persistent"))]
        if not rest or not isinstance(rest[0], Code):
            raise Stop("this isn't supported", e)
        if e.func.attr != "register_buffer":
            self.set(f, name, rest[0], e)
            return
        call = ast.Call(e.func, [ast.Constant(name), rest[0].expr], [])
        f.made.out.append(at(ast.Expr(call), e))
        f.made.attrs[name] = Code(
            at(ast.Attribute(ast.Name("self", ast.Load()), name, ast.Load()), e)
        )

    def add_items(self, of: Code, more: list[Any], node: ast.AST) -> None:
        for x in more:
            if not isinstance(x, Code) or not x.module:
                raise Stop("this isn't a module", node)
            of.items.append(x)
            into = of.call.args if of.of == SEQUENTIAL else of.call.args[0].elts
            into.append(x.expr)

    def apply(
        self, fn: Any, args: list[Any], keywords: dict[str, Any], e: ast.Call, f: Frame
    ) -> Any:
        if isinstance(fn, Partial):
            return self.apply(fn.of, [*fn.args, *args], {**fn.keywords, **keywords}, e, f)
        if isinstance(fn, Cls):
            return self.make(fn, args, keywords, e)
        if isinstance(fn, Fn):
            return self.call_function(fn, args, keywords, e, f.cls if fn.own is f.made else None, f)
        if isinstance(fn, Code):
            return Code(self.call_code(fn.expr, args, keywords, e))
        if not isinstance(fn, Lib):
            raise Stop(f"`{ast.unparse(e.func)}` can't be called", e)
        name = fn.name
        if name == "isinstance":
            return self.is_instance(args, e)
        if name == "range":
            if not all(isinstance(a, int) for a in args) or not args:
                raise Stop("this range isn't known", e)
            return range(*args)
        if name in ("getattr", "hasattr") and len(args) >= 2 and isinstance(args[1], str):
            if name == "getattr" and isinstance(args[0], Config):
                return args[0].get(args[1], e)
            if name == "getattr" and isinstance(args[0], Lib):
                return Lib(f"{args[0].name}.{args[1]}")
            raise Stop("this attribute isn't known", e)
        if name in ("functools.partial", "partial") and args:
            return Partial(args[0], args[1:], keywords)
        if name in ("copy.deepcopy", "copy.copy") and len(args) == 1:
            if isinstance(args[0], Code) and args[0].module and not self.is_open(args[0].expr):
                return args[0]
            return copy.deepcopy(args[0]) if is_static(args[0]) else self.unknown(e)
        if name == "collections.OrderedDict":
            return self.known(dict, args, keywords, e)
        if (
            name == "len"
            and len(args) == 1
            and isinstance(args[0], Code)
            and args[0].items is not None
        ):
            return len(args[0].items)
        if name in FUNCTIONS:
            holds = name in ("list", "tuple", "zip", "enumerate", "reversed", "dict", "len")
            if args and isinstance(args[0], Code) and args[0].items is not None:
                args = [list(self.items(args[0], e)), *args[1:]]
            if holds and not any(isinstance(a, Code) for a in args) or all(map(is_static, args)):
                v = self.known(FUNCTIONS[name], args, keywords, e)
                return self.of_open(name, v, args, keywords, e)
            return Code(self.call_code(at(ast.Name(name, ast.Load()), e), args, keywords, e))
        if name.startswith("math.") and all(isinstance(a, (int, float)) for a in args):
            if hasattr(math, name[5:]) and name not in ("math.factorial", "math.comb", "math.perm"):
                v = self.known(getattr(math, name[5:]), args, keywords, e)
                if not is_open_value(args) or isinstance(v, bool):
                    return v
                return self.computed(v, self.call_code(self.written(fn, e), args, keywords, e), e)
        if name.startswith("torch.nn.") and name.count(".") == 2 and name[9:10].isupper():
            if name in ("torch.nn.Parameter", "torch.nn.Buffer"):
                return Code(self.call_code(self.written(fn, e), args, keywords, e))
            return self.layer(fn, args, keywords, e)
        if name.startswith("torch."):
            return Code(self.call_code(self.written(fn, e), args, keywords, e))
        return self.unknown(e)

    def of_open(
        self, name: str, v: Any, args: list[Any], keywords: dict[str, Any], e: ast.Call
    ) -> Any:
        """What a function gives, as code if it's computed from what isn't known."""
        if not is_open_value(args) or name in ("len", "bool", "str", "any", "all"):
            return v
        if name == "divmod":
            raise Stop("this isn't supported", e)
        if not isinstance(v, (int, float)) or name == "int" and isinstance(args[0], Size):
            return args[0] if name == "int" else v
        if name == "sum" and len(args) == 1:
            first, *rest = args[0]
            for x in rest:
                first = self.operate(ast.Add(), [first, x], e)
            return first
        call = self.call_code(at(ast.Name(name, ast.Load()), e), args, keywords, e)
        return self.computed(v, call, e)

    def unknown(self, e: ast.Call) -> Any:
        raise Stop(f"what `{ast.unparse(e.func)}` gives isn't known", e)

    def known(self, fn: Callable, args: list[Any], keywords: dict[str, Any], e: ast.Call) -> Any:
        try:
            return fn(*args, **keywords)
        except Exception as err:
            raise Stop(str(err), e) from None

    def is_instance(self, args: list[Any], e: ast.Call) -> bool:
        if len(args) != 2:
            raise Stop("this test isn't known", e)
        v, kinds = args[0], args[1] if isinstance(args[1], tuple) else (args[1],)
        out = False
        for k in kinds:
            if (
                isinstance(k, Lib)
                and k.name in TYPES
                and not isinstance(v, (Code, Cls, Fn, Lib, Partial))
            ):
                out |= isinstance(v, TYPES[k.name])
            elif (
                isinstance(k, Lib)
                and k.name == MODULE
                and (is_static(v) or isinstance(v, Code) and v.module)
            ):
                out |= isinstance(v, Code)
            elif isinstance(k, Lib) and isinstance(v, Code) and v.of is not None:
                out |= v.of == k.name
            elif (
                is_static(v)
                and isinstance(k, (Lib, Cls))
                and not k == Lib("collections.abc.Iterable")
            ):
                continue
            else:
                raise Stop("this test isn't known", e)
        return out

    def written(self, fn: Lib, e: ast.AST) -> ast.expr:
        """The library's function by its name there, which may not be what the file calls it."""
        first, *rest = fn.name.split(".")
        out: ast.expr = ast.Name(first, ast.Load())
        for x in rest:
            out = ast.Attribute(out, x, ast.Load())
        return at(out, e)

    def call_code(
        self, fn: ast.expr, args: list[Any], keywords: dict[str, Any], e: ast.AST
    ) -> ast.Call:
        given = [ast.keyword(k, self.code(v, e)) for k, v in keywords.items()]
        return at(ast.Call(copy.deepcopy(fn), [self.code(a, e) for a in args], given), e)

    def layer(self, fn: Lib, args: list[Any], keywords: dict[str, Any], e: ast.Call) -> Code:
        items = None
        if fn.name in CONTAINERS:
            given = (
                args[0]
                if len(args) == 1 and not (isinstance(args[0], Code) and fn.name == SEQUENTIAL)
                else args
            )
            items = list(given.values()) if isinstance(given, dict) else list(self.items(given, e))
            if keywords or not all(isinstance(x, Code) and x.module for x in items):
                raise Stop(f"what's in this `{fn.name[9:]}` isn't known", e)
            exprs = [x.expr for x in items]
            args = exprs if fn.name == SEQUENTIAL else [at(ast.List(exprs, ast.Load()), e)]
            call = at(ast.Call(self.written(fn, e), args, []), e)
        else:
            self.check_ints(fn, args, keywords, e)
            call = self.call_code(self.written(fn, e), args, keywords, e)
        return Code(call, True, fn.name, None, items, call)

    def check_ints(
        self, fn: Lib, args: list[Any], keywords: dict[str, Any], e: ast.Call
    ) -> None:  # fmt: skip
        """nn.Conv2d(n / 4, ...) is a TypeError, whatever n is."""
        callee = self.stubs.functions.get(f"{fn.name}.__init__")
        params = callee.overloads[0].params if callee is not None else []
        for p, v in [
            *zip((p for p in params if p.kind != "keyword"), args),
            *((p, keywords[p.name]) for p in params if p.name in keywords),
        ]:
            takes_int = isinstance(p.annotation, ast.Name) and p.annotation.id == "int"
            if (takes_int or p.pair) and isinstance(v, float):
                raise Mistake(f"`{fn.name}`'s `{p.name}` is an int, and it's given {v}", e)

    def code(self, v: Any, node: ast.AST) -> ast.expr:
        """The code for a value."""
        if isinstance(v, Code):
            return v.expr
        if isinstance(v, OPEN):
            expr = at(copy.deepcopy(v.expr), node)
            expr.number = v
            return expr
        if isinstance(v, (tuple, list)):
            kind = ast.Tuple if isinstance(v, tuple) else ast.List
            return at(kind([self.code(x, node) for x in v], ast.Load()), node)
        if isinstance(v, dict):
            keys = [self.code(k, node) for k in v]
            return at(ast.Dict(keys, [self.code(x, node) for x in v.values()]), node)
        if isinstance(v, range):
            return self.call_code(
                ast.Name("range", ast.Load()), [v.start, v.stop, v.step], {}, node
            )
        if isinstance(v, Lib):
            return self.written(v, node)
        if isinstance(v, float) and not math.isfinite(v):
            return self.call_code(ast.Name("float", ast.Load()), [str(v)], {}, node)
        if v is None or isinstance(v, (int, float, str)):
            negative = isinstance(v, (int, float)) and not isinstance(v, bool) and v < 0
            if negative:
                return at(ast.UnaryOp(ast.USub(), ast.Constant(-v)), node)
            return at(ast.Constant(v), node)
        raise Stop("a class or function isn't supported here", node)

    def call_function(
        self, fn: Fn, args: list[Any], keywords: dict[str, Any], e: ast.AST,
        cls: Cls | None = None, f: Frame | None = None,
    ) -> Any:  # fmt: skip
        self.depth += 1
        if self.depth > MAX_DEPTH:
            raise Stop("it calls itself too many times", e)
        node = fn.node
        a = node.args
        own = [] if fn.own is None else [None]
        params = [*a.posonlyargs, *a.args]
        names: dict[str, Any] = dict(fn.outer or {})
        if own:
            if not params:
                raise Stop("it has no `self`", e)
        rest = [p.arg for p in params[len(own) :]]
        given = dict(zip(rest, args))
        if len(args) > len(rest):
            if a.vararg is None:
                raise Stop("it's given too many arguments", e)
        if a.vararg is not None:
            given[a.vararg.arg] = tuple(args[len(rest) :])
        extra = {}
        allowed = {*rest, *(p.arg for p in a.kwonlyargs)}
        for k, v in keywords.items():
            if k in given and k in allowed:
                raise Stop(f"`{k}` is given twice", e)
            if k in allowed:
                given[k] = v
            elif a.kwarg is not None:
                extra[k] = v
            else:
                raise Stop(f"it has no parameter `{k}`", e)
        if a.kwarg is not None:
            given[a.kwarg.arg] = extra
        first = Frame(dict(fn.outer or {}), None)
        defaults = [*zip([p.arg for p in params][len(params) - len(a.defaults) :], a.defaults)]
        defaults += [(p.arg, d) for p, d in zip(a.kwonlyargs, a.kw_defaults) if d is not None]
        for p, d in defaults:
            if p not in given:
                given[p] = self.value(d, first)
        missing = [x for x in sorted(allowed) if x not in given]
        if missing:
            raise Stop(f"`{missing[0]}` isn't given", e)
        names.update(given)
        made = fn.own or (f.made if f is not None else None)
        # a function that isn't a method may still make arrays, in the same constructor
        inner = Frame(names, made, cls, made.out if made is not None else None)
        inner.own_name = params[0].arg if own else None
        try:
            if isinstance(node, ast.Lambda):
                return self.value(node.body, inner)
            self.run(node.body, inner)
        except Return as r:
            return r.value
        finally:
            self.depth -= 1
        return None

    def is_open(self, e: ast.expr) -> bool:
        """Whether code is only right in the constructor that it's in."""
        return any(
            isinstance(n, ast.Name)
            and n.id not in self.new
            and not hasattr(n, "argument")
            and self.qualname(n) is None
            for n in ast.walk(e)
        )

    def closed(self, v: Any, e: ast.AST) -> None:
        if isinstance(v, (list, tuple)):
            for x in v:
                self.closed(x, e)
        elif isinstance(v, dict):
            self.closed(list(v.values()), e)
        elif isinstance(v, Code) and (not v.module or self.is_open(v.expr)):
            raise Stop("it's given what isn't known", e)

    # ---- classes ----

    def make(self, cls: Cls, args: list[Any], keywords: dict[str, Any], e: ast.AST) -> Code:
        """An instance, whose class is a new one, or that of one that's alike."""
        node = cls.node
        self.closed([*args, *keywords.values()], e)
        if node.decorator_list or node.keywords or not self.is_module(cls):
            raise Stop(f"`{node.name}` isn't a network", e)
        made = Made(cls)
        for v in [*args, *keywords.values()]:
            if isinstance(v, OPEN):
                made.taken |= set(arguments_in(v.expr))
        init, owner = self.method(cls, "__init__")
        if init is not None:
            try:
                self.call_function(Fn(init, made), args, keywords, e, owner)
            except Mistake as wrong:
                self.mistakes.setdefault(node.name, (self.label(node, args, keywords), wrong))
                raise Stop(f"`{node.name}` has a mistake", e) from None
        elif args or keywords:
            raise Stop("it takes no arguments", e)
        new = self.finished(made, init or node, self.label(node, args, keywords))
        made.name = new
        given = [self.code(v, e) for v in self.given[new].values()]
        call = at(ast.Call(ast.Name(new, ast.Load()), given, []), e)
        return Code(call, True, None, made)

    def label(self, cls: ast.ClassDef, args: list[Any], keywords: dict[str, Any]) -> str:
        given = [show(a) for a in args] + [f"{k}={show(v)}" for k, v in keywords.items()]
        return f"{cls.name}({', '.join(given)})"

    def is_module(self, cls: Cls) -> bool:
        for _ in range(MAX_DEPTH):
            if len(cls.node.bases) != 1:
                return False
            b = cls.node.bases[0]
            if isinstance(b, ast.Name) and b.id in self.classes:
                cls = Cls(self.classes[b.id])
                continue
            return self.qualname(b) == MODULE
        return False

    def finished(self, made: Made, init: ast.AST, name: str) -> str:
        methods: dict[str, ast.stmt] = {}
        cls = made.cls
        for _ in range(MAX_DEPTH):
            for s in cls.node.body:
                for x in names_of(s):
                    methods.setdefault(x, s)
            b = cls.node.bases[0]
            if not (isinstance(b, ast.Name) and b.id in self.classes):
                break
            cls = Cls(self.classes[b.id])
            if any(
                isinstance(n, ast.Name) and n.id == "super"
                for k, s in methods.items()
                if k != "__init__"
                for n in ast.walk(s)
            ):
                raise Stop("a method uses `super()`", init)
        methods.pop("__init__", None)
        kept = {k: s for k, s in methods.items() if k not in made.called}
        while True:  # and what those use
            used = {
                n.attr for s in kept.values() for n in ast.walk(s) if isinstance(n, ast.Attribute)
            }
            more = {k: s for k, s in methods.items() if k in used and k not in kept}
            if not more:
                break
            kept.update(more)
        changed = {
            n.attr
            for s in kept.values()
            for n in ast.walk(s)
            if isinstance(n, ast.Attribute) and not isinstance(n.ctx, ast.Load)
        }
        changed |= self.set_outside
        changed |= {k for k, v in made.attrs.items() if isinstance(v, (list, dict))} & self.changed
        put = Settings(made, changed, self)
        rest = []
        for s in {id(s): s for k, s in methods.items() if kept.get(k) is s}.values():
            s = copy.deepcopy(s)
            if isinstance(s, ast.FunctionDef):
                s = calls.Decided().visit(put.within(s))
            rest.append(s)
        start = [at(ast.parse("super().__init__()").body[0], init)]
        settings = []
        for k, v in made.attrs.items():
            if not isinstance(v, (Code, dict)):
                try:
                    value = self.code(v, init)
                except Stop:
                    continue  # one that the methods can't read
                target = ast.Attribute(ast.Name("self", ast.Load()), k, ast.Store())
                settings.append(at(ast.Assign([target], value), init))
        body: list[ast.stmt] = [*start, *settings, *made.out]
        given: dict[str, Any] = {}
        for s in body:
            given.update(arguments_in(s))
        params = [ast.arg("self", None)]
        for x, v in given.items():
            kind = "int" if isinstance(v, Size) else "float"
            params.append(ast.arg(x, ast.Name(kind, ast.Load())))
        args = ast.arguments([], params, None, [], [], None, [])
        new_init = at(ast.FunctionDef("__init__", args, body, [], None), init)
        new_init.type_params = []
        new_init.end_lineno = getattr(init, "end_lineno", init.lineno)
        text = made.cls.node.name + "".join(ast.dump(s) for s in [*body, *rest])
        form = text
        for x in {n.id for s in body for n in ast.walk(s) if isinstance(n, ast.Name)}:
            if x in self.forms:
                form = form.replace(repr(x), repr(self.forms[x]))
        text += repr(sorted((x, repr(v)) for x, v in given.items()))
        if text in self.same:
            return self.same[text]
        new, n = name, 1
        while new in self.new:
            n += 1
            new = f"{name} #{n}"
        node = copy.copy(made.cls.node)
        node.name, node.bases = new, [self.written(Lib(MODULE), made.cls.node)]
        node.body = [new_init, *rest]
        self.new[new] = node
        self.same[text] = new
        self.origin[new] = made.cls.node.name
        self.given[new] = given
        self.forms[new] = form
        return new


@dataclass
class Frame:
    """The names in a function that runs."""

    names: dict[str, Any]
    made: Made | None  # the instance whose constructor it's in
    cls: Cls | None = None  # the class that has it, for super()
    out: list[ast.stmt] | None = None
    own_name: str | None = None  # what it calls its self

    def is_self(self, e: ast.expr) -> bool:
        return isinstance(e, ast.Name) and self.made is not None and e.id == self.own_name


class Settings(ast.NodeTransformer):
    """Puts the numbers and strings that self has into a method, and what tests of its
    modules give."""

    def __init__(self, made: Made, changed: set[str], builder: Builder):
        self.made, self.changed, self.builder = made, changed, builder
        self.own = "self"

    def within(self, fn: ast.FunctionDef) -> ast.FunctionDef:
        params = [*fn.args.posonlyargs, *fn.args.args]
        if not params or fn.decorator_list or params[0].arg in toplevel.stored(fn):
            return fn
        self.own = params[0].arg
        return self.visit(fn)

    def found(self, e: ast.AST) -> Any:
        if not (isinstance(e, ast.Attribute) and isinstance(e.value, ast.Name)):
            return ...
        if e.value.id != self.own or e.attr in self.changed or not isinstance(e.ctx, ast.Load):
            return ...
        if e.attr in self.made.attrs:
            return self.made.attrs[e.attr]
        try:
            return self.builder.class_attribute(self.made.cls, e.attr, e)
        except Stop:
            return ...

    def visit_Attribute(self, e: ast.Attribute) -> ast.AST:
        v = self.found(e)
        of = self.found(e.value)
        if isinstance(of, Config) and is_load(e):  # self.config.hidden_size
            try:
                v = of.get(e.attr, e)
            except Stop:
                return e
            name = f"{of.name}_{e.attr}"
            self.made.attrs.setdefault(name, v)
            return at(ast.Attribute(e.value.value, name, ast.Load()), e)
        if isinstance(v, OPEN):
            return e  # it's an attribute there too
        if v is not ... and (v is None or isinstance(v, (int, float, str))):
            return self.builder.code(v, e)
        return self.generic_visit(e)

    def visit_Subscript(self, e: ast.Subscript) -> ast.AST:
        """self.cfg["rate"]"""
        of = self.found(e.value)
        if isinstance(of, (dict, tuple, list)) and is_static(of) and is_load(e):
            i = e.slice.value if isinstance(e.slice, ast.Constant) else None
            try:
                v = of[i]
            except (KeyError, IndexError, TypeError):
                return self.generic_visit(e)
            if v is None or isinstance(v, (int, float, str)) and not isinstance(v, OPEN):
                return self.builder.code(v, e)
        return self.generic_visit(e)

    def visit_Call(self, e: ast.Call) -> ast.AST:
        self.generic_visit(e)
        name = self.named(e)
        if name is not None:  # getattr(self, "level_1")
            read = ast.Attribute(ast.Name(self.own, ast.Load()), name, ast.Load())
            return self.visit(at(read, e))
        if isinstance(e.func, ast.Name) and e.func.id == "len" and len(e.args) == 1:
            v = self.found(e.args[0])
            items = v.items if isinstance(v, Code) else v
            if isinstance(items, (list, tuple)):
                return at(ast.Constant(len(items)), e)
        return e

    def has(self, name: str) -> bool:
        """Whether its class has a method or an attribute with a name."""
        if self.builder.method(self.made.cls, name)[0] is not None:
            return True
        try:
            self.builder.class_attribute(self.made.cls, name, self.made.cls.node)
        except Stop as e:
            return "isn't known" not in e.why
        return True

    def named(self, e: ast.Call) -> str | None:
        """The attribute of self that a getattr is for."""
        args = e.args
        if isinstance(e.func, ast.Attribute) and e.func.attr == "__getattr__":
            args = [e.func.value, *args]
        elif not (isinstance(e.func, ast.Name) and e.func.id == "getattr"):
            return None
        if len(args) != 2 or not isinstance(args[0], ast.Name) or args[0].id != self.own:
            return None
        try:
            name = self.builder.value(args[1], Frame({}, None))
        except Stop:
            return None
        return name if isinstance(name, str) and name.isidentifier() else None

    def visit_For(self, s: ast.For) -> ast.AST | list[ast.stmt]:
        """One that names attributes by numbers is written out."""
        s.iter = self.visit(s.iter)
        uses = any(
            last(n.func) in ("getattr", "__getattr__")
            for x in s.body
            for n in ast.walk(x)
            if isinstance(n, ast.Call)
        )
        over = None
        leaves = any(isinstance(n, (ast.Break, ast.Continue)) for x in s.body for n in ast.walk(x))
        if uses and not leaves and not s.orelse and isinstance(s.target, ast.Name):
            if s.target.id not in {y for x in s.body for y in toplevel.stored(x)}:
                try:
                    over = self.builder.value(s.iter, Frame({}, None))
                except Stop:
                    pass
        if (
            not isinstance(over, (list, tuple, range))
            or len(over) > 100
            or not is_static(over)
            or is_open_value(over)
        ):
            return self.generic_visit(s)
        out: list[ast.stmt] = []
        for v in over:
            put = calls.Marked(set(), "", {s.target.id: self.builder.code(v, s)})
            for x in s.body:
                x = self.visit(put.visit(copy.deepcopy(x)))
                out += x if isinstance(x, list) else [x]
        return out or at(ast.Pass(), s)

    def test(self, e: ast.expr) -> ast.expr:
        """`if self.downsample:`, where that's a module or None"""
        if isinstance(e, ast.BoolOp):
            e.values = [self.test(x) for x in e.values]
        elif isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.Not):
            e.operand = self.test(e.operand)
        elif isinstance(e, ast.Call) and last(e.func) == "hasattr" and len(e.args) == 2:
            x, name = e.args
            if isinstance(x, ast.Name) and x.id == self.own and isinstance(name, ast.Constant):
                if name.value not in self.changed:
                    known = name.value in self.made.attrs or self.has(name.value)
                    return at(ast.Constant(known), e)
        else:
            is_it = isinstance(e, ast.Compare) and len(e.ops) == 1 and none(e.comparators[0])
            v = self.found(e.left if is_it else e)
            if isinstance(v, Code) and v.module:
                if not is_it:
                    return at(ast.Constant(v.items is None or bool(v.items)), e)
                if isinstance(e.ops[0], (ast.Is, ast.Eq, ast.IsNot, ast.NotEq)):
                    return at(ast.Constant(isinstance(e.ops[0], (ast.IsNot, ast.NotEq))), e)
        return e

    def visit_If(self, s: ast.If) -> ast.AST:
        s.test = self.test(s.test)
        return self.generic_visit(s)

    def visit_IfExp(self, e: ast.IfExp) -> ast.AST:
        e.test = self.test(e.test)
        return self.generic_visit(e)


class Uses(ast.NodeTransformer):
    """Makes the networks that a script's statements do, where that can be done."""

    def __init__(self, builder: Builder):
        self.builder = builder

    def visit_FunctionDef(self, s: ast.FunctionDef) -> ast.AST:
        """A function that makes a network, like ResNet50. Its own names aren't known."""
        b = self.builder
        if any(p.annotation for p in calls.params_of(s)) or s.returns or s.decorator_list:
            return s
        saved = b.globals, b.stored
        b.globals = {**b.globals, **{p.arg: Ellipsis for p in calls.params_of(s)}}
        inside = assigned(s.body)
        for x in inside:
            b.globals.pop(x, None)
        b.stored = {**b.stored, **inside}
        self.generic_visit(s)
        b.globals, b.stored = saved
        return s

    def visit_ClassDef(self, s: ast.ClassDef) -> ast.AST:
        return s

    visit_AsyncFunctionDef = visit_Lambda = visit_Try = visit_ClassDef

    def visit_With(self, s: ast.With) -> ast.AST:
        expected = ("raises", "assertRaises", "assertRaisesRegex", "suppress")
        if any(isinstance(n, ast.Call) and last(n.func) in expected for n in ast.walk(s)):
            return s
        return self.generic_visit(s)

    def visit_Call(self, e: ast.Call) -> ast.AST:
        b = self.builder
        if isinstance(e.func, ast.Name) and e.func.id in b.classes:
            b.depth = 0
            try:
                v = b.value(e, Frame({}, None))
                if hasattr(e, "asked"):
                    b.asked.setdefault(e.func.id, []).append(v.made.name)
                return b.code(v, e)
            except (Stop, RecursionError):
                pass  # it's left as it is
        return self.generic_visit(e)


def networks(
    tree: ast.Module, qualname: Callable[[ast.expr], str | None], stubs: Any
) -> tuple[ast.Module, Builder]:
    """The program with the classes that its networks become, in place of those that
    nothing else uses."""
    builder = Builder(tree, qualname, stubs)
    if any(isinstance(n, ast.Global) for n in ast.walk(tree)):
        return tree, builder
    uses = Uses(builder)
    body = []
    for s in tree.body:
        plain = isinstance(s, toplevel.DEFINITIONS) and not isinstance(s, ast.FunctionDef)
        body.append(s if plain else uses.visit(copy.deepcopy(s)))
    if not builder.new:
        return tree, builder
    made = set(builder.origin.values())
    while True:  # one that only an unused one uses isn't used
        gone = {
            c
            for c in made
            if not any(
                isinstance(n, ast.Name) and n.id == c
                for s in body
                if getattr(s, "name", None) != c
                for n in ast.walk(s)
            )
        }
        if not gone:
            break
        body = [s for s in body if not (isinstance(s, ast.ClassDef) and s.name in gone)]
        made -= gone
    # and the settings that only they needed
    read = {n.id for s in body for n in ast.walk(s) if isinstance(n, ast.Name) and is_load(n)}
    unread = {x for x, v in builder.globals.items() if x not in read and v is not Ellipsis}

    def needed(stmts: list[ast.stmt]) -> list[ast.stmt]:
        kept = [s for s in stmts if isinstance(s, ast.FunctionDef) or not is_one(s, unread)]
        for s in kept:
            if isinstance(s, ast.If) and toplevel.is_main(s.test):
                s.body = needed(s.body) or [at(ast.Pass(), s)]
        return kept

    body = needed(body)
    new = copy.copy(tree)
    new.body = [*builder.new.values(), *body]
    return new, builder


def is_load(n: ast.expr) -> bool:
    return isinstance(n.ctx, ast.Load)


def none(e: ast.expr) -> bool:
    return isinstance(e, ast.Constant) and e.value is None


def last(e: ast.expr) -> str | None:
    return e.id if isinstance(e, ast.Name) else e.attr if isinstance(e, ast.Attribute) else None


def at(new: Any, node: ast.AST) -> Any:
    """new, where it has no place of its own, at node."""
    todo = [new]
    while todo:
        n = todo.pop()
        if not hasattr(n, "lineno") and "lineno" in n._attributes:
            ast.copy_location(n, node)
        todo += ast.iter_child_nodes(n)
    return new


def assigned(stmts: list[ast.stmt]) -> dict[str, list[ast.expr | None]]:
    """What each name is given, each time that it is. None is something else than a value."""
    out: dict[str, list[ast.expr | None]] = {}
    plain = set()
    for n in (n for s in stmts for n in ast.walk(s)):
        if isinstance(n, ast.Assign) and len(n.targets) == 1 and isinstance(n.targets[0], ast.Name):
            out.setdefault(n.targets[0].id, []).append(n.value)
            plain.add(id(n.targets[0]))
    for n in (n for s in stmts for n in ast.walk(s)):
        if isinstance(n, ast.Name) and not is_load(n) and id(n) not in plain:
            out.setdefault(n.id, []).append(None)
    for x in (x for s in stmts for x in toplevel.stored(s)):
        out.setdefault(x, [None])
    return out


CHANGES = {"append", "extend", "insert", "pop", "reverse", "update", "setdefault"}
CHANGES |= {"sort", "clear", "remove", "popitem"}
SHUFFLES = {"shuffle", "heappush", "heappop", "heapify", "insort"}


HOLDS = {"list", "tuple", "dict", "zip", "enumerate", "reversed", "sorted", "iter", "next"}
HOLDS |= {"copy", "OrderedDict", "min", "max"}


def parts(e: ast.AST | None) -> set[str]:
    """The names of what a list may be, or may hold: a and b for [a, x.b]."""
    if isinstance(e, ast.Name):
        return {e.id}
    if isinstance(e, ast.Attribute):
        return {e.attr}
    if isinstance(e, (ast.Subscript, ast.Starred, ast.NamedExpr)):
        return parts(e.value)
    if isinstance(e, ast.Call):  # cfgs.get("a"), list(cfgs), and what a function gives
        name = last(e.func)
        inner = [e.func.value] if isinstance(e.func, ast.Attribute) else []
        if name in HOLDS:
            inner += [*e.args, *(k.value for k in e.keywords)]
        return set().union({name or "?"}, *map(parts, inner))
    if isinstance(e, ast.BinOp):
        both = isinstance(e.op, (ast.Add, ast.Mult, ast.BitOr))
        return parts(e.left) | parts(e.right) if both else set()
    if isinstance(e, ast.IfExp):
        return parts(e.body) | parts(e.orelse)
    if isinstance(e, (ast.ListComp, ast.GeneratorExp, ast.SetComp)):
        return parts(e.elt)
    if isinstance(e, ast.DictComp):
        return parts(e.value)
    if isinstance(e, (ast.List, ast.Tuple)):
        return set().union(*map(parts, e.elts))
    if isinstance(e, (ast.Dict, ast.BoolOp)):
        return set().union(*map(parts, e.values))
    return set()


def changed_in(tree: ast.Module) -> set[str]:
    """The names of what a file may change, like x in x.append(1), x[0] = 1 and x += [1],
    and of what they may be other names for. A name here is one anywhere in the file."""
    out: set[str] = set()
    other: dict[str, set[str]] = {}  # what each name may be given

    def give(names: set[str], given: set[str]) -> None:
        for x in names:
            other.setdefault(x, set()).update(given)

    defined: dict[str, list[ast.FunctionDef]] = {}
    for n in ast.walk(tree):
        if isinstance(n, ast.FunctionDef):
            defined.setdefault(n.name, []).append(n)
            for r in ast.walk(n):
                if isinstance(r, (ast.Return, ast.Yield, ast.YieldFrom)):
                    give({n.name}, parts(r.value))
        elif isinstance(n, ast.ClassDef):
            inits = [m for m in n.body if getattr(m, "name", None) == "__init__"]
            defined.setdefault(n.name, []).extend(inits)
    everything = {p.arg for fs in defined.values() for f in fs for p in calls.params_of(f)}
    for n in ast.walk(tree):
        if isinstance(n, ast.Subscript) and not isinstance(n.ctx, ast.Load):
            out |= parts(n.value)
        elif isinstance(n, ast.AugAssign):
            if not isinstance(n.value, ast.Constant):
                out |= parts(n.target)
                give(parts(n.target), parts(n.value))
        elif isinstance(n, ast.Assign):
            for t in n.targets:
                give(parts(t), parts(n.value))
        elif isinstance(n, (ast.AnnAssign, ast.NamedExpr)):
            give(parts(n.target), parts(n.value))
        elif isinstance(n, (ast.For, ast.comprehension)):
            give(parts(n.target), parts(n.iter))
        elif isinstance(n, ast.Call):
            name = last(n.func)
            given = set().union(*map(parts, [*n.args, *(k.value for k in n.keywords)]))
            if name in SHUFFLES:
                out |= given
            elif isinstance(n.func, ast.Attribute) and name in CHANGES:
                out |= parts(n.func.value)
                give(parts(n.func.value), given)
            elif name in defined:
                for f in defined[name]:
                    fits = calls.arguments(own_arguments(f), n)
                    if fits is None:
                        give({p.arg for p in calls.params_of(f)}, given)
                    for p, v in (fits or {}).items():
                        give({p}, parts(v))
            elif isinstance(n.func, ast.Name) and name not in dir(builtins):
                give(everything, given)  # a class by another name, like block(cfg)
    todo = list(out)
    while todo:
        for x in other.get(todo.pop(), set()) - out:
            out.add(x)
            todo.append(x)
    return out


def own_arguments(f: ast.FunctionDef) -> ast.FunctionDef:
    """f without self, if it has one."""
    names = [p.arg for p in f.args.args]
    if names[:1] != ["self"]:
        return f
    f = copy.copy(f)
    f.args = copy.copy(f.args)
    f.args.args = f.args.args[1:]
    return f


def sets(s: ast.stmt, name: str) -> bool:
    t = s.targets[0] if isinstance(s, ast.Assign) else None
    return isinstance(t, ast.Attribute) and t.attr == name and last(t.value) == "self"


def names_of(s: ast.stmt) -> list[str]:
    if isinstance(s, ast.FunctionDef):
        return [s.name]
    targets = s.targets if isinstance(s, ast.Assign) else [getattr(s, "target", None)]
    return [t.id for t in targets if isinstance(t, ast.Name)]


def is_one(s: ast.stmt, names: set[str]) -> bool:
    """Whether a statement only gives one of these names a value."""
    return names_of(s) != [] and names.issuperset(names_of(s))


def show(v: Any) -> str:
    if isinstance(v, Cls):
        return v.node.name
    if isinstance(v, Lib):
        return v.name.rpartition(".")[2]
    if isinstance(v, (tuple, list)) and len(v) <= 8:
        inside = ", ".join(map(show, v))
        return f"[{inside}]" if isinstance(v, list) else f"({inside})"
    if isinstance(v, Code) and v.module:
        return (v.of or v.made.name).rpartition(".")[2]
    return repr(v) if v is None or isinstance(v, (int, float, str)) else "..."
