"""What kind of thing each name holds, and uses of it that can't work.

    net = nn.Linear(3, 4)
    net.view(5, 10)      # a Linear has no view
    torch.view(x, 5, 10) # and neither does torch
    n = x.item()
    n.sum()              # nor does a number

The checker's types are the shapes of arrays, so to it these are only code that isn't
supported. This goes through a file by itself, before it's translated. It keeps the
kind of each name: a module, a function, a class, a network, a number, a string, an
array, or an object like an optimizer. Wherever a kind isn't certain it's None, of
which nothing is said.

A function is gone through by itself, with the kinds that its annotations give, and
again for each call, with the kinds of the arguments. What's in an `if` in a function
that's called may not run for that call, so nothing is said of it then.

Which names PyTorch and NumPy have is in stubs/names.json (see scripts/names.py)."""

from __future__ import annotations

import ast
import builtins
import json
from collections import Counter
from collections.abc import Callable, Iterator
from dataclasses import dataclass, replace
from functools import lru_cache, reduce
from pathlib import Path
from typing import Any

from . import elements
from .signatures import last_name as last
from .weights import CONVERTS, MAY_CONVERT, SAME, Weights, identities, part_of, union

MODULE, FUNCTION, CLASS, NETWORK = "module", "function", "class", "network"
NUMBER, STRING, ARRAY, SHAPE, OBJECT = "number", "string", "array", "shape", "object"
TUPLE, LIST, NONE = "tuple", "list", "None"
SELF = "self"  # a method's own object, which may be of a subclass

MAX_DEPTH = 8  # calls within calls
MAX_CALLS = 400  # that are followed in a file

LIBRARIES = {"torch": "PyTorch", "numpy": "NumPy", "math": "Python", "time": "Python"}
OPERATORS = {
    ast.Add: "+", ast.Sub: "-", ast.Mult: "*", ast.Div: "/", ast.FloorDiv: "//", ast.Mod: "%",
    ast.Pow: "**", ast.MatMult: "@",
}  # fmt: skip
BITWISE = {
    ast.BitAnd: "&", ast.BitOr: "|", ast.BitXor: "^", ast.LShift: "<<", ast.RShift: ">>",
}  # fmt: skip
# what gives a number, whatever it's called on
COUNTS = {"item", "dim", "ndimension", "numel", "nelement"}
# what gives something else than an array in some calls
# math's functions that give a tuple, or what a method of their argument gives
OVERLOADED = {"frexp", "modf", "prod", "sumprod", "floor", "ceil", "trunc"}
# parts of the names of functions that set an attribute by its name
SETTERS = ("attr", "register", "add_module", "patch")
# methods of networks that give the network itself
RETURNS_SELF = {"to", "cuda", "cpu", "train", "eval", "float", "double", "half", "bfloat16", "type"}
RETURNS_SELF |= {"requires_grad_", "to_empty", "apply"}
COLLATED = {NUMBER, STRING, SHAPE, TUPLE, LIST, NONE}  # what's something else in a batch
# exceptions that none of the mistakes that are found here raises
UNRELATED = {"KeyboardInterrupt", "SystemExit", "GeneratorExit", "StopIteration", "EOFError"}
UNRELATED |= {"ImportError", "ModuleNotFoundError", "PackageNotFoundError", "OSError", "IOError"}
UNRELATED |= {"FileNotFoundError", "FileExistsError", "PermissionError", "TimeoutError"}
UNRELATED |= {"ConnectionError", "JSONDecodeError", "UnicodeDecodeError", "KeyError"}
UNRELATED |= {"ZeroDivisionError", "OverflowError", "MemoryError", "OutOfMemoryError"}
UNRELATED |= {"CalledProcessError", "Empty", "Full"}
IS_MAIN = "__name__ == '__main__'"
LOOSE = {"batch", "item", "parts", "result"}  # names of tuples whose size isn't said here
LISTS_OF_NETWORKS = ("torch.nn.ModuleList", "torch.nn.Sequential")
PLACES = elements.WITH_PLACES | elements.PLACES  # give .values and .indices
TAKES_LISTS = {"tensor", "as_tensor", "asarray"}
VARIES = {"where", "nonzero", "unique", "unique_consecutive", "size", "tolist"}
ARRAY_VALUES = {
    **dict.fromkeys(["T", "H", "mT", "mH", "data", "real", "imag"], ARRAY),
    **dict.fromkeys(["ndim", "itemsize", "nbytes", "is_leaf", "requires_grad"], NUMBER),
    "shape": SHAPE,
}
# calls that say what kind their argument is
ASKS = {"isinstance", "issubclass", "hasattr", "callable", "type", "is_tensor", "getattr"}
# decorators that leave a function as it is
PLAIN = {"no_grad", "inference_mode", "enable_grad", "jaxtyped", "typechecked", "staticmethod"}
JAXTYPING = {
    "Float", "Int", "Bool", "Shaped", "Num", "Inexact", "Integer", "UInt", "Real", "Complex",
    "Float16", "Float32", "Float64", "BFloat16", "Int8", "Int16", "Int32", "Int64", "UInt8",
}  # fmt: skip


@dataclass(frozen=True)
class Kind:
    tag: str
    name: str = ""  # e.g. torch.nn.Linear, or the name of a class or function of the file
    node: Any = None  # the definition, for one of the file's
    # the kinds of a tuple's items, of a Sequential's networks or of what a
    # TensorDataset has; a constant's value; or an array's dtypes (see elements.py)
    of: Any = None
    made: Any = None  # which network it is (see weights.py)

    def said(self) -> str:
        short = self.name.rpartition(".")[2]
        article = "an" if short[:1] in "AEIO" else "a"
        return {
            MODULE: "a Python module",
            FUNCTION: "a function",
            CLASS: "a class",
            NETWORK: f"{article} `{short}`",
            OBJECT: f"{article} `{short}`",
            NUMBER: "a number",
            STRING: "a string",
            ARRAY: "an array",
            SHAPE: "a shape",
            TUPLE: "a tuple",
            LIST: "a list",
            NONE: "None",
        }[self.tag]


def join(a: Kind | None, b: Kind | None) -> Kind | None:
    """What's either of two kinds."""
    if a == b:
        return a
    if a is not None and b is not None and a.tag == b.tag == ARRAY:
        return Kind(ARRAY, of=None if a.of is None or b.of is None else a.of | b.of)
    if a is not None and b is not None and a.tag == b.tag == NETWORK:
        a, b = replace(a, made=None), replace(b, made=None)
        return a if a == b else None
    same = a is not None and b is not None and a.tag == b.tag and a.tag in (NUMBER, STRING)
    return Kind(a.tag) if same else None


Env = dict  # dict[str, Kind | None], for Python 3.9


class Names:
    """names.json"""

    def __init__(self, path: Path) -> None:
        data = json.loads(path.read_text())
        self.versions = data["versions"]
        self.modules = {
            m: {n: kind for kind, names in kinds.items() for n in names.split()}
            for m, kinds in data["modules"].items()
        }
        self.methods = set(data["array"]["method"].split())
        self.array = self.methods | set(data["array"]["value"].split())
        self.network = set(data["network"].split())
        self.table = elements.Table(data["dtypes"])
        self.networks = {q: set(d["names"].split()) for q, d in data["networks"].items()}
        self.objects = {q: set(d["names"].split()) for q, d in data["objects"].items()}
        self.can = {
            q: set(d["can"].split()) for q, d in {**data["networks"], **data["objects"]}.items()
        }
        self.shared = {*self.network, *dir(object)}


@lru_cache(maxsize=1)
def names() -> Names:
    return Names(Path(__file__).resolve().parent.parent / "stubs" / "names.json")


@dataclass(frozen=True)
class Misuse:
    line: int
    function: str | None  # None at the top level
    message: str


def find(tree: ast.Module, stubs: Any) -> tuple[list[Misuse], set[tuple[int, int]]]:
    """The uses that can't work, the first of each line, and where there's a
    cross_entropy whose target is the probability of each class."""
    for n in ast.walk(tree):
        if isinstance(n, ast.ImportFrom) and any(a.name == "*" for a in n.names):
            return [], set()  # any name may be something else
    flow = Flow(tree, names(), stubs)
    return flow.run(), {at for at, floats in flow.probabilities.items() if floats}


class Flow(elements.Dtypes, Weights):
    def __init__(self, tree: ast.Module, names: Names, stubs: Any) -> None:
        self.tree = tree
        self.names = names
        self.stubs = stubs
        self.table = names.table
        self.shown = show
        self.probabilities: dict[tuple[int, int], bool] = {}  # see of_target
        self.found: dict[int, Misuse] = {}
        self.quiet = 0
        self.function: str | None = None
        self.called: list[int] = []  # the lines of the calls that are being followed
        self.failed: list[bool] = []  # and whether each has stopped at an error
        self.loops = 0  # those that this is in
        self.firsts = 0  # and those that are at their first time around
        self.following: list[ast.AST] = []
        self.results: dict[Any, Kind | None] = {}
        self.top: Env = {}
        self.bound = Counter(bindings(tree.body))
        self.classes = {s.name: s for s in tree.body if isinstance(s, ast.ClassDef)}
        nodes = list(ast.walk(tree))
        self.shared = {x for n in nodes if isinstance(n, ast.Global) for x in n.names}
        stored = [n.attr for n in nodes if isinstance(n, ast.Attribute) and not is_load(n)]
        self.stored = Counter(stored)
        self.sets = self.stores_of_self(nodes)
        self.methods = {n.name for n in nodes if isinstance(n, FUNCTIONS)}
        # lists of networks that something is added to later
        self.grown = {
            last(n.value)
            for n in nodes
            if isinstance(n, ast.Attribute) and n.attr in ("append", "extend", "insert")
        }
        self.returning: list[Kind | None] = []  # what each function's annotation says it gives
        # an attribute may be set, or asked for, by its name
        self.named = {
            a.value
            for n in nodes
            if isinstance(n, ast.Call)
            for a in n.args
            if isinstance(a, ast.Constant) and isinstance(a.value, str)
        }
        self.set_by_name = {
            a.value
            for n in nodes
            if isinstance(n, ast.Call) and any(x in (last(n.func) or "").lower() for x in SETTERS)
            for a in n.args
            if isinstance(a, ast.Constant)
        }
        self.sets_any = any(
            isinstance(n, ast.Call)
            and last(n.func) == "setattr"
            and not (len(n.args) > 1 and isinstance(n.args[1], ast.Constant))
            for n in nodes
        )
        used = {n.attr for n in nodes if isinstance(n, ast.Attribute)}
        used |= {n.id for n in nodes if isinstance(n, ast.Name)}
        if used & {"set_default_dtype", "set_default_tensor_type"}:
            self.default = None
        self.mixed = "autocast" in used
        self.asks_version = any(
            isinstance(n, ast.Attribute) and n.attr == "__version__" for n in nodes
        )
        self.attributes: dict[Any, Kind | None] = {}
        self.start_weights(
            nodes,
            [n for n in nodes if isinstance(n, ast.ClassDef)],
            [s for s in tree.body if isinstance(s, FUNCTIONS)],
        )

    def stores_of_self(self, nodes: list[ast.AST]) -> dict[str, dict[str, int]]:
        """How often each class sets each attribute of its self. One that's set in
        any other way, like net.x = y, isn't there."""
        sets: dict[str, dict[str, int]] = {}
        for c in self.classes.values():
            for f in c.body:
                own = f.args.args[0].arg if isinstance(f, FUNCTIONS) and f.args.args else None
                for n in ast.walk(f):
                    if isinstance(n, ast.Attribute) and not is_load(n) and last(n.value) == own:
                        if isinstance(n.value, ast.Name):
                            sets.setdefault(n.attr, Counter())[c.name] += 1
        return {x: by for x, by in sets.items() if sum(by.values()) == self.stored[x]}

    def run(self) -> list[Misuse]:
        self.quiet = 1
        self.block(self.tree.body, self.top)
        self.quiet = 0
        # a function may run at any time, so it's sure only of names that are
        # bound once
        # bound once, and not to a None that another file may replace
        self.top = {
            x: k if self.bound[x] == 1 and k != Kind(NONE) else None for x, k in self.top.items()
        }
        functions = [(s, None) for s in self.tree.body if isinstance(s, FUNCTIONS)]
        for c in self.tree.body:
            if isinstance(c, ast.ClassDef):
                functions += [(s, c) for s in c.body if isinstance(s, FUNCTIONS)]
        for quiet in (1, 0):
            self.quiet = quiet  # any of them may convert a network's weights
            for f, c in functions:
                self.alone(f, c)
            self.settle_conversions()
            self.results.clear()
            self.attributes.clear()
        self.top = {}
        self.changed = {}
        self.block(self.tree.body, self.top)
        return [self.found[line] for line in sorted(self.found)]

    # ---- what's reported ----

    def wrong(self, e: ast.AST, message: str) -> None:
        if self.quiet or True in self.failed:
            return
        if self.called:
            self.failed = [True] * len(self.failed)
            message += f" (`{self.function}` is called on line {self.called[-1]})"
        self.found.setdefault(e.lineno, Misuse(e.lineno, self.function, message))

    # ---- functions ----

    def alone(self, f: ast.FunctionDef, cls: ast.ClassDef | None) -> None:
        env: Env = dict.fromkeys(bindings(f.body))
        for a in parameters(f):
            env[a.arg] = self.annotated(a.annotation)
        first = f.args.args[0].arg if f.args.args else None
        if cls is not None and first is not None and "staticmethod" not in decorators(f):
            env[first] = None if "classmethod" in decorators(f) else Kind(SELF, cls.name, cls)
        outer, self.function = self.function, f"{cls.name}.{f.name}" if cls else f.name
        self.returning.append(self.annotated_result(f))
        self.context, before, self.changed = f, self.changed, {}
        self.block(f.body, env)
        self.context, self.changed = None, before
        self.returning.pop()
        self.function = outer

    def annotated_result(self, f: ast.FunctionDef) -> Kind | None:
        """What a function gives, by its annotation: an array, or a tuple."""
        a = f.returns
        if isinstance(a, ast.Constant) and isinstance(a.value, str):
            try:
                a = ast.parse(a.value, mode="eval").body
            except SyntaxError:
                return None
        if isinstance(a, ast.Subscript) and last(a.value) in ("Tuple", "tuple"):
            items = a.slice.elts if isinstance(a.slice, ast.Tuple) else [a.slice]
            if any(isinstance(x, ast.Constant) and x.value is Ellipsis for x in items):
                return None
            return Kind(TUPLE, "result", of=tuple(self.annotated(x) for x in items))
        return self.annotated(a)

    def returned(self, s: ast.Return, value: Kind | None) -> None:
        """Whether what's returned has the dtype that the function says."""
        want = self.returning[-1] if self.returning else None
        if want is None or value is None or want.tag != value.tag:
            return
        exprs, pairs = [s.value], [(value, want)]
        if want.tag == TUPLE:
            if len(want.of) != len(value.of):
                return
            pairs = [*zip(value.of, want.of)]
            exprs = s.value.elts if isinstance(s.value, ast.Tuple) else [s.value] * len(pairs)
        for e, (got, hint) in zip(exprs, pairs):
            if got is None or hint is None or got.tag != ARRAY or hint.tag != ARRAY:
                continue
            if got.of is None or hint.of is None:
                continue
            if not {elements.rank(d) for d in got.of} & {elements.rank(d) for d in hint.of}:
                right, given = elements.said(hint.of), elements.said(got.of)
                self.wrong(s, f"this returns an array of {right}, and {show(e)} is one of {given}")

    def annotated(self, a: ast.expr | None) -> Kind | None:
        """What a parameter or result is, by its annotation."""
        if isinstance(a, ast.Constant) and isinstance(a.value, str):
            try:
                a = ast.parse(a.value, mode="eval").body
            except SyntaxError:
                return None
        if isinstance(a, ast.Subscript) and last(a.value) in JAXTYPING:
            of = a.slice.elts[0] if isinstance(a.slice, ast.Tuple) and a.slice.elts else None
            if of is None or last(of) != "Tensor":
                return None
            return Kind(ARRAY, of=elements.ANNOTATIONS.get(last(a.value)))
        if isinstance(a, ast.Name) and a.id in ("int", "float"):
            return Kind(NUMBER)
        return None

    def follow(self, f: ast.FunctionDef, own: Kind | None, call: ast.Call, env: Env) -> Kind | None:
        """What a call of one of the file's functions gives, after going
        through it with the kinds of the arguments."""
        returns = self.annotated_result(f)
        if (
            isinstance(f, ast.AsyncFunctionDef)
            or not decorators(f) <= PLAIN
            or any(isinstance(n, (ast.Yield, ast.YieldFrom)) for n in ast.walk(f))
        ):
            for x in [*call.args, *(k.value for k in call.keywords)]:
                self.hold(self.quietly(x, env))
            return None
        given = self.arguments(f, own, call, env)
        return returns if given is None else self.through_body(f, own, given, call)

    def arguments(
        self, f: ast.FunctionDef, own: Kind | None, call: ast.Call, env: Env
    ) -> Env | None:
        """The kinds of a function's names when a call of it starts."""
        given: Env = dict.fromkeys(bindings(f.body))
        params = parameters(f)
        given.update((a.arg, None) for a in params)
        names = [a.arg for a in [*f.args.posonlyargs, *f.args.args]]
        if own is not None and "staticmethod" not in decorators(f):
            if not names:
                return None
            given[names.pop(0)] = own
        starred = any(isinstance(a, ast.Starred) for a in call.args)
        starred = starred or any(k.arg is None for k in call.keywords)
        if not starred and (own is None or own.tag != SELF):
            why = miscounted(f, names, call)
            if why is not None:
                self.wrong(call, f"{show(call)}: {why}")
                return None
        if not starred:
            hints = {a.arg: a.annotation for a in params}
            values = [*zip(names, call.args), *((k.arg, k.value) for k in call.keywords)]
            for x, value in values:
                if x not in hints or x in (star(f.args.vararg), star(f.args.kwarg)):
                    continue
                given[x] = self.quietly(value, env)
                hint = self.annotated(hints[x])
                if hint is not None and hint.tag == ARRAY and is_never_array(given[x]):
                    self.wrong(
                        value,
                        f"`{f.name}` takes an array for `{x}`, and {show(value)} is "
                        f"{given[x].said()}",
                    )
                    given[x] = hint
                if hint is not None and hint.tag == ARRAY and given[x] is not None:
                    self.annotated_as(value, f"`{f.name}` takes", x, given[x], hint)
                given[x] = narrower(given[x], hint)
            for x, default in defaults(f):
                if x not in [y for y, _ in values] and isinstance(default, ast.Constant):
                    given[x] = self.quietly(default, {})
        return given

    def through_body(
        self, f: ast.FunctionDef, own: Kind | None, given: Env, call: ast.AST
    ) -> Kind | None:
        """What a function gives for arguments of some kinds."""
        returns = self.annotated_result(f)
        key = (f, own, tuple(sorted((x, k) for x, k in given.items() if k is not None and x)),
               bool(self.quiet), self.state())  # fmt: skip
        # one that makes a network gives another one for each call
        here = (*key, *self.sites, call)
        try:
            for x in (key, here):
                if x in self.results:
                    if x is here:
                        self.creates = [True] * len(self.creates)
                    out, self.changed = self.results[x]
                    return narrower(out, returns)
        except TypeError:
            self.hold(own, *given.values())
            return returns
        if f in self.following or len(self.following) >= MAX_DEPTH or len(self.results) > MAX_CALLS:
            self.hold(own, *given.values())
            if any(n in self.conversion_calls for n in ast.walk(f)):
                self.converts = self.converts or any(
                    True for k in [own, *given.values()] for _ in identities(k)
                )
            return returns
        self.results[key] = None, self.changed
        outer, self.function = (
            self.function,
            (f"{own.name.rpartition('.')[2]}.{f.name}" if own is not None else f.name),
        )
        self.following.append(f)
        self.followed.add(f)
        self.called.append(call.lineno)
        self.sites.append(call)
        self.creates.append(False)
        self.returning.append(returns)
        self.failed.append(False)
        gives: list[Kind | None] = []
        try:
            ends = self.block(f.body, given, gives)
        finally:
            self.called.pop()
            self.sites.pop()
            creates = self.creates.pop()
            self.returning.pop()
            self.failed.pop()
            self.following.pop()
            self.function = outer
        if not ends:
            gives.append(None if is_empty(f) else Kind(NONE))
        out = reduce(join, gives) if gives else None
        if own is not None and own.tag == SELF:
            out = None  # a subclass's may give something else
        del self.results[key]
        self.results[here if creates else key] = out, self.changed
        return narrower(out, returns)

    def annotated_as(self, e: ast.expr, what: str, x: str, k: Kind, hint: Kind) -> None:
        """Whether an array has the dtype that an annotation says, if not its size."""
        if k.tag != ARRAY or k.of is None or hint.of is None:
            return
        if not {elements.rank(d) for d in k.of} & {elements.rank(d) for d in hint.of}:
            right, given = elements.said(hint.of), elements.said(k.of)
            self.wrong(e, f"{what} an array of {right} for `{x}`, and {show(e)} is one of {given}")

    # ---- statements ----

    def block(self, stmts: list[ast.stmt], env: Env, gives: list | None = None) -> bool:
        """Goes through statements, and says whether they always leave: after
        that, nothing runs."""
        for i, s in enumerate(stmts):
            taken = self.decided(s.test, env) if isinstance(s, ast.If) else None
            if taken is not None:
                self.kind(s.test, env)
                if self.block(s.body if taken else s.orelse, env, gives):
                    return True
                continue
            if self.statement(s, env, gives):
                return True
            if self.once() and isinstance(s, ast.If) and leaves(s):
                # what's after it may not run for this call
                self.quiet += 1
                self.uncertain += 1
                try:
                    return self.block(stmts[i + 1 :], env, gives)
                finally:
                    self.quiet -= 1
                    self.uncertain -= 1
        return False

    def statement(self, s: ast.stmt, env: Env, gives: list | None) -> bool:
        if isinstance(s, ast.Expr):
            self.kind(s.value, env)
        elif isinstance(s, ast.Assign):
            value = self.kind(s.value, env)
            for t in s.targets:
                self.assign(t, value, s.value, env)
        elif isinstance(s, ast.AnnAssign):
            value = None if s.value is None else self.kind(s.value, env)
            self.assign(s.target, value, s.value, env)
        elif isinstance(s, ast.AugAssign):
            value = self.operator(s, s.op, s.target, s.value, env)
            self.assign(s.target, value, None, env)
        elif isinstance(s, ast.Return):
            value = Kind(NONE) if s.value is None else self.kind(s.value, env)
            self.returned(s, value)
            if gives is not None:
                gives.append(value)
            return True
        elif isinstance(s, (ast.Raise, ast.Break, ast.Continue)):
            return True
        elif isinstance(s, ast.Assert):
            self.kind(s.test, env)
            self.asked(s.test, env)
        elif isinstance(s, ast.If):
            return self.branches(s, env, gives)
        elif isinstance(s, (ast.For, ast.While, ast.AsyncFor)):
            self.loop(s, env, gives)
        elif isinstance(s, (ast.With, ast.AsyncWith)):
            catches = False
            for item in s.items:
                self.kind(item.context_expr, env)
                name = last(getattr(item.context_expr, "func", item.context_expr)) or ""
                catches |= "raises" in name.lower() or name == "suppress"
                if item.optional_vars is not None:
                    self.assign(item.optional_vars, None, None, env)
            if not catches:
                return self.block(s.body, env, gives)
            self.unsure(s.body, env, gives)
        elif isinstance(s, (ast.Import, ast.ImportFrom)):
            self.imported(s, env)
        elif isinstance(s, FUNCTIONS):
            here = s in self.tree.body and not decorators(s) - PLAIN
            env[s.name] = Kind(FUNCTION, s.name, s) if here else None
        elif isinstance(s, ast.ClassDef):
            env[s.name] = Kind(CLASS, s.name, s) if self.classes.get(s.name) is s else None
        elif not isinstance(s, (ast.Pass, ast.Global, ast.Nonlocal)):
            if isinstance(s, ast.Try):
                return self.tried(s, env, gives)
            # match, del, try with except*
            self.unsure([s], env, gives)
        return False

    def tried(self, s: ast.Try, env: Env, gives: list | None) -> bool:
        """What's wrong in a try is reported if its handlers don't catch it."""
        if not s.handlers:
            return self.block([*s.body, *s.orelse], env, gives) or self.block(
                s.finalbody, env, gives
            )
        sees = all(reraises(h) or caught(h) <= UNRELATED for h in s.handlers)
        before, after = dict(env), dict(env)
        # any part of it may have run when it's left
        changed = self.changed
        self.quiet += not sees
        try:
            ends = self.block([*s.body, *s.orelse], after, gives if sees else [])
        finally:
            self.quiet -= not sees
        before.update(dict.fromkeys(bindings(s.body)))
        ways = [] if ends else [after]
        converted = [] if ends else [self.changed]
        self.either(
            changed, self.changed, {x: union(elements.DEFAULT, to) for x, to in self.by.items()}
        )
        caught_with = self.changed
        for h in s.handlers:
            handled, self.changed = dict(before), caught_with
            if not self.block(h.body, handled, gives if sees else []):
                ways.append(handled)
                converted.append(self.changed)
        self.either(*converted or [caught_with])
        if not sees:
            self.unsure([s], env, gives)
            return self.block(s.finalbody, env, gives)
        for x in {x for way in ways for x in way}:
            env[x] = reduce(join, [way.get(x) for way in ways])
        return self.block(s.finalbody, env, gives) or not ways

    def unsure(self, stmts: list[ast.stmt], env: Env, gives: list | None) -> None:
        """Statements that may stop anywhere."""
        if gives is not None and any(isinstance(n, ast.Return) for s in stmts for n in ast.walk(s)):
            gives.append(None)
        env.update(dict.fromkeys(bindings(stmts)))

    def decided(self, test: ast.expr, env: Env) -> bool | None:
        """Whether a test holds for the call that's followed, if the kinds and
        values of its arguments say."""
        if not self.called:
            return None
        if isinstance(test, ast.UnaryOp) and isinstance(test.op, ast.Not):
            of = self.decided(test.operand, env)
            return None if of is None else not of
        if isinstance(test, ast.BoolOp):
            parts = [self.decided(x, env) for x in test.values]
            stops = isinstance(test.op, ast.Or)
            if stops in parts and None not in parts[: parts.index(stops)]:
                return stops
            return None if None in parts else not stops
        if isinstance(test, ast.Compare) and len(test.ops) == 1:
            a, b = (self.quietly(x, env) for x in (test.left, test.comparators[0]))
            op = test.ops[0]
            if a is None or b is None:
                return None
            if isinstance(op, (ast.Is, ast.IsNot)) and b.tag == NONE:
                return (a.tag == NONE) == isinstance(op, ast.Is)
            known = {a.tag, b.tag} <= {NUMBER, STRING} and None not in (a.of, b.of)
            if known and isinstance(op, (ast.Eq, ast.NotEq)):
                return (a.of == b.of) == isinstance(op, ast.Eq)
            return None
        k = self.quietly(test, env) if isinstance(test, (ast.Name, ast.Constant)) else None
        if k is not None and k.tag == NONE:
            return False
        return (
            bool(k.of) if k is not None and k.tag in (NUMBER, STRING) and k.of is not None else None
        )

    def once(self) -> bool:
        """Whether this is one run of some code, in which an `if` may not hold."""
        return bool(self.called or self.firsts)

    def branches(self, s: ast.If, env: Env, gives: list | None) -> bool:
        self.kind(s.test, env)
        self.asked(s.test, env)
        if ast.unparse(s.test) in ("TYPE_CHECKING", "typing.TYPE_CHECKING", IS_MAIN):
            return self.block(s.body, env, gives)
        one, other = dict(env), dict(env)
        self.quiet += self.once()
        before = self.changed
        try:
            ends = self.block(s.body, one, gives)
            after, self.changed = self.changed, before
            ends_other = self.block(s.orelse, other, gives)
        finally:
            self.quiet -= self.once()
        # what a function has done when it returns there counts for its caller
        if not (ends and s.body and isinstance(s.body[-1], ast.Raise)):
            self.either(after, self.changed)
        for x in {*one, *other}:
            a, b = one.get(x), other.get(x)
            env[x] = b if ends else a if ends_other else join(a, b)
        return ends and ends_other

    def loop(self, s: ast.For | ast.While, env: Env, gives: list | None) -> None:
        item, target, more = None, None, isinstance(s, ast.While)
        if isinstance(s, ast.While):
            self.kind(s.test, env)
        else:
            item, target = self.item(s.iter, self.kind(s.iter, env)), s.target

        def once(inside: Env, gives: list | None) -> Env:
            if target is None:
                self.asked(s.test, inside)
            else:
                self.each(target, s.iter, item, inside)
            self.block(s.body, inside, gives)
            return inside

        # a `break` or `continue` leaves with other values than the body's end
        jumps = any(isinstance(n, (ast.Break, ast.Continue)) for n in ast.walk(s))
        # a while loop's body may not run for the call that's followed
        self.quiet += bool(self.called) and more
        self.loops += 1
        try:
            if self.loops <= 2:
                # the first time, of which most is known
                self.firsts += 1
                before = self.changed
                try:
                    once(dict(env), [])
                finally:
                    self.firsts -= 1
                self.either(before, self.changed)
            if jumps or self.loops > 4:
                env.update(dict.fromkeys(bindings([s])))
            self.settle(bindings([s]), env, once)
            after = once(dict(env), gives)
        finally:
            self.loops -= 1
            self.quiet -= bool(self.called) and more
        for x, k in after.items():
            env[x] = join(env[x], k) if x in env and not jumps else env.get(x)
        self.block(s.orelse, dict(env), gives)

    def settle(self, names: list[str], env: Env, once: Callable) -> None:
        """What's true of the names at the start of each time around a loop."""
        for _ in range(4):
            self.quiet += 1
            try:
                after = once(dict(env), [])
            finally:
                self.quiet -= 1
            changed = [x for x in names if x in env and join(env[x], after.get(x)) != env[x]]
            if not changed:
                return
            env.update((x, join(env[x], after.get(x))) for x in changed)
        env.update(dict.fromkeys(names))

    def item(self, e: ast.expr, over: Kind | None) -> Kind | None:
        """What a loop over e, which is an `over`, gives each time."""
        if over is None:
            weights = isinstance(e, ast.Call) and last(e.func) == "parameters"
            return Kind(ARRAY) if weights and "parameters" not in self.methods else None
        if over.tag in (MODULE, FUNCTION, CLASS, NUMBER, NONE) or not self.can(over, "loop"):
            if over.tag != CLASS or hasattr(builtins, over.name):  # a metaclass may
                self.wrong(e, f"{show(e)} is {over.said()}, so it can't be looped over")
            return None
        if over.name == "torch.nn.ModuleList" and over.of:
            return part_of(over, over.of[0])
        if over.tag == OBJECT:
            return self.items_of(over, e)
        if over.tag == TUPLE and over.of:
            return reduce(join, over.of)
        return {ARRAY: Kind(ARRAY, of=over.of), SHAPE: Kind(NUMBER), STRING: Kind(STRING)}.get(
            over.tag
        )

    def items_of(self, data: Kind | None, e: ast.AST) -> Kind | None:
        """What each item of a dataset is, or each batch of a DataLoader's."""
        if data is None or data.tag != OBJECT:
            return None
        if data.node is None:
            return data.of if isinstance(data.of, Kind) else None
        f = self.method_of(data.node, "__getitem__")
        if f is None or len(f.args.args) != 2 or decorators(f):
            return None
        given: Env = dict.fromkeys(bindings(f.body))
        given.update(zip((a.arg for a in f.args.args), (data, Kind(NUMBER))))
        return self.through_body(f, data, given, e)

    def each(self, target: ast.expr, e: ast.expr, item: Kind | None, env: Env) -> None:
        """Assigns a loop's target."""
        self.assign(target, item, None, env)
        f = e.func if isinstance(e, ast.Call) else None
        called = self.quietly(f, env) if f is not None else None
        if called == Kind(CLASS, "range"):
            self.assign(target, Kind(NUMBER), None, env)
        elif called == Kind(CLASS, "enumerate") and isinstance(target, ast.Tuple) and e.args:
            if len(target.elts) == 2:
                over = self.quiet_item(e.args[0], env)
                self.each(target.elts[1], e.args[0], over, env)
                self.assign(target.elts[0], Kind(NUMBER), None, env)

    def quiet_item(self, e: ast.expr, env: Env) -> Kind | None:
        self.quiet += 1
        try:
            return self.item(e, self.kind(e, env))
        finally:
            self.quiet -= 1

    def assign(self, t: ast.expr, value: Kind | None, e: ast.expr | None, env: Env) -> None:
        if isinstance(t, ast.Name):
            env[t.id] = None if t.id in self.shared else value
        elif isinstance(t, ast.Starred):
            self.assign(t.value, None, None, env)
        elif isinstance(t, (ast.Tuple, ast.List)):
            parts: list[Kind | None] = [None] * len(t.elts)
            if value is not None and value.tag == NONE:
                self.wrong(
                    t, f"{'this' if e is None else show(e)} is None, so it can't be unpacked"
                )
            elif value is not None and value.tag == TUPLE:
                rest = any(isinstance(x, ast.Starred) for x in t.elts)
                if len(value.of) == len(t.elts) and not rest:
                    parts = list(value.of)
                elif value.name in LOOSE:
                    pass  # said by the translator, or only an annotation says so
                elif len(value.of) < len(t.elts) - rest or not rest:
                    self.wrong(t, f"{len(t.elts)} names for a tuple of {len(value.of)}")
            elif value is not None and value.tag in (SHAPE, ARRAY):
                part = Kind(NUMBER) if value.tag == SHAPE else Kind(ARRAY, of=value.of)
                parts = [part] * len(t.elts)
            elif isinstance(e, ast.List) and len(e.elts) == len(t.elts):
                before = dict(env)
                parts = [self.quietly(x, before) for x in e.elts]
            for x, k in zip(t.elts, parts):
                self.assign(x, k, None, env)
        elif isinstance(t, (ast.Attribute, ast.Subscript)):
            base = self.kind(t.value, env)
            self.hold(value, base)
            if isinstance(t, ast.Subscript):
                self.kind(t.slice, env)
                if base is not None and base.tag in (MODULE, FUNCTION, CLASS, NUMBER, STRING):
                    self.wrong(t, f"{show(t.value)} is {base.said()}, so `[...] =` can't be used")

    def asked(self, test: ast.expr, env: Env) -> None:
        """Forgets what a test may be about: isinstance(x, nn.Module)."""
        for n in ast.walk(test):
            # `if x:` is asked of what may be None
            about: list[ast.expr] = [n] if isinstance(n, ast.Name) else []
            if isinstance(n, ast.Call) and last(n.func) in ASKS:
                about = list(n.args)
            elif isinstance(n, ast.Compare) and isinstance(n.ops[0], (ast.Is, ast.IsNot)):
                about = [n.left, *n.comparators]
            for x in about:
                for y in ast.walk(x):
                    k = env.get(y.id) if isinstance(y, ast.Name) else None
                    if is_value(k) and (x is not n or k.tag == NONE):
                        env[y.id] = None

    def imported(self, s: ast.Import | ast.ImportFrom, env: Env) -> None:
        for a in s.names:
            x = a.asname or a.name.split(".")[0]
            if isinstance(s, ast.Import):
                env[x] = Kind(MODULE, a.name if a.asname else x)
                continue
            env[x] = None
            if s.level == 0 and s.module in self.names.modules:
                env[x] = self.of_library(s.module, a.name, s)
            elif s.level == 0 and f"{s.module}.{a.name}" in self.names.modules:
                env[x] = Kind(MODULE, f"{s.module}.{a.name}")

    def of_library(self, module: str, x: str, e: ast.AST) -> Kind | None:
        """What a module's name x is. There may be none."""
        if x.startswith("_") or module not in self.names.modules:
            return None
        tag = self.names.modules[module].get(x)
        q = f"{module}.{x}"
        if elements.named(x) in elements.SIZES and module == "torch":
            return Kind(OBJECT, "torch.dtype", of=frozenset({elements.named(x)}))
        if tag is None:
            root = module.split(".")[0]
            if (
                x in self.stored
                or x in self.named
                or self.asks_version
                or q in self.stubs.functions
            ):
                return None
            also = " (arrays have one)" if x in self.names.methods and root == "torch" else ""
            library = (
                f"{LIBRARIES[root]} {self.names.versions.get(root, self.names.versions['math'])}"
            )
            self.wrong(e, f"{library} has no `{q}`{also}")
            return None
        return None if tag == "value" else Kind(tag, q)

    # ---- expressions ----

    def quietly(self, e: ast.expr, env: Env) -> Kind | None:
        """What e is, where what's wrong in it is reported elsewhere."""
        self.quiet += 1
        changed = self.changed  # it has been gone through, so it converts nothing more
        try:
            return self.kind(e, env)
        finally:
            self.quiet -= 1
            self.changed = changed

    def kind(self, e: ast.expr, env: Env) -> Kind | None:
        """What e is, after going through its parts."""
        if isinstance(e, ast.Name):
            return self.name(e.id, env)
        if isinstance(e, ast.Constant):
            if isinstance(e.value, (int, float)):
                return Kind(NUMBER, of=e.value)
            if e.value is None:
                return Kind(NONE)
            return Kind(STRING, of=e.value) if isinstance(e.value, str) else None
        if isinstance(e, (ast.Tuple, ast.List)):
            items = [self.kind(x, env) for x in e.elts]
            if isinstance(e, ast.List):
                self.hold(*items)
                return Kind(LIST)
            starred = any(isinstance(x, ast.Starred) for x in e.elts)
            return None if starred else Kind(TUPLE, of=tuple(items))
        if isinstance(e, ast.Attribute):
            return self.attribute(e, self.kind(e.value, env))
        if isinstance(e, ast.Call):
            return self.call(e, env)
        if isinstance(e, ast.BinOp):
            return self.operator(e, e.op, e.left, e.right, env)
        if isinstance(e, ast.Subscript):
            return self.subscript(e, env)
        if isinstance(e, ast.UnaryOp):
            of = self.kind(e.operand, env)
            if isinstance(e.op, ast.Not):
                return Kind(NUMBER)
            if of is None or of.tag not in (NUMBER, ARRAY):
                symbol = {ast.USub: "-", ast.UAdd: "+", ast.Invert: "~"}[type(e.op)]
                own = of is None or of.node is not None or of.tag == SELF
                own = own or of.tag == OBJECT and of.name not in self.names.objects
                if not own and not (of.tag == CLASS and not hasattr(builtins, of.name)):
                    what = f"{show(e.operand)} is {of.said()}"
                    self.wrong(e, f"{what}, so `{symbol}` can't be used on it")
                return None
            if of.tag == NUMBER:
                plain = isinstance(e.op, ast.USub) and of.of is not None
                return Kind(NUMBER, of=-of.of if plain else None)
            if isinstance(e.op, ast.USub) and of.of == elements.BOOL:
                message = "`-` doesn't take bools (`~x` is the opposite of a mask)"
                self.refuse(e, e.operand, of.of, message)
            if isinstance(e.op, ast.Invert) and of.of is not None and of.of <= elements.FLOATS:
                self.refuse(e, e.operand, of.of, "`~` takes bools or ints")
            return of
        if isinstance(e, ast.Compare):
            kinds = [self.kind(x, env) for x in [e.left, *e.comparators]]
            if len(kinds) == 2 and not isinstance(e.ops[0], (ast.Is, ast.IsNot, ast.In, ast.NotIn)):
                tags = {k.tag for k in kinds if k is not None}
                if ARRAY in tags and None not in kinds and tags <= {ARRAY, NUMBER}:
                    return Kind(ARRAY, of=elements.BOOL)
                return Kind(NUMBER) if tags == {NUMBER} and None not in kinds else None
            return None
        if isinstance(e, ast.BoolOp):
            inner = dict(env)
            self.uncertain += 1
            for x in e.values:
                self.hold(self.kind(x, inner))
                self.asked(x, inner)
                if self.once():
                    break  # the others may not run
            self.uncertain -= 1
            return None
        if isinstance(e, ast.IfExp):
            self.kind(e.test, env)
            inner = dict(env)
            self.asked(e.test, inner)
            self.quiet += self.once()
            self.uncertain += 1
            try:
                a, b = self.kind(e.body, inner), self.kind(e.orelse, inner)
            finally:
                self.quiet -= self.once()
                self.uncertain -= 1
            return join(a, b)
        if isinstance(e, (ast.ListComp, ast.SetComp, ast.GeneratorExp, ast.DictComp)):
            self.comprehension(e, env)
            return Kind(LIST) if isinstance(e, ast.ListComp) else None
        if isinstance(e, ast.JoinedStr):
            for x in e.values:
                if isinstance(x, ast.FormattedValue):
                    self.kind(x.value, env)
            return Kind(STRING)
        if isinstance(e, ast.NamedExpr):
            value = self.kind(e.value, env)
            self.assign(e.target, value, None, env)
            return value
        if not isinstance(e, ast.Lambda):
            for x in ast.iter_child_nodes(e):
                if isinstance(x, ast.expr):
                    self.hold(self.kind(x, env))
        return None

    def comprehension(self, e: ast.expr, env: Env) -> Kind | None:
        """Goes through one, and says what its items are."""
        inner = dict(env)
        for g in e.generators:
            item = self.item(g.iter, self.kind(g.iter, inner))
            inner.update(dict.fromkeys(stores(g.target)))
            self.each(g.target, g.iter, item, inner)
            for test in g.ifs:
                self.kind(test, inner)
                self.asked(test, inner)
        some = self.once() and any(g.ifs for g in e.generators)
        self.quiet += some
        self.loops += 1
        try:
            parts = [e.key, e.value] if isinstance(e, ast.DictComp) else [e.elt]
            return [self.kind(x, inner) for x in parts][-1]
        finally:
            self.quiet -= some
            self.loops -= 1

    def name(self, x: str, env: Env) -> Kind | None:
        if x in env:
            return None if x in self.shared else env[x]
        if x in self.top:
            return None if x in self.shared else self.top[x]
        if x in ("NotImplemented", "Ellipsis") or x in self.bound:
            return None
        of = getattr(builtins, x, None)
        if isinstance(of, type):
            return Kind(CLASS, x)
        return Kind(FUNCTION, x) if callable(of) else None

    def attribute(self, e: ast.Attribute, of: Kind | None) -> Kind | None:
        x = e.attr
        if of is None or x.startswith("_"):
            return None
        if of.tag == MODULE:
            return self.of_library(of.name, x, e)
        if of.tag in (NETWORK, SELF, OBJECT) and of.node is not None and x in self.stored:
            return part_of(of, self.of_self(of, x))
        if x in self.stored or x in self.named or self.sets_any:
            return None
        if of.tag == ARRAY:
            if x not in self.names.array:
                self.wrong(e, f"{show(e.value)} is an array, which has no `{x}`")
                return None
            if x in self.names.methods:
                return Kind(FUNCTION, f"torch.Tensor.{x}")
            if x == "dtype":
                return None if of.of is None else Kind(OBJECT, "torch.dtype", of=of.of)
            tag = ARRAY_VALUES.get(x)
            if tag == ARRAY:
                return of if x not in ("real", "imag") else Kind(ARRAY)
            return None if tag is None else Kind(tag)
        if of.tag == TUPLE and of.name in PLACES and x in ("values", "indices"):
            return of.of[x == "indices"]
        has = self.has(of)
        if has is not None and x not in has:
            also = ""
            if of.tag != NUMBER and x in self.names.array:
                also = " (arrays have one)"
            self.wrong(e, f"{show(e.value)} is {of.said()}, which has no `{x}`{also}")
        return None

    def has(self, of: Kind) -> set[str] | None:
        """The attributes of a kind of thing, if they're known."""
        if of.tag == NUMBER:
            return {*dir(int), *dir(float), "bit_count", "is_integer"}
        if of.tag == STRING:
            return set(dir(str))
        if of.tag == SHAPE:
            return {*dir(tuple), "numel"}
        if of.tag in (TUPLE, LIST, NONE):
            if of.name:
                return None  # x.topk(k).indices
            return set(dir({TUPLE: tuple, LIST: list, NONE: None}[of.tag]))
        if of.tag == CLASS and isinstance(getattr(builtins, of.name, None), type):
            return set(dir(getattr(builtins, of.name)))
        if of.tag == FUNCTION and of.node is None and not of.name.startswith("numpy."):
            return set(dir(len)) | set(dir(find)) | {"cache_clear", "cache_info", "register"}
        if of.tag == OBJECT:
            return self.names.objects.get(of.name)
        if of.tag == NETWORK and of.node is None:
            own = self.names.networks.get(of.name)
            if own is None or "index" in self.names.can[of.name]:
                return None  # a ModuleDict's items are attributes
            return own | self.names.network
        if of.tag == NETWORK:
            chain = self.chain(of.node)
            if chain is None:
                return None
            classes, base = chain
            if "index" in self.names.can[base] or any(
                "__getattr" in x for c in classes for x in bindings(c.body)
            ):
                return None
            own = {x for c in classes for x in bindings(c.body)}
            return own | self.names.networks[base] | self.names.network
        return None

    def chain(self, cls: ast.ClassDef) -> tuple[list[ast.ClassDef], str] | None:
        """A class, those of the file that it's from, and the one of torch.nn
        that they're from."""
        out = [cls]
        while len(out) < 10:
            c = out[-1]
            if len(c.bases) != 1 or c.keywords or c.decorator_list:
                return None
            base = self.quietly(c.bases[0], {})
            if base is None or base.tag != CLASS:
                return None
            if base.node is None:
                return (out, base.name) if base.name in self.names.networks else None
            out.append(base.node)
        return None

    def classes_of(self, cls: ast.ClassDef) -> list[ast.ClassDef] | None:
        """A class and those of the file that it's from, if it's from nothing else
        but a network or a dataset of PyTorch's."""
        out = [cls]
        while len(out) < 10:
            c = out[-1]
            if c.keywords or c.decorator_list or len(c.bases) > 1:
                return None
            if not c.bases:
                return out
            base = self.quietly(c.bases[0], {})
            if base is None or base.tag != CLASS:
                return None
            if base.node is None:
                plain = base.name in ("object", "torch.utils.data.Dataset")
                return out if plain or base.name in self.names.networks else None
            out.append(base.node)
        return None

    def method_of(self, cls: ast.ClassDef, name: str) -> ast.FunctionDef | None:
        """The method that an object of a class has by a name, if it's certain."""
        for c in self.classes_of(cls) or ():
            for f in c.body:
                if getattr(f, "name", None) == name:
                    return f if isinstance(f, ast.FunctionDef) else None
        return None

    def of_self(self, of: Kind, x: str) -> Kind | None:
        """What self.x is, if one statement sets the x of such an object."""
        if x in self.set_by_name or self.sets_any or x not in self.sets:
            return None
        classes = self.classes_of(of.node) or [of.node]
        related = {c.name for c in classes}
        if of.tag == SELF:  # it may be of a class that's from this one
            for c in self.classes.values():
                if any(b is of.node for b in self.classes_of(c) or [c]):
                    related.add(c.name)
        if sum(n for c, n in self.sets[x].items() if c in related) != 1:
            return None
        key = (of.name, x, of.of)
        try:
            if key not in self.attributes:
                self.attributes[key] = None
                self.attributes[key] = self.stored_in(of, classes, x)
        except TypeError:
            return None
        return self.attributes[key]

    def stored_in(self, of: Kind, classes: list[ast.ClassDef], x: str) -> Kind | None:
        for f in (f for c in classes for f in c.body if isinstance(f, ast.FunctionDef)):
            for s in ast.walk(f):
                if not isinstance(s, ast.Assign) or not any(
                    isinstance(t, ast.Attribute) and t.attr == x and last(t.value) == "self"
                    for t in s.targets
                ):
                    continue
                env: Env = dict.fromkeys(a.arg for a in parameters(f))
                # an array that's given to the constructor, which always keeps it
                always = f.name == "__init__" and s in f.body
                if always:
                    given = dict(of.of) if of.tag != SELF and isinstance(of.of, tuple) else {}
                    env = {a.arg: self.annotated(a.annotation) for a in parameters(f)}
                    env = {y: given.get(y) or k for y, k in env.items()}
                found = self.quietly(s.value, {**env, **dict.fromkeys(bindings(f.body))})
                if found is None or found.tag not in (NETWORK, NUMBER, ARRAY):
                    return None
                if found.tag == NUMBER:
                    return Kind(NUMBER)
                if found.tag == ARRAY and (not always or self.converts and of.tag != OBJECT):
                    return None
                if found.name in LISTS_OF_NETWORKS and x in self.grown:
                    return Kind(NETWORK, found.name)
                return found
        return None

    def can(self, k: Kind, use: str) -> bool:
        """Whether a kind of thing can be called, indexed or looped over, or
        has a length. Yes if it isn't known."""
        if k.tag == NETWORK and k.node is not None:
            chain = self.chain(k.node)
            if chain is None:
                return True
            classes, base = chain
            method = {"index": "__getitem__", "loop": "__iter__", "len": "__len__"}.get(use, "")
            own = {x for c in classes for x in bindings(c.body)}
            return method in own or use in self.names.can[base] or "__getitem__" in own
        if k.tag in (NETWORK, OBJECT):
            can = self.names.can.get(k.name)
            return can is None or use in can or (use == "loop" and "index" in can)
        return k.tag not in {
            "call": {MODULE, NUMBER, STRING, ARRAY, SHAPE, TUPLE, LIST, NONE},
            "index": {MODULE, FUNCTION, NUMBER, NONE},
            "loop": {MODULE, FUNCTION, NUMBER, NONE},
            "len": {MODULE, FUNCTION, NUMBER, CLASS, NONE},
        }.get(use, set())

    def subscript(self, e: ast.Subscript, env: Env) -> Kind | None:
        of, index = self.kind(e.value, env), self.kind(e.slice, env)
        if of is None:
            return None
        plain = of.tag == CLASS and isinstance(getattr(builtins, of.name, None), type)
        if plain and not hasattr(getattr(builtins, of.name), "__class_getitem__"):
            if of.name != "type":
                self.wrong(e, f"{show(e.value)} is a class, so it can't be indexed")
            return None
        if not self.can(of, "index"):
            self.wrong(e, f"{show(e.value)} is {of.said()}, so it can't be indexed")
            return None
        if of.tag == ARRAY:
            for x in e.slice.elts if isinstance(e.slice, ast.Tuple) else [e.slice]:
                parts = [x.lower, x.upper, x.step] if isinstance(x, ast.Slice) else [x]
                for part in parts:
                    k = None if part is None else self.quietly(part, env)
                    if is_never_array(k) and k.tag not in (SHAPE, TUPLE, LIST, NONE):
                        self.wrong(e, f"{show(part)} is {k.said()}, so it can't be an index")
                    if k is not None and k.tag == ARRAY and k.of and k.of <= elements.FLOATS:
                        self.refuse(e, part, k.of, "an index has ints or bools")
            return of
        if of.name == "torch.nn.ModuleList" and of.of:
            one = index is not None and index.tag == NUMBER
            return part_of(of, of.of[0]) if one else None
        if of.tag == OBJECT and index is not None and index.tag == NUMBER:
            return None if of.name.endswith("DataLoader") else self.items_of(of, e)
        if of.tag == SHAPE and not isinstance(e.slice, ast.Slice):
            return Kind(NUMBER) if index is not None and index.tag == NUMBER else None
        if of.tag in (STRING, LIST, TUPLE) and isinstance(e.slice, ast.Tuple):
            self.wrong(e, f"{show(e.value)} is {of.said()}, so it has only one index")
        if of.tag == TUPLE and isinstance(e.slice, ast.Constant) and type(e.slice.value) is int:
            if e.slice.value < len(of.of):
                return of.of[e.slice.value]
        return Kind(of.tag) if of.tag in (SHAPE, STRING) else None

    def operator(
        self, e: ast.AST, op: ast.operator, left: ast.expr, right: ast.expr, env: Env
    ) -> Kind | None:
        a, b = self.kind(left, env), self.kind(right, env)
        if a is None or b is None:
            return None
        if {a.tag, b.tag} <= {ARRAY, NUMBER} and ARRAY in (a.tag, b.tag):
            symbol = OPERATORS.get(type(op)) or BITWISE[type(op)]
            return Kind(ARRAY, of=self.arithmetic(e, symbol, left, a, right, b))
        if type(op) not in OPERATORS:
            return None
        if STRING in (a.tag, b.tag) or SHAPE in (a.tag, b.tag):
            return None
        for x, k in ((left, a), (right, b)):
            if k.tag == NONE and {a.tag, b.tag} <= {NONE, ARRAY, NUMBER}:
                self.wrong(e, f"{show(x)} is None, so `{OPERATORS[type(op)]}` can't be used on it")
                return None
        if {a.tag, b.tag} & {TUPLE, LIST, NONE}:
            return None
        for x, k in ((left, a), (right, b)):
            other = b if k is a else a
            if k.tag in (MODULE, FUNCTION, CLASS) or (k.tag == NETWORK and k.node is None):
                if k.tag == CLASS and not hasattr(builtins, k.name):
                    continue
                if other.tag in (SELF, OBJECT) or (other.tag in (CLASS, NETWORK) and other.node):
                    continue  # it may say what the operator does
                symbol = OPERATORS[type(op)] + ("=" if isinstance(e, ast.AugAssign) else "")
                self.wrong(e, f"{show(x)} is {k.said()}, so `{symbol}` can't be used on it")
                return None
        return Kind(NUMBER) if a.tag == b.tag == NUMBER else None

    # ---- calls ----

    def call(self, e: ast.Call, env: Env) -> Kind | None:
        f = self.kind(e.func, env)
        values = [a.value if isinstance(a, ast.Starred) else a for a in e.args]
        given = [self.kind(a, env) for a in values]
        for k in e.keywords:
            self.kind(k.value, env)
        if last(e.func) in CONVERTS | {"float"} and isinstance(e.func, ast.Attribute):
            self.converting(e, f, values, given, env)
        if f is None and last(e.func) in ("long", "int", "bool", "byte", "short"):
            # which networks don't have, so it's an array whatever else is known
            if isinstance(e.func, ast.Attribute) and not given and not e.keywords:
                if self.quietly(e.func.value, env) is None and last(e.func) not in self.methods:
                    return Kind(ARRAY, of=frozenset({elements.CONVERTS[last(e.func)]}))
        followed = f is not None and (f.tag == NETWORK or f.tag == FUNCTION and f.node is not None)
        if not followed:
            keywords = [self.quietly(k.value, env) for k in e.keywords]
            self.hold(*given, *keywords)
            if f is None and any(x in (last(e.func) or "").lower() for x in MAY_CONVERT):
                self.lose(*given, *keywords)
        if f is None:
            return self.of_method(e, env)
        if not self.can(f, "call"):
            self.wrong(e, f"{show(e.func)} is {f.said()}, so it can't be called")
            return None
        starred = any(isinstance(a, ast.Starred) for a in e.args)
        if f.tag == FUNCTION and f.node is not None:
            return self.follow(f.node, None, e, env)
        if f.tag in (NETWORK, SELF):
            return self.run_network(f, e, env)
        if f.tag == CLASS:
            return self.made(f, e, given, starred, env)
        if f.tag != FUNCTION:
            return None
        if f.name in ("len", "sum", "max", "min") and len(given) == 1 and given[0] is not None:
            use = "len" if f.name == "len" else "loop"
            if not starred and given[0].tag != CLASS and not self.can(given[0], use):
                what = "has no length" if use == "len" else "can't be looped over"
                self.wrong(e, f"{show(e.args[0])} is {given[0].said()}, which {what}")
                return None
            return Kind(NUMBER) if use == "len" else None
        return self.library_call(f.name, e, env)

    def converting(self, e: ast.Call, f: Kind | None, values, given, env: Env) -> None:
        """Notes what x.half() or x.to(...) converts, if it's a network."""
        name, own = e.func.attr, self.quietly(e.func.value, env)
        if own is not None and own.tag == NETWORK and name not in self.methods:
            to: Any = elements.CONVERTS.get(name)
            if to is None:
                named = {k.arg: k.value for k in e.keywords}
                to = self.converted(SAME, e, list(e.args), named, env)
            else:
                to = frozenset({to})
            self.converted_network(e, own, to)
            self.conversion(e, True)
            return
        if f is not None and f.node is not None:
            return
        dtyped = name not in ("to", "type") or any(k.arg in ("dtype", "other") for k in e.keywords)
        for a, k in zip(values, given):
            if k is None:
                dtyped |= "device" not in (last(a) or "")
            else:
                dtyped |= k.tag == ARRAY or k.tag == OBJECT and k.name == "torch.dtype"
        if dtyped:
            self.conversion(e, own is not None and own.tag == ARRAY)
        else:
            self.conversion(e, True)

    def of_method(self, e: ast.Call, env: Env) -> Kind | None:
        """A call of a method of one of the file's networks."""
        if not isinstance(e.func, ast.Attribute):
            return None
        own = self.quietly(e.func.value, env)
        name = e.func.attr
        if own is not None and own.tag == NETWORK and name in RETURNS_SELF:
            if name not in self.methods and name not in self.stored:
                return own
        if own is None or own.tag not in (NETWORK, SELF, OBJECT) or own.node is None:
            return None
        return self.method(own, e.func.attr, e, env)

    def method(self, own: Kind, name: str, e: ast.Call, env: Env) -> Kind | None:
        if name in self.stored:
            return None
        for c in self.classes_of(own.node) or [own.node]:
            for f in c.body:
                if isinstance(f, ast.FunctionDef) and f.name == name:
                    if decorators(f) & {"property", "classmethod"}:
                        return None
                    return self.follow(f, own, e, env)
        return None

    def run_network(self, f: Kind, e: ast.Call, env: Env) -> Kind | None:
        if f.node is not None:
            return self.method(f, "forward", e, env)
        if f.name == "torch.nn.Sequential" and f.of and any(p and p.node for p in f.of):
            x = self.kind(e.args[0], env) if len(e.args) == 1 and not e.keywords else None
            for part in f.of:
                x = self.applied(part_of(f, part), x, e)
            return x
        if "MaxPool" in f.name:
            return None  # return_indices gives two
        out = self.library_call(f"{f.name}.forward", e, env)
        x = self.quietly(e.args[0], env) if e.args else None
        if x is None or x.tag != ARRAY:
            return out
        if f.name.endswith((".MSELoss", ".L1Loss", ".SmoothL1Loss")) and len(e.args) == 2:
            name = {"M": "mse_loss", "L": "l1_loss", "S": "smooth_l1_loss"}[f.name[9]]
            loss = self.loss(e, name, e.args, [x, self.quietly(e.args[1], env)])
            return Kind(ARRAY, of=loss)
        why, gives = self.through(f, x.of, self.weights_of(f))
        if why is not None:
            self.refuse(e, e.args[0], x.of, why)
        want = elements.NETWORKS_WANT.get(f.name)
        if want is not None and want[0] == 1:
            named = {k.arg: k.value for k in e.keywords}
            if f.name.endswith(".CrossEntropyLoss"):
                self.of_target(e, e.args[1] if len(e.args) > 1 else named.get("target"), env)
            self.has_dtype(want, f.name.rpartition(".")[2], e, e.args, named, env)
            gives = x.of
        return Kind(ARRAY, of=gives) if out is not None and out.tag == ARRAY else out

    def applied(self, net: Kind | None, x: Kind | None, e: ast.Call) -> Kind | None:
        """What one of a Sequential's networks gives for an array."""
        if net is None or net.tag != NETWORK or x is None or x.tag != ARRAY:
            return None
        if net.node is None:
            why, gives = self.through(net, x.of, self.weights_of(net))
            if why is not None:
                self.refuse(e, e.func, x.of, why)
            return Kind(ARRAY, of=gives)
        f = self.method_of(net.node, "forward")
        if f is None or decorators(f) - PLAIN or len(f.args.args) < 2:
            return None
        given: Env = dict.fromkeys([*bindings(f.body), *(a.arg for a in parameters(f))])
        given.update((y, self.quietly(d, {})) for y, d in defaults(f))
        given[f.args.args[0].arg], given[f.args.args[1].arg] = net, x
        return self.through_body(f, net, given, e)

    def made(
        self, f: Kind, e: ast.Call, given: list[Kind | None], starred: bool, env: Env
    ) -> Kind | None:
        """What calling a class makes."""
        if f.node is not None:
            chain = self.chain(f.node)
            if chain is None:
                if self.classes_of(f.node) is None:
                    return None
                self.hold(*given)
                return Kind(OBJECT, f.name, f.node, self.given_to(f, e, env))
            for m in (m for c in chain[0] for m in c.body):
                if getattr(m, "name", None) == "__init__" and isinstance(m, ast.FunctionDef):
                    unknown = starred or any(k.arg is None for k in e.keywords)
                    names = [a.arg for a in [*m.args.posonlyargs, *m.args.args]][1:]
                    why = None if unknown or m.decorator_list else miscounted(m, names, e)
                    if why is not None:
                        self.wrong(e, f"{show(e)}: {why}")
                    break
            of = self.given_to(f, e, env)
            return self.new_network(Kind(NETWORK, f.name, f.node, of), e, given, env)
        if f.name in self.names.networks:
            self.library_call(f"{f.name}.__init__", e, env)
            parts = f.name == "torch.nn.Sequential" and not starred and not e.keywords
            of = tuple(given) if parts else None
            if f.name == "torch.nn.ModuleList" and len(e.args) == 1:
                of = self.all_alike(e.args[0], env)
            return self.new_network(Kind(NETWORK, f.name, of=of), e, given, env)
        if f.name in self.names.objects:
            of = None
            if f.name.endswith(".DataLoader"):
                plain = all(k.arg not in ("collate_fn", "batch_size", None) or (
                    k.arg == "batch_size") for k in e.keywords)  # fmt: skip
                data = given[0] if given and not starred else None
                if plain and data is not None:
                    # a batch of numbers is an array, and one of tuples a list
                    batch = self.items_of(data, e)
                    if batch is not None and batch.tag == ARRAY:
                        of = batch
                    elif batch is not None and batch.tag == TUPLE:
                        same = (None if k and k.tag in COLLATED else k for k in batch.of)
                        of = Kind(TUPLE, "batch", of=tuple(same))
            if f.name.endswith(".TensorDataset"):
                items: list[Kind | None] | None = []
                for a, k in zip(e.args, given):
                    if not isinstance(a, ast.Starred):
                        items.append(k)
                    elif k is not None and k.tag == TUPLE:
                        items += k.of
                    else:
                        items = None
                        break
                of = None if items is None else Kind(TUPLE, "item", of=tuple(items))
            if f.name.endswith(".Subset") and given and not starred:
                of = self.items_of(given[0], e)
            return Kind(OBJECT, f.name, of=of)
        if f.name in ("int", "float", "bool"):
            return Kind(NUMBER)
        if f.name == "str":
            return Kind(STRING)
        if f.name == "range" and not starred:
            for a, k in zip(e.args, given):
                if k is not None and k.tag not in (NUMBER, ARRAY, SELF):
                    self.wrong(e, f"`range` takes ints, and {show(a)} is {k.said()}")
        if f.name in ("enumerate", "list", "tuple", "set", "zip", "reversed", "sorted"):
            for a, k in zip(e.args if f.name == "zip" else e.args[:1], given):
                if starred or k is None or (k.tag == CLASS and k.node is not None):
                    continue
                if not self.can(k, "loop") or k.tag == CLASS and hasattr(builtins, k.name):
                    self.wrong(e, f"{show(a)} is {k.said()}, which can't be looped over")
                    break
        return None

    def new_network(self, net: Kind, e: ast.Call, given: list[Kind | None], env: Env) -> Kind:
        net = replace(net, made=self.identity(e))
        given = [*given, *(self.quietly(k.value, env) for k in e.keywords)]
        self.hold(*given)
        plain = (NUMBER, STRING, ARRAY, SHAPE, NONE, CLASS, FUNCTION)
        exprs = [*e.args, *(k.value for k in e.keywords)]
        # one that's given others may have them, unless they're made right there
        if any(
            (k is None or k.tag not in plain and k.name != "torch.dtype")
            and not isinstance(x, ast.Call)
            for x, k in zip(exprs, given)
        ):
            self.hold(net)
        if net.node is None:
            dtypes = [k for k in e.keywords if k.arg in ("dtype", None)]
            if dtypes:
                to = self.dtype(dtypes[0].value, env) if dtypes[0].arg else None
                if to is None or net.made is None or e in self.in_classes:
                    self.converts = True
                else:
                    self.set_weights(net.made, to, True)
        return net

    def given_to(self, f: Kind, e: ast.Call, env: Env) -> tuple | None:
        """The arrays that an object is made with, by the constructor's names."""
        m = self.method_of(f.node, "__init__")
        if m is None or m.decorator_list:
            return None
        self.quiet += 1  # what's wrong with the number of them is found elsewhere
        try:
            given = self.arguments(m, Kind(SELF, f.name, f.node), e, env)
        finally:
            self.quiet -= 1
        if given is None:
            return None
        if not self.quiet:
            self.arguments(m, Kind(SELF, f.name, f.node), e, env)
        own = m.args.args[0].arg if m.args.args else None
        found = {x: k for x, k in given.items() if k is not None and k.tag == ARRAY and x != own}
        return tuple(sorted(found.items(), key=lambda item: item[0])) or None

    def all_alike(self, e: ast.expr, env: Env) -> tuple | None:
        """The one kind of the networks in a list, as a tuple of it."""
        if isinstance(e, ast.ListComp):
            kinds = [self.comprehension(e, env)]
        elif isinstance(e, ast.List) and e.elts:
            kinds = [self.quietly(x, env) for x in e.elts]
        else:
            return None
        k = reduce(join, kinds)
        return (k,) if k is not None and k.tag == NETWORK else None

    def library_call(self, q: str, e: ast.Call, env: Env) -> Kind | None:
        """A call of a function of PyTorch, or a method of an array, by the
        stubs."""
        name = q.rpartition(".")[2]
        method = q.startswith("torch.Tensor.")
        if method and name in COUNTS:
            return Kind(NUMBER)
        if method and name == "size":
            return Kind(NUMBER) if e.args or e.keywords else Kind(SHAPE)
        if q in ("time.time", "time.perf_counter", "time.monotonic"):
            return Kind(NUMBER)
        if q == "torch.utils.data.random_split" and len(e.args) > 1:
            parts = e.args[1].elts if isinstance(e.args[1], (ast.List, ast.Tuple)) else []
            of = self.items_of(self.quietly(e.args[0], env), e)
            if parts and not any(isinstance(x, ast.Starred) for x in parts):
                part = Kind(OBJECT, "torch.utils.data.Subset", of=of)
                return Kind(TUPLE, "parts", of=(part,) * len(parts))
            return None
        own = self.quietly(e.func.value, env) if method else None
        callee = None if name in TAKES_LISTS else self.stubs.functions.get(q)
        if name in TAKES_LISTS and q.startswith("torch."):
            return Kind(ARRAY, of=self.elements(q, e, env))
        library = q.startswith("torch.") and not q.startswith("torch.nn.")
        places = (
            library
            and name in elements.WITH_PLACES
            and (
                any(k.arg == "dim" for k in e.keywords)
                or [k and k.tag for k in (self.quietly(a, env) for a in e.args)][not method :][:1]
                == [NUMBER]
            )
        )
        if places or library and name in elements.PLACES:
            x = own if method else self.quietly(e.args[0], env) if e.args else None
            same = x.of if x is not None and x.tag == ARRAY else None
            return Kind(TUPLE, name, of=(Kind(ARRAY, of=same), Kind(ARRAY, of=elements.LONG)))
        if library and name in elements.WITH_PLACES:
            # with something else, it may be two arrays or one
            alone = len(e.args) + method == 1 and not e.keywords
            return Kind(ARRAY, of=self.elements(q, e, env, own)) if alone else None
        if q.startswith("math.") and name not in OVERLOADED:
            return Kind(NUMBER)
        known = q in self.table.rows or q == "torch.einsum"
        if callee is None and known and name not in VARIES:
            return Kind(ARRAY, of=self.elements(q, e, env, own))
        if callee is None or q.split(".")[0] not in ("torch", "builtins"):
            return None
        for i, (x, value) in enumerate(
            [*((None, a) for a in e.args), *((k.arg, k.value) for k in e.keywords)]
        ):
            if isinstance(value, ast.Starred):
                break
            if x is None and i >= len(e.args):
                break
            k = self.quietly(value, env)
            if not is_never_array(k) or k.tag in (STRING, SHAPE):
                continue
            wants = {wanted(ov, i + method if x is None else x) for ov in callee.overloads}
            if k.tag in (TUPLE, LIST, NONE) and wants != {"an array"}:
                continue
            if wants and wants <= {"an array", "an int"}:
                want = "an array" if "an array" in wants else "an int"
                said = f"`{ast.unparse(e.func)}`" if len(ast.unparse(e.func)) < 40 else f"`{name}`"
                self.wrong(value, f"{said} takes {want} here, and {show(value)} is {k.said()}")
                return None
        if name == "where" and len(e.args) == 3:
            return Kind(ARRAY, of=self.elements(q, e, env, own))
        if q.startswith("builtins.") or name in VARIES:
            return None
        if any(k.arg is None or k.arg.startswith(("return_", "as_")) for k in e.keywords):
            return None
        if q.startswith("torch.nn.") and not q.startswith(
            ("torch.nn.functional.", "torch.nn.util")
        ):
            of = None  # a network's (see run_network)
        else:
            of = self.elements(q, e, env, own)
        returns = [ov.sig["ret"] for ov in callee.overloads]
        if all(r[0] == "Array" for r in returns):
            return Kind(ARRAY, of=of)
        if all(r[0] == "Tuple" and r[1] == returns[0][1] for r in returns):
            if all(item[0] == "Array" for item in returns[0][1]) and returns[0][1]:
                return Kind(TUPLE, name, of=(Kind(ARRAY),) * len(returns[0][1]))
        return None


FUNCTIONS = (ast.FunctionDef, ast.AsyncFunctionDef)


def wanted(ov: Any, at: int | str) -> str | None:
    """Whether a stub's parameter, by its place or its name, is an array or an
    int."""
    types = dict(ov.sig["params"])
    places = [p for p in ov.params if p.kind != "keyword"]
    p = None
    if isinstance(at, str):
        p = next((p for p in ov.params if p.name == at), None)
    elif places:
        p = places[at] if at < len(places) else places[-1]
        p = p if at < len(places) or p.kind == "varargs" else None
    if (
        p is None
        or p.optional
        or p.value is not None
        or p.module is not None
        or p.items is not None
    ):
        return None
    if p.shape:
        return "an int"
    t = types.get(p.ir_name)
    return {"Array": "an array", "Int": "an int"}.get(t[0]) if t else None


def narrower(k: Kind | None, hint: Kind | None) -> Kind | None:
    """What's known of a value, and of its annotation."""
    if k is None or hint is None:
        return k or hint
    if k.tag == hint.tag == ARRAY:
        both = k.of & hint.of if None not in (k.of, hint.of) else k.of or hint.of
        return Kind(ARRAY, of=both or hint.of)
    if k.tag == hint.tag == TUPLE and len(k.of) == len(hint.of):
        return Kind(TUPLE, k.name, of=tuple(map(narrower, k.of, hint.of)))
    return k


def is_value(k: Kind | None) -> bool:
    return (
        k is not None
        and k.tag not in (MODULE, SELF)
        and not (k.tag in (CLASS, FUNCTION) and k.node is not None)
    )


def is_never_array(k: Kind | None) -> bool:
    """Whether it's surely no array, and nothing that PyTorch can use as one,
    or as an int."""
    if k is None:
        return False
    if k.tag == CLASS:
        return k.node is None
    if k.tag == OBJECT:
        return k.node is None and k.name not in ("torch.device", "torch.dtype")
    return k.tag in (MODULE, FUNCTION, NETWORK, STRING, SHAPE, TUPLE, LIST, NONE)


def show(e: ast.expr) -> str:
    text = ast.unparse(e)
    return f"`{text}`" if len(text) < 60 and "\n" not in text else "this"


def is_empty(f: ast.FunctionDef) -> bool:
    """Whether it's only a declaration, whose body is somewhere else."""
    return all(
        isinstance(s, ast.Pass) or isinstance(s, ast.Expr) and isinstance(s.value, ast.Constant)
        for s in f.body
    )


def miscounted(f: ast.FunctionDef, names: list[str], call: ast.Call) -> str | None:
    """What's wrong with the number or the names of a call's arguments. names
    are those that can be given by place."""
    given = [k.arg for k in call.keywords]
    if len(call.args) > len(names) and f.args.vararg is None:
        return f"too many positional arguments: {len(call.args)}, and it takes {len(names)}"
    only = [a.arg for a in f.args.kwonlyargs]
    unknown = [x for x in given if x not in names and x not in only]
    if unknown and f.args.kwarg is None:
        return f"unexpected keyword argument `{unknown[0]}`"
    required = names[: max(0, len(names) - len(f.args.defaults))]
    required += [x for x, d in zip(only, f.args.kw_defaults) if d is None]
    missing = [x for x in required if x not in names[: len(call.args)] and x not in given]
    return f"missing argument `{missing[0]}`" if missing else None


def star(a: ast.arg | None) -> str | None:
    return None if a is None else a.arg


def is_load(n: ast.Attribute) -> bool:
    return isinstance(n.ctx, ast.Load)


def parameters(f: ast.FunctionDef) -> list[ast.arg]:
    a = f.args
    rest = [x for x in (a.vararg, a.kwarg) if x is not None]
    if rest:  # their annotations are of each item
        rest = [ast.arg(x.arg, None) for x in rest]
    return [*a.posonlyargs, *a.args, *a.kwonlyargs, *rest]


def defaults(f: ast.FunctionDef) -> list[tuple[str, ast.expr]]:
    names = [a.arg for a in [*f.args.posonlyargs, *f.args.args]]
    last_ones = names[len(names) - len(f.args.defaults) :]
    only = zip([a.arg for a in f.args.kwonlyargs], f.args.kw_defaults)
    return [*zip(last_ones, f.args.defaults), *((x, d) for x, d in only if d is not None)]


def decorators(f: ast.FunctionDef) -> set[str]:
    return {last(d.func if isinstance(d, ast.Call) else d) or "?" for d in f.decorator_list}


def reraises(h: ast.ExceptHandler) -> bool:
    return isinstance(h.body[-1], ast.Raise)


def caught(h: ast.ExceptHandler) -> set[str]:
    """The names of the exceptions that a handler is for."""
    if h.type is None:
        return {"BaseException"}
    types = h.type.elts if isinstance(h.type, ast.Tuple) else [h.type]
    return {last(t) or "?" for t in types}


def leaves(s: ast.If) -> bool:
    """Whether a function may return in s, so that what follows may not run."""
    return any(isinstance(n, (ast.Return, ast.Raise, ast.Break, ast.Continue)) for n in ast.walk(s))


def stores(t: ast.AST) -> Iterator[str]:
    for n in ast.walk(t):
        if isinstance(n, ast.Name) and not isinstance(n.ctx, ast.Load):
            yield n.id


def bindings(stmts: list[ast.stmt]) -> list[str]:
    """The names that statements bind, each as often as they do, without those
    of the functions and classes in them."""
    out: list[str] = []
    todo: list[ast.AST] = list(stmts)
    while todo:
        n = todo.pop()
        if isinstance(n, (*FUNCTIONS, ast.ClassDef)):
            out.append(n.name)
            continue
        if isinstance(n, ast.Lambda):
            continue
        if isinstance(n, ast.Name) and not isinstance(n.ctx, ast.Load):
            out.append(n.id)
        elif isinstance(n, (ast.Import, ast.ImportFrom)):
            out += [a.asname or a.name.split(".")[0] for a in n.names]
        elif isinstance(n, ast.ExceptHandler) and n.name:
            out.append(n.name)
        elif type(n).__name__ in ("MatchAs", "MatchStar") and n.name:
            out.append(n.name)
        elif isinstance(n, (ast.Global, ast.Nonlocal)):
            out += n.names
        todo += ast.iter_child_nodes(n)
    return out
