"""Translating a Python module into a checker program.

Every top-level function with an annotation is checked, and so is every
annotated method of an nn.Module subclass. A body must be straight-line code:
assignments (plain, annotated, unpacking a tuple, into a slice, or through a
mask), asserts, and a return. The exceptions are `if`s on whether a local is
None or on a flag, decided in each case, loops over an nn.ModuleList, whose
body is checked once, and loops over a range, whose body may also grow a dim
by the same amount each time. `a if n > k else b` may test values only known
at run time.
Calls resolve to user functions (in any order, through their signatures) or
stubs; operators desugar to the stub module `operator` (x @ w is
operator.matmul), methods and properties to the stub classes (x.sum(-1) is
torch.Tensor.sum(x, -1)). Keyword and default arguments are bound in the
frontend, so the checker only sees positional arguments.

An Optional parameter is None or not at each call, and the frontend always
knows which. So a function with Optional parameters is checked once for each
choice of which are None, as separate checker functions (attention and
attention[mask=None]), and `if mask is not None:` is decided statically in
each. A call goes to the one its arguments select.

Modules are lowered away. An instance is known by its instance dims, the int
arguments its __init__ was called with, and a method is a function that takes
them first. In a method of Encoder, `self.w = nn.Linear(d_model, d_ff)` in
__init__ makes `self.w(x)` the call torch.nn.Linear.forward(d_model, d_ff, x),
where d_model is the method's own instance dim. So an attribute's type comes
from the one assignment to it in __init__ (in each case, for one assigned
inside `if`s on flags), unless a class-level annotation declares it. An
nn.ModuleDict attribute is an instance of a class of its entries, with the
same instance dims (see dict_class).

A flag is a bool a module branches on: a bool parameter of __init__, an
attribute __init__ sets to one or to hasattr(...), or nn.Module's training.
Its value isn't known
statically, so a function is checked once for each value of each flag it
tests, as separate checker functions (LayerNorm.forward[bias=False]). Callers
can't pick a case, so the cases share the function's signature, which is
what calls use. A comparison of instance dims that decides what an attribute
is, like `if d_emb != 0:` around a layer, makes cases in the same way, and each
assumes what it says of the dims (see conditions.py).

A config is a @dataclass of settings, like GPTConfig. A parameter annotated
with one is passed as its int and bool fields, as int parameters named by
field, and a module whose __init__ takes one has its int fields as instance
dims: forward(x: "b t n_embd") refers to config.n_embd.
"""

from __future__ import annotations

import ast
import copy
import re
import warnings
from collections import Counter
from collections.abc import Callable, Iterable, Sequence
from dataclasses import dataclass, field, replace
from pathlib import Path
from typing import Union

from . import (
    arguments,
    build,
    calls,
    comprehensions,
    conditions,
    datasets,
    gather,
    hints,
    ir,
    kinds,
    patterns,
    plain,
    toplevel,
    training,
    unrun,
    vision,
)
from .aliases import without_aliases
from .batches import Batches, Data, unpacked
from .configs import OR_STR, Building, PostInit, Unmodeled, dataclass_fields, moved, number_or_str
from .dtypes import BOOLS, INTS, NUMBER, Dtypes, Every, Kind, clash, of_annotation
from .gather import Gathered
from .ir import Json
from .masks import Masks
from .methods import Methods
from .nested import without_nested
from .shapes import Scope, ShapeError
from .signatures import (
    NONE,
    OPAQUE,
    FrontendError,
    Mistake,
    Overload,
    Param,
    attribute_signatures,
    attribute_type,
    build_signature,
    instance_ints,
    ints_in,
    is_none,
    item_names,
    literal_int,
    optional_inner,
    pair_names,
    setting_type,
    typ_of,
)
from .specialise import Generic, Raises, Specialiser
from .tries import without_tries
from .typenames import without_type_names
from .values import Bounds, Values, by_name, finished, items_of

# ---- stubs ----


@dataclass
class Callee:
    name: str  # qualified, e.g. torch.Tensor.sum
    overloads: list[Overload]


@dataclass
class ModuleClass:
    """A class whose instances are modules: a stub class such as
    torch.nn.Linear, or a user's nn.Module subclass. Its instance dims are
    the int parameters of its __init__."""

    name: str  # qualified for stubs, e.g. torch.nn.Linear
    ints: list[str]
    user: bool = False
    # user classes: `self.f = value` at the top level of __init__, Guarded if
    # it's inside `if`s, or None if f is assigned more than once at the top
    # level or elsewhere
    fields: dict[str, ast.expr | Guarded | None] = field(default_factory=dict)
    self_name: str = "self"  # __init__'s name for self
    # attributes declared at class level, e.g. pe: Float[Tensor, "1 max_len d"]:
    # their IR types, over the instance dims
    attrs: dict[str, Json] = field(default_factory=dict)
    attr_dtypes: dict[str, Kind] = field(default_factory=dict)  # see dtypes.py
    # user classes: __init__'s config parameters, and for each instance dim
    # that's a config's field, the parameter and the field
    configs: dict[str, ConfigClass] = field(default_factory=dict)
    sources: dict[str, tuple[str, str]] = field(default_factory=dict)
    # user classes: __init__'s bool parameters, which may be tested as flags
    flags: list[str] = field(default_factory=list)
    # user classes: __init__'s float parameters, which don't affect shapes
    floats: list[str] = field(default_factory=list)
    # user classes: __init__'s Optional[int] and Optional[float] parameters
    # (see setting)
    optionals: set[str] = field(default_factory=set)
    # user classes: the attributes that start as nn.ModuleList(), and are then
    # filled by an append in a loop. their fields are written as if by an
    # nn.ModuleList([... for ...])
    appended: set[str] = field(default_factory=set)
    # attributes with a value in the class body, e.g. expansion: int = 4. The
    # value is a number or a bool, and nothing in the file assigns them again
    constants: dict[str, ast.Constant] = field(default_factory=dict)
    # stub classes: the instance dims that an instance has as int attributes
    # of the same name, e.g. out_channels
    readable: set[str] = field(default_factory=set)
    # user classes: what __init__'s Callable parameters take and return, e.g.
    # downsample's (see contract)
    functions: dict[str, ast.expr] = field(default_factory=dict)
    # an nn.ModuleDict attribute's entries, as a class of their own (see
    # dict_class)
    module_dict: bool = False

    @property
    def init(self) -> str:
        return f"{self.name}.__init__"

    def getter(self, attr: str) -> str:
        """The checker function that reads a declared attribute."""
        return f"{self.name}.{attr}"

    def setter(self, attr: str) -> str:
        """The checker function that assigns a declared attribute."""
        return f"{self.name}.{attr} (assigned)"

    def instances(self) -> list[Json]:
        """For a method's signature: its leading int parameters are an
        instance of this class, so they satisfy __init__'s requires."""
        return [{"init": self.init, "ints": [[n, n] for n in self.ints]}]


@dataclass
class Guarded:
    """An attribute __init__ assigns inside `if`s: each assignment, with the
    tests around it and the value each must have. Which one runs is decided
    in each case (see field_value)."""

    assignments: list[tuple[list[tuple[ast.expr, bool]], ast.expr]]


@dataclass
class Instance:
    """A module value: its class, and a term for each instance dim. own is
    whether it's the self of the method translated, whose flags the case
    gives."""

    cls: ModuleClass
    ints: list[Json]
    own: bool = False
    # an nn.Sequential's modules, in order. None if they aren't known
    parts: list[Part] | None = None

    def mapped(self, f: Callable[[Json], Json]) -> Instance:
        """The instance with f applied to its terms."""
        parts = None
        if self.parts is not None:
            parts = [
                Part(p.inst.mapped(f), p.bounds and (f(p.bounds[0]), f(p.bounds[1])))
                for p in self.parts
            ]
        return Instance(self.cls, [f(t) for t in self.ints], self.own, parts)

    def keeps_layout(self) -> bool:
        """Whether it's sure to give an array laid out in memory as its
        argument is (see Permuted)."""
        if self.parts is not None:
            return all(p.inst.keeps_layout() for p in self.parts)
        return not self.cls.user and self.cls.name.split(".")[-1].lower() in SAME_LAYOUT


@dataclass
class Part:
    """A module of an nn.Sequential, or one for each int in a range: those of
    *[C(...) for _ in range(a, b)], which are all built alike."""

    inst: Instance
    bounds: tuple[Json, Json] | None = None


@dataclass
class ListElement:
    """How __init__ builds each module of an nn.ModuleList."""

    call: ast.Call
    index: str | None  # the variable that numbers them, if the call uses it
    over: ast.Call  # the range it's in


@dataclass
class ModuleItems:
    """The modules of an nn.ModuleList: inst is the one numbered INDEX."""

    inst: Instance
    indexed: bool  # whether inst's terms use INDEX
    bounds: Callable[[], list[Json]]  # the first index, and the one past the last


@dataclass
class Stepped:
    """The ints of range(a, b, step), from which x[i : i + step] are batches."""

    count: Json  # how many there are
    item: Callable[[Json], Json]  # the one with a given index
    rows: Callable[[Json], Json] | None = None  # how many are in the batch from i
    whole: Json | None = None  # and in all batches


@dataclass
class Permuted:
    """An array whose entries aren't in memory in the order of its dims."""

    why: str  # what made it so, e.g. x.transpose(1, 2)
    expanded: bool  # whether several of its entries are the same memory


@dataclass
class State:
    """What's known about a body's locals at some point (see Translator)."""

    locals: dict[str, str]
    module_locals: dict[str, Instance]
    config_locals: dict[str, Config]
    nones: set[str]
    value_locals: dict[str, str]
    dtypes: dict[str, Kind]
    lists: set[str]
    after_loop: set[str]
    one_branch: set[str]
    permuted: dict[str, Permuted]
    drawn: dict[str, tuple[str, str]]
    data: dict[str, Data]
    largest_of: dict[str, Bounds]
    masks: dict[str, tuple[frozenset[str], str]]


# where a statement starts: its index, how much IR comes before it, and the state
Reached = tuple[int, int, State]


@dataclass
class ConfigClass:
    """A @dataclass of settings, e.g. GPTConfig. Its int fields are dims,
    its bool fields are flags, and its float fields don't affect shapes."""

    name: str
    # field -> "int", "bool", "float", "int?" or "float?" for an Optional one,
    # or "other"
    kinds: dict[str, str]
    # what its __post_init__ makes true of every config, over `(config).field`
    facts: list[ast.expr] = field(default_factory=list)
    node: ast.ClassDef | None = None

    @property
    def ints(self) -> list[str]:
        return [n for n, k in self.kinds.items() if k in ("int", "int?")]

    @property
    def passed(self) -> list[str]:
        """The fields a config is passed as, in order: its ints and flags."""
        return [n for n, k in self.kinds.items() if k in ("int", "int?", "bool")]


@dataclass
class Config:
    """A config value: a term for each int, bool and float field. A flag is
    None where it isn't known, in a method (only the ints are instance dims)."""

    cls: ConfigClass
    terms: dict[str, Json | None]
    # whether it's a parameter of the function translated, or of the __init__
    # of its self, so the case gives its settings (see setting)
    own: bool = True
    # whether it's made in the function translated. then it's known which of its
    # settings are None, and the kinds of the others are "int" and "float"
    made: bool = False

    @staticmethod
    def of(cls: ConfigClass, flags: bool) -> Config:
        """A config parameter, whose fields are the parameters named by field."""
        terms: dict[str, Json | None] = {}
        for n, k in cls.kinds.items():
            if k in ("int", "int?") or (k == "bool" and flags):
                terms[n] = ir.Var(n)
            elif k == "bool":
                terms[n] = None
            elif k in ("float", "float?"):
                terms[n] = ir.Scalar()
        return Config(cls, terms)


@dataclass
class Stubs:
    functions: dict[str, Callee] = field(default_factory=dict)
    modules: set[str] = field(default_factory=set)
    methods: dict[str, list[str]] = field(default_factory=dict)
    properties: dict[str, list[str]] = field(default_factory=dict)
    classes: dict[str, ModuleClass] = field(default_factory=dict)
    # kinds of values that aren't shapes, like torch.device, by class name;
    # the constants of each kind (torch.long); and attributes of arrays that
    # are one (x.device)
    kinds: dict[str, str] = field(default_factory=dict)
    values: dict[str, str] = field(default_factory=dict)
    value_attrs: dict[str, str] = field(default_factory=dict)

    def add(self, qualname: str, ov: Overload) -> None:
        self.functions.setdefault(qualname, Callee(qualname, [])).overloads.append(ov)

    def kind(self, ann: ast.expr) -> str | None:
        """The kind of value an annotation names, e.g. device for torch.device."""
        name = last(ann)
        return None if name is None else self.kinds.get(name)


def load_stubs(dirs: Sequence[Path]) -> Stubs:
    """Stubs from .pyi files: stubs/torch/nn/functional.pyi is the module
    torch.nn.functional. Repeated definitions of a name are its overloads."""
    stubs = Stubs(kinds=dict(training.KINDS))
    for d in dirs:
        for path in sorted(Path(d).rglob("*.pyi")):
            parts = list(path.relative_to(d).with_suffix("").parts)
            if parts[-1] == "__init__":
                parts.pop()
            module = ".".join(parts)
            for i in range(1, len(parts) + 1):
                stubs.modules.add(".".join(parts[:i]))
            try:
                load_stub_module(stubs, module, ast.parse(path.read_text(), str(path)))
            except FrontendError as e:
                raise FrontendError(f"{path}:{e.line}: {e.message}") from None
    for callee in stubs.functions.values():
        takes = [p for ov in callee.overloads for p in ov.params if p.items is not None]
        for p in takes:
            p.fixed = {q.items for q in takes if q.name == p.name} == {p.items}
    return stubs


def stub_overload(node: ast.FunctionDef, stubs: Stubs, **kwargs) -> Overload:
    """A stub's signature, and one for each choice of which of its Optional
    parameters are None."""
    kwargs["value_kind"] = stubs.kind
    ov = build_signature(node, stub=True, **kwargs)[0]
    optional = [p.name for p in ov.params if p.optional]
    if len(optional) > MAX_OPTIONAL:
        raise FrontendError(f"at most {MAX_OPTIONAL} parameters can be Optional", node)
    for k in range(1, 2 ** len(optional)):
        nones = frozenset(n for i, n in enumerate(optional) if k >> i & 1)
        ov.variants[nones] = build_signature(node, stub=True, nones=nones, **kwargs)[0].sig
    return ov


def load_stub_module(stubs: Stubs, module: str, tree: ast.Module) -> None:
    # a class with nothing in it is a kind of value that isn't a shape, like
    # torch.device. they come first, since annotations may name them
    for node in tree.body:
        if isinstance(node, ast.ClassDef) and is_value_class(node):
            stubs.kinds[node.name] = f"{module}.{node.name}"
    for node in tree.body:
        if isinstance(node, ast.FunctionDef):
            stubs.add(f"{module}.{node.name}", stub_overload(node, stubs))
        elif isinstance(node, ast.AnnAssign) and isinstance(node.target, ast.Name):
            # a constant of a kind, e.g. long: dtype
            kind = stubs.kind(node.annotation)
            if kind is None or node.value is not None:
                raise FrontendError(
                    "a stub's module-level annotation declares a constant of a kind of value, "
                    "like `long: dtype`",
                    node,
                )
            stubs.values[f"{module}.{node.target.id}"] = kind
        elif isinstance(node, ast.ClassDef) and any(last(b) == "Module" for b in node.bases):
            load_module_class(stubs, f"{module}.{node.name}", node)
        elif isinstance(node, ast.ClassDef) and not is_value_class(node):
            for m in node.body:
                if isinstance(m, ast.AnnAssign) and isinstance(m.target, ast.Name):
                    # an attribute that's a value of a kind, e.g. device: device
                    kind = stubs.kind(m.annotation)
                    if kind is None:
                        raise FrontendError(
                            "a stub class's annotation declares an attribute of a kind of "
                            "value, like `device: device`",
                            m,
                        )
                    stubs.value_attrs[m.target.id] = kind
                if not isinstance(m, ast.FunctionDef):
                    continue
                qualname = f"{module}.{node.name}.{m.name}"
                is_property = any(last(d) == "property" for d in m.decorator_list)
                table = stubs.properties if is_property else stubs.methods
                names = table.setdefault(m.name, [])
                if qualname not in names:
                    names.append(qualname)
                stubs.add(qualname, stub_overload(m, stubs))


def is_value_class(node: ast.ClassDef) -> bool:
    """A stub class with nothing in it, like `class device: ...`."""
    return not node.bases and all(
        isinstance(s, ast.Pass) or (isinstance(s, ast.Expr) and isinstance(s.value, ast.Constant))
        for s in node.body
    )


def load_module_class(stubs: Stubs, qualname: str, node: ast.ClassDef) -> None:
    """A stub module class. Its methods aren't in the method tables: they're
    only called on its instances."""
    methods = [m for m in node.body if isinstance(m, ast.FunctionDef)]
    inits = [m for m in methods if m.name == "__init__"]
    if len(inits) > 1:
        raise FrontendError("a module class's __init__ can't be overloaded", inits[1])
    cls = ModuleClass(qualname, instance_ints(inits[0] if inits else None))
    cls.readable = {
        s.target.id
        for s in node.body
        if isinstance(s, ast.AnnAssign) and last(s.annotation) == "int"
    }
    if not cls.readable <= set(cls.ints):
        raise FrontendError("an int attribute must be an int parameter of `__init__`", node)
    cls.attrs = declared_attributes(node, cls.ints, stub=True, skip=cls.readable)
    stubs.classes[qualname] = cls
    for m in methods:
        if m.name == "__init__":
            ov = stub_overload(m, stubs, init=True)
        else:
            ov = stub_overload(m, stubs, instance=cls.ints)
            if cls.ints:
                for sig in [ov.sig, *ov.variants.values()]:
                    sig["instances"] = cls.instances()
        stubs.add(f"{qualname}.{m.name}", ov)


def declared_attributes(
    node: ast.ClassDef,
    ints: list[str],
    stub: bool,
    errors: list[FrontendError] | None = None,
    skip: Iterable[str] = (),
) -> dict[str, Json]:
    """The attributes a class body declares, e.g. pe: Float[Tensor, "1 max_len
    d"], with their types. A declaration with errors raises, or with errors
    given is left out and its error appended."""
    attrs = {}
    for s in node.body:
        if not (isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name)):
            continue
        if s.target.id in skip:
            continue
        try:
            if s.value is not None:
                raise FrontendError(
                    "a class attribute's value must be a number or a bool, and nothing may "
                    f"assign it again; assign `{s.target.id}` in `__init__` instead",
                    s,
                )
            what = f"`{node.name}.{s.target.id}`"
            attrs[s.target.id] = attribute_type(s.annotation, ints, stub, what)
        except FrontendError as e:
            if errors is None:
                raise
            e.line = e.line or s.lineno
            errors.append(e)
    return attrs


def class_constants(node: ast.ClassDef, assigned: set[str]) -> dict[str, ast.Constant]:
    """The class attributes with a number or a bool as value, like expansion:
    int = 4, other than those in assigned: the names of the attributes that
    the file assigns."""
    out: dict[str, ast.Constant] = {}
    seen: set[str] = set()
    for s in node.body:
        for n in assigned_names([s]):
            if n in seen:
                out.pop(n, None)  # assigned twice
                assigned = assigned | {n}
            seen.add(n)
        if isinstance(s, ast.Assign) and len(s.targets) == 1:
            target, value = s.targets[0], s.value
        elif isinstance(s, ast.AnnAssign) and s.value is not None:
            target, value = s.target, s.value
        else:
            continue
        if (
            isinstance(target, ast.Name)
            and target.id not in assigned
            and isinstance(value, ast.Constant)
            and isinstance(value.value, (int, float))
        ):
            out[target.id] = value
    return out


@dataclass
class Binding:
    """A statement in a module's or a class's body that gives a name a value.
    maybe is whether it's in another statement, like an `if`, or a function
    that declares the name global, so it may not run."""

    name: str
    node: ast.AST
    maybe: bool


def bindings(body: list[ast.stmt]) -> list[Binding]:
    """What the names of a body are bound to, in order."""
    out: list[Binding] = []

    def visit(n: ast.AST, maybe: bool) -> None:
        if isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
            out.append(Binding(n.name, n, maybe))
            if isinstance(n, ast.ClassDef):
                return
            shared = {x for g in ast.walk(n) if isinstance(g, ast.Global) for x in g.names}
            for x in ast.walk(n):
                if isinstance(x, ast.Name) and not isinstance(x.ctx, ast.Load) and x.id in shared:
                    out.append(Binding(x.id, x, True))
            return
        if isinstance(n, (ast.Import, ast.ImportFrom)):
            for a in n.names:
                out.append(Binding(a.asname or a.name.split(".")[0], n, maybe))
        elif isinstance(n, ast.Name) and not isinstance(n.ctx, ast.Load):
            out.append(Binding(n.id, n, maybe))
        elif isinstance(n, ast.ExceptHandler) and n.name:
            out.append(Binding(n.name, n, True))
        elif isinstance(n, ast.Lambda):
            return
        for child in ast.iter_child_nodes(n):
            # a comprehension's variables are its own
            if not isinstance(child, ast.comprehension):
                visit(child, maybe or isinstance(child, ast.stmt))

    for s in body:
        visit(s, False)
    return out


def last(node: ast.expr | None) -> str | None:
    if isinstance(node, ast.Name):
        return node.id
    if isinstance(node, ast.Attribute):
        return node.attr
    return None


# ---- programs ----

OPERATORS = {
    ast.Add: "add", ast.Sub: "sub", ast.Mult: "mul", ast.Div: "truediv",
    ast.FloorDiv: "floordiv", ast.Mod: "mod", ast.MatMult: "matmul", ast.Pow: "pow",
    ast.BitAnd: "and_", ast.BitOr: "or_", ast.BitXor: "xor",
}  # fmt: skip
OP_TEXT = {
    ast.Add: "+", ast.Sub: "-", ast.Mult: "*", ast.Div: "/", ast.FloorDiv: "//", ast.Mod: "%",
    ast.MatMult: "@", ast.Pow: "**", ast.Mod: "%", ast.BitAnd: "&", ast.BitOr: "|",
    ast.BitXor: "^",
}  # fmt: skip
COMPARISONS = {
    ast.Lt: "lt", ast.LtE: "le", ast.Gt: "gt", ast.GtE: "ge", ast.Eq: "eq",
    ast.NotEq: "ne",
}  # fmt: skip
SYMBOLS = {
    "add": "+", "sub": "-", "mul": "*", "truediv": "/", "floordiv": "//",
    "matmul": "@", "pow": "**", "neg": "unary -", "lt": "<", "le": "<=",
    "gt": ">", "ge": ">=", "eq": "==", "ne": "!=", "and_": "&", "or_": "|",
    "xor": "^", "invert": "~",
}  # fmt: skip


# each Optional parameter doubles the checks, so there's a limit
MAX_OPTIONAL = 4
# and so does each flag
MAX_FLAGS = 4

# nn.Module's training, a flag of every module
TRAINING = "self.training"

# functions from nested lists of numbers to an array
FROM_DATA = {"torch.tensor", "torch.as_tensor"}

# torch's functions also take numpy's names for these, except for those written
# in Python
NUMPY_NAMES = {"axis": "dim", "keepdims": "keepdim"}
PYTHON_FUNCTIONS = {"torch.Tensor.split", "torch.Tensor.flatten", "torch.flatten", "torch.unique"}

# functions of a list of arrays, by the stub for one that a local holds
LIST_FUNCTIONS = {
    "torch.stack": "builtins.list_stack",
    "torch.cat": "builtins.list_cat",
    "torch.concat": "builtins.list_cat",
}

CATS = {"torch.cat", "torch.concat"}

# functions that take a dim, or a tuple of them to do the same for each
OVER_DIMS = {"mean", "sum", "amax", "amin", "std", "var", "logsumexp", "flip", "norm"}

# what torch.finfo(dtype) has
LIMITS_OF = {"min", "max", "eps", "tiny", "smallest_normal", "resolution"}

# functions from a number to an int, like int itself (see to_int)
TO_INT = {"math.floor": "floor", "math.ceil": "ceil"}

# a config, in its class's facts
CONFIG = "(config)"

# a flag that's whether a setting is None, e.g. n_kv_heads=None
IS_NONE = "=None"

# run-time `if`s that may double the code after them, one inside another
MAX_SPLITS = 4

# IR calls that a dim expression can state
ENTRY_OPS = {
    "operator.add": "Add", "operator.sub": "Sub", "operator.mul": "Mul",
    "operator.floordiv": "Div", "builtins.min": "Min", "builtins.max": "Max",
}  # fmt: skip

# arithmetic that an assert can state, and the entries of a shape that are one dim
ARITH = {ast.Add: "Add", ast.Sub: "Sub", ast.Mult: "Mul", ast.FloorDiv: "Div"}
SINGLE = {"Id", "Int", "BroadcastDim", "Prod", "Rank", *ARITH.values(), "Min", "Max"}

MODULE_LIST = "torch.nn.ModuleList"
MODULE_LIST_FORM = (
    "`nn.ModuleList([Module(...) for _ in range(n)])`, or as `nn.ModuleList()` and then "
    "one `append` in a `for` over a range"
)
# the IR name of the index of an nn.ModuleList's module, in its instance's terms
INDEX = "(index)"
SEQUENTIAL = "torch.nn.Sequential"
SEQUENTIAL_FORM = (
    "an nn.Sequential must be built as `nn.Sequential(Module(...), ...)`, where an argument "
    "may be `*[Module(...) for _ in range(n)]`"
)
MODULE_DICT = "torch.nn.ModuleDict"
MODULE_DICT_FORM = "`nn.ModuleDict(dict(name=Module(...), ...))`"
# a module dict's name for self, which no Python name can be: its entries are
# evaluated without one
DICT_SELF = "(dict)"
DATACLASS = "dataclasses.dataclass"
# decorators that don't change what a function returns
CONTEXTS = {
    "torch.set_grad_enabled", "torch.autocast", "torch.amp.autocast", "torch.cuda.amp.autocast",
}  # fmt: skip
DECORATORS = {
    "torch.no_grad", "torch.enable_grad", "torch.inference_mode", "jaxtyping.jaxtyped",
}  # fmt: skip

# what gives an array with its dims in another order than in memory
PERMUTES = {"transpose", "permute", "T", "mT", "expand", "movedim", "diagonal"}

# what gives an array that shares x's memory, or, for the second, a new one
# laid out as x is: x.transpose(1, 2).relu() can't be viewed either. others, like
# softmax or a matmul, give an array that can. each was run in torch
# methods of a module that return it, and that change no shape
SAME_MODULE = {"eval", "train", "to", "cuda", "cpu", "requires_grad_", "float"}
SAME_MEMORY = {"detach", "unsqueeze", "split", "chunk", "to", "type_as", "narrow", "unflatten"}
SAME_MEMORY |= {"as_tensor", "requires_grad_"}
SAME_LAYOUT = {
    "relu", "gelu", "silu", "softplus", "sigmoid", "tanh", "abs", "exp", "log", "sqrt", "rsqrt",
    "square", "sin", "cos", "pow", "clone", "float", "half", "bool", "long", "int", "cpu", "cuda",
    "add", "sub", "mul", "div", "clamp", "dropout", "sort", "argsort", "where", "zeros_like",
    "ones_like", "randn_like", "maximum", "minimum", "identity",
    "asin", "acos", "atan", "sinh", "cosh", "asinh", "acosh", "atanh", "erf", "erfc", "erfinv",
    "sgn", "sign", "exp2", "log1p", "expm1", "log2", "log10", "floor", "ceil", "round", "trunc",
    "frac", "neg", "reciprocal", "nan_to_num", "isnan", "isfinite", "isinf", "logical_not",
    "rand_like", "diff", "flip", "fmod", "remainder", "atan2", "hypot", "logaddexp", "lerp",
    "addcmul", "addcdiv", "index_fill", "eq", "ne", "lt", "le", "gt", "ge", "relu6", "selu", "celu",
    "elu", "leaky_relu", "hardswish", "hardsigmoid", "hardtanh", "mish", "softsign",
}  # fmt: skip

# methods that change what calling a module, or reading an attribute, does
HOOKS = {"__call__", "__getattr__", "__getattribute__", "__setattr__", "__new__"}


@dataclass
class Case:
    """A variant where each flag its body tests has a value, e.g.
    LayerNorm.forward[bias=False]: a checker function of its own."""

    flags: dict[str, bool]
    name: str
    sig: Json
    body: list[Json] | None = None  # None if its body has errors
    # __init__: what it asserts about the instance dims in this case, and not
    # in every case, where it's in the signature's ensures
    facts: list[Json] = field(default_factory=list)


@dataclass
class Variant:
    """A function where some of its Optional parameters are None: a checker
    function of its own, named like attention[mask=None]. It's checked once
    for each case of the flags its body tests, and the cases share its
    signature, which is what callers see."""

    nones: frozenset[str]
    name: str
    overload: Overload
    scope: Scope
    labels: list[str]  # e.g. ["mask=None"]
    cases: list[Case] = field(default_factory=list)

    @property
    def flagged(self) -> bool:
        return any(c.flags for c in self.cases)


@dataclass
class Function:
    """A top-level function or a method to check."""

    node: ast.FunctionDef
    cls: ModuleClass | None = None  # a method's class
    # the variant where nothing is None, whose params bind calls. None if its
    # signature has errors
    overload: Overload | None = None
    variants: list[Variant] = field(default_factory=list)
    makes: ModuleClass | None = None  # the class of the module it returns

    def variant(self, nones: frozenset[str]) -> Variant | None:
        """None if f always raises for it (see refused)."""
        return next((v for v in self.variants if v.nones == nones), None)


@dataclass
class Error:
    line: int
    function: str | None
    message: str


def refused(fn: ast.FunctionDef, nones: frozenset[str]) -> tuple[str, int] | None:
    """The first parameter in nones that fn asserts isn't None, before it does
    anything but make other assertions or assign other names, and the line."""
    nones = set(nones)
    for s in fn.body:
        if isinstance(s, ast.Assert):
            tests = [s.test]
        elif isinstance(s, ast.If) and not s.orelse and isinstance(s.body[0], ast.Raise):
            tests = [negated(s.test)]
        elif isinstance(s, (ast.Assign, ast.AnnAssign, ast.Expr, ast.Pass)):
            nones -= assigned_names([s])
            continue
        else:
            return None
        while tests:
            test = tests.pop()
            if isinstance(test, ast.BoolOp) and isinstance(test.op, ast.And):
                tests += test.values
            elif isinstance(test, ast.Compare) and isinstance(test.ops[0], ast.IsNot):
                x = test.left
                if is_none(test.comparators[0]) and isinstance(x, ast.Name) and x.id in nones:
                    return x.id, s.lineno
    return None


class BindError(Exception):
    pass


class CycleError(FrontendError):
    pass


class Lost(FrontendError):
    """A local that a loop changes isn't known after its body."""

    def __init__(self, name: str, node: ast.AST):
        super().__init__(f"`{name}` must keep its shape in the loop", node)
        self.name = name


class Replaced(Lost):
    """A number that a loop replaces with an array, like the loss in
    `loss = 0` before one: it's known if the loop runs."""


@dataclass
class Looped:
    """A loop's IR. If last is given, that's without the last iteration: setup
    comes before it, and last() gives what binds that one's variables."""

    node: Json
    bounds: Sequence[Json] | None = None
    setup: list[Json] = field(default_factory=list)
    last: Callable[[], list[Json]] | None = None


MAX_COPIED = 200  # statements that without_jumps may copy

# what bind says if a call can't work, for a function in the file
MISTAKEN = re.compile("too many|unexpected keyword|is given twice|missing argument|can't be None")


def not_bound(what: str, err: BindError, e: ast.AST) -> FrontendError:
    kind = Mistake if MISTAKEN.search(str(err)) else FrontendError
    return kind(f"`{what}` doesn't take these arguments: {err}", e)


class Unstated(Exception):
    """Part of an assert the checker can't state, so it's dropped."""


class NotStatic(FrontendError):
    """A test whose value isn't known in each variant and case."""


class NeedFlag(Exception):
    """A flag the case being translated has no value for: the body is
    translated again for each value."""

    def __init__(self, key: str):
        super().__init__(key)
        self.key = key


# an argument: an expression, or a term already translated (a receiver)
Arg = Union[ast.expr, tuple[str, Json]]


class Translator(Dtypes, Batches, Values, Masks, Methods):
    def __init__(self, stubs: Stubs, source: str):
        self.stubs = stubs
        self.source = source
        self.aliases: dict[str, str] = {}  # local name -> qualified name
        self.functions: dict[str, Function] = {}
        self.unannotated: set[str] = set()
        self.start_methods()
        self.hinted: set[str] = set()  # the classes whose constructor's hints are inferred
        self.env: dict[str, list[Json]] = {}  # the stub callees used
        self.errors: list[Error] = []
        self.shapeless = False  # whether the file says no shapes: see plain.py
        # functions that make a module wrongly, which is said, and what follows from it isn't
        self.broken: set[str] = set()
        self.notes: list[Error] = []
        self.terms: dict[int, Json] = {}
        self.classes: dict[str, ModuleClass] = {}  # user classes
        self.locals: dict[str, str] = {}  # Python name -> IR name
        self.module_locals: dict[str, Instance] = {}  # module parameters
        self.config_locals: dict[str, Config] = {}  # config parameters
        self.reserved: set[str] = set()  # IR names locals can't take
        self.taken: set[str] = set()  # the names of the ints of modules made here
        # the configs made here, with the statement and the call that make each
        # which parts of what each case returns may be None (see narrow), and the
        # locals that a function that may return None gave
        self.returned_none: dict[str, set[int | None]] = {}
        self.optional_locals: set[str] = set()
        self.configs_made: list[tuple[list[Json], ast.Call, Config]] = []
        self.config_fields: set[tuple[str, str]] = set()  # attributes config_value is in
        self.setting_fields: set[tuple[str, str]] = set()  # attributes setting is in
        self.configs: dict[str, ConfigClass] = {}  # user config classes
        self.nones: set[str] = set()  # locals that are None here
        self.value_locals: dict[str, str] = {}  # locals that aren't shapes, e.g. a torch.device
        self.dtypes: dict[str, Kind] = {}  # what the values in locals are, if it's known
        self.field_dtypes: dict[tuple[str, str, bool], Kind] = {}  # and in attributes
        self.permuted: dict[str, Permuted] = {}  # locals that may not be contiguous
        self.lists: set[str] = set()  # locals that are lists of arrays, which can grow
        self.growing: set[str] = set()  # the names that the body appends to
        # locals from torch.randint, with the names of its low and high
        self.drawn: dict[str, tuple[str, str]] = {}
        # the largest value in locals that are arrays of ints (see values.py), and the
        # names of arrays that something writes into
        self.largest_of: dict[str, Bounds] = {}
        self.masks: dict[str, tuple[frozenset[str], str]] = {}  # see masks.py
        self.writers: set[str] | None = None
        self.statement: tuple[ast.stmt, list[Json]] | None = None
        self.written: set[str] = set()
        self.gathered: dict[str, Gathered] = {}  # lists of what's made of batches
        self.gathered_lines: set[int] = set()  # where something's appended to one
        self.empty: set[str] = set()  # the lists that nothing's added to
        self.in_lists: dict[str, Bounds] = {}  # and the largest in the arrays of lists
        self.filled_once: set[str] = set()
        # the locals that are datasets and loaders (see batches.py)
        self.data: dict[str, Data] = {}
        # at the top level of a file: the statements that were skipped, by line, with
        # why, and the lines of those that make a name unknown
        # the statements after the one translated, in its block and those around it
        self.following: list[list[ast.stmt]] = []
        self.skipped: dict[tuple[int, int], tuple[ast.stmt, str]] | None = None
        self.misuses: dict[int, kinds.Misuse] = {}  # by line (see kinds.py)
        self.probabilities: set[tuple[int, int]] = set()  # cross_entropy's calls with them
        self.unknown: dict[str, int] = {}
        self.without: dict[int, str | None] = {}  # see translate
        self.top_level = False  # whether any of it is checked
        self.not_none: set[str] = set()  # None before a loop that assigns them
        self.after_loop: set[str] = set()  # names bound only inside a loop's body
        # the breaks and continues of the innermost loop: the names to fill in,
        # and what's known there
        self.jumps: list[tuple[ast.stmt, list[str], State]] = []
        self.one_branch: set[str] = set()  # names that only one branch of an `if` binds
        self.branches = 0  # the run-time `if`s around the statement translated
        # statements to run before the one translated, or None where a term
        # may not be evaluated, as in one branch of `a if c else b`
        self.before: list[Json] | None = None
        self.splits = 0  # those whose branches each go on to the end (see branch)
        self.owners: dict[str, str] = {}  # a checker function's Python function
        self.cls: ModuleClass | None = None  # the class of the method translated
        self.self_name: str | None = None  # its name for self
        self.in_init = False
        self.in_instance = False  # translating a field's value (see as_instance)
        self.own = True  # whether that field is of the method's own self
        self.case: dict[str, bool] = {}  # the flags' values in the case translated
        self.flag_fields: set[tuple[str, str]] = set()  # flag attributes being evaluated
        self.flag_checks: set[tuple[str, str]] = set()  # attributes is_flag_expression is in
        self.none_fields: set[tuple[str, str]] = set()  # attributes static_none is in
        self.test_fields: set[tuple[str, str]] = set()  # attributes test_field is in
        # the conditions on instance dims that cases are for, by key
        self.conditions: dict[str, Json] = {}
        # whether the test translated must be decided in the case, since what
        # an attribute is depends on it
        self.deciding = False
        self.sizes: dict[str, int | None] = {}  # the parameters that are tuples of ints
        self.returns_none = False
        self.making: ModuleClass | None = None  # what the function translated makes
        # the calls of the networks that functions make -> the function
        self.made_by: dict[str, str] = {}
        # a field's value, as terms over its class's instance dims, in the
        # case translated. None while being computed, to catch attributes
        # defined by each other
        self.field_terms: dict[tuple[str, str, bool], list[Json] | None] = {}
        self.dict_classes: dict[int, ModuleClass] = {}  # by the nn.ModuleDict(...) call
        # a call to a function that makes a module, and the constructor call it
        # comes to (see made). the first keeps the node, and so its id
        self.made_calls: dict[int, tuple[ast.Call, ast.Call]] = {}
        # each class or method of the source, and what it's checked as: itself,
        # or its specialisations (see specialise.py)
        self.origins: dict[str, list[str]] = {}
        self.specialised: dict[str, str] = {}  # a specialisation's class
        self.tries: unrun.Tries | None = None  # if this is for networks that nothing runs
        self.ran: set[str] = set()  # the networks whose forward is followed
        self.unused: set[str] = set()  # specialisations that no call here makes
        self.given: dict[str, dict[str, bool]] = {}  # the conditions it was chosen for
        self.functions_of: dict[str, dict[str, ast.expr]] = {}
        # the attributes that the file assigns, of any object
        self.assigned_attributes: set[str] = set()
        self.unroll_errors: list[tuple[str, FrontendError]] = []  # by method
        self.datasets: dict[str, datasets.Dataset] = {}  # the file's classes of them
        self.followed = calls.Followed()
        self.own_names: set[str] = set()  # those that the function translated assigns
        self.defined: set[str] | None = None  # the names that anything in the file defines

    def translate(self, tree: ast.Module) -> Json:
        # imports and configs first: a module's instance dims may come from a
        # config class defined after it
        for node in tree.body:
            if isinstance(node, ast.Import):
                for a in node.names:
                    if a.asname:
                        self.aliases[a.asname] = a.name
                    else:
                        root = a.name.split(".")[0]
                        self.aliases[root] = root
            elif isinstance(node, ast.ImportFrom) and node.module and not node.level:
                for a in node.names:
                    self.aliases[a.asname or a.name] = f"{node.module}.{a.name}"
        self.assigned_attributes = {
            n.attr
            for n in ast.walk(tree)
            if isinstance(n, ast.Attribute) and isinstance(n.ctx, (ast.Store, ast.Del))
        }
        self.defined = toplevel.everything(tree)
        self.rebound(tree)
        for node in tree.body:
            if isinstance(node, ast.ClassDef) and self.is_dataclass(node):
                self.config_def(node)
        self.made_too_early(tree)
        counts = Counter(b.name for b in bindings(tree.body))
        constants = toplevel.constants(tree, counts)
        visible = toplevel.visible(tree)
        tree, local = arguments.main_inlined(toplevel.inlined(tree, constants))
        undefined = {(n.lineno, n.id): toplevel.NAME for n in toplevel.undefined(tree)}
        tree, self.followed = calls.followed(tree, self.is_transparent, local, visible, counts)
        self.errors += [Error(*x) for x in self.followed.mistakes]
        if self.followed.functions:
            # a function may read a name that the file only defines after the call
            for n in toplevel.undefined(tree):
                undefined.setdefault((n.lineno, calls.unmarked(n.id)), toplevel.NAME)
        for (line, name), where in undefined.items():
            message = f"`{name}` isn't defined before this"
            if not any(e.line == line and message in e.message for e in self.errors):
                self.errors.append(Error(line, where, message))
        for name, line in self.followed.unread():
            self.notes.append(
                Error(
                    line,
                    None,
                    f"`{name}` isn't checked: its annotations don't give shapes, and "
                    + self.followed.refused.get(name, "the top level doesn't call it"),
                )
            )
        tree, line, missing = arguments.resolved(tree, self.qualname, constants, local)
        for n in missing:
            self.errors.append(Error(n.lineno, toplevel.NAME, n.missing))
        if line is not None:
            self.notes.append(Error(line, None, "checked with the default of each argument"))
        tree, self.datasets = datasets.program(tree, self.qualname)
        if self.shapeless and self.aliases.setdefault("torch", "torch") == "torch":
            tree = self.built_networks(tree)
        script = toplevel.function(tree)
        if script is not None:
            tree = copy.copy(tree)
            tree.body = [*tree.body, script]
        tree = self.hoisted(self.branched(tree))
        for node in self.specialise(tree):
            if isinstance(node, ast.FunctionDef):
                unknown = [d for d in node.decorator_list if not self.is_transparent(d)]
                if annotated(node) and unknown:
                    self.unsupported_decorator(node, node.name, unknown[0])
                elif annotated(node):
                    self.functions[node.name] = Function(node)
                    self.unannotated.discard(node.name)
                else:
                    self.functions.pop(node.name, None)
                    self.unannotated.add(node.name)
                    self.open_methods[node.name] = node
            elif isinstance(node, ast.ClassDef) and node.name not in self.configs:
                self.class_def(node)
            elif isinstance(node, ast.AsyncFunctionDef):
                self.notes.append(
                    Error(
                        node.lineno, None, f"skipped `{node.name}`: async functions aren't checked"
                    )
                )

        for f in self.functions.values():
            if f.cls is None and f.node.returns is not None:
                f.makes = self.module_class(f.node.returns)
        for name, f in self.functions.items():
            try:
                f.variants = self.variants(name, f)
                f.overload = f.variants[0].overload
            except FrontendError as e:
                if name in self.broken or any(
                    x.function == name and "makes isn't known" in x.message for x in self.errors
                ):
                    continue  # it returns a module that isn't known, which is said already
                self.problem(f, name, e)
            for v in f.variants:
                self.owners[v.name] = name
        # constructors first: a method may assume what they assert
        inits = [f for f in self.functions.items() if f[1].node.name == "__init__"]
        rest = [f for f in self.functions.items() if f[1].node.name != "__init__"]
        for name, f in inits + rest:
            if name in self.broken:
                continue
            reported: set[tuple[int, str]] = set()
            for v in f.variants:
                v.cases = self.cases(f, v, reported)
                for c in v.cases:
                    self.owners[c.name] = name

        for f in self.functions.values():
            for v in f.variants:
                self.narrow(v)
        functions = []
        for name, f in self.functions.items():
            for v in f.variants:
                if name in self.broken:  # callers can still rely on its signature
                    functions.append({"name": v.name, "sig": v.overload.sig, "body": None})
                    continue
                if not v.flagged:
                    (c,) = v.cases
                    functions.append({"name": v.name, "sig": c.sig, "body": c.body})
                    continue
                # callers see one signature, which each case checks against
                head = copy.deepcopy(v.overload.sig)
                head["ensures"] = [
                    x for x in v.cases[0].sig["ensures"] if x not in v.cases[0].facts
                ]
                functions.append({"name": v.name, "sig": head, "body": None})
                functions += [
                    {"name": c.name, "sig": c.sig, "body": c.body, "group": v.name} for c in v.cases
                ]
        for name, f in self.functions.items():
            if name not in self.broken:
                functions += self.networks(name, f)
        finished(functions)
        return {
            "env": [{"name": k, "overloads": v} for k, v in self.env.items()],
            "functions": functions,
        }

    def built_networks(self, tree: ast.Module) -> ast.Module:
        """The program with each network that it makes as a class of its own (see build.py)."""
        if self.tries is not None:
            tree = copy.copy(tree)
            made = [*unrun.made_by_default(tree), *unrun.made_with_arguments(tree)]
            tree.body = [*tree.body, *made]
        tree, builder = build.networks(tree, self.qualname, self.stubs)
        if self.tries is not None:
            tree = unrun.program(tree, builder, self.qualname, self.tries)
        for label, wrong in builder.mistakes.values():
            self.errors.append(Error(wrong.node.lineno, f"{label}.__init__", wrong.why))
        self.specialised.update(builder.origin)
        for new, name in builder.origin.items():
            self.origins.setdefault(f"{name}.__init__", []).append(f"{new}.__init__")
        self.hinted -= set(builder.origin.values()) - {
            s.name for s in tree.body if isinstance(s, ast.ClassDef)
        }
        return tree

    def narrow(self, v: Variant) -> None:
        """Say in v's signature what it never returns None for: the loss that
        forward gives if it's given the targets. Its body is checked for that."""
        if not v.cases or any(c.body is None for c in v.cases):
            return
        maybe = {i for c in v.cases for i in self.returned_none.get(c.name, ())}
        for sig in [v.overload.sig, *(c.sig for c in v.cases)]:
            ret = sig["ret"]
            if ret[0] == "Optional" and None not in maybe:
                sig["ret"] = ret[1]
            elif ret[0] == "Tuple" and None not in maybe:
                items = [
                    x[1] if x[0] == "Optional" and i not in maybe else x
                    for i, x in enumerate(ret[1])
                ]
                sig["ret"] = ["Tuple", items]

    def gives(self, t: Json) -> Json:
        """return t, noting which parts of t may be None: their indices, or None
        for all of it."""
        ret = self.sig["ret"]
        noted = self.returned_none.setdefault(self.case_name, set())
        if ret[0] == "Tuple" and t[0] == "Tuple" and len(t[1]) == len(ret[1]):
            noted |= {i for i, x in enumerate(t[1]) if self.may_be_none(x)}
        elif self.may_be_none(t):
            noted.add(None)
        return ir.Return(t)

    def may_be_none(self, t: Json) -> bool:
        if t[0] == "If":
            return self.may_be_none(t[2]) or self.may_be_none(t[3])
        if t[0] == "Var":
            return t[1] in self.optional_locals
        return t == ir.Tuple([]) or self.gives_optional(t)

    def gives_optional(self, t: Json) -> bool:
        """Whether t calls one of the file's functions that may return None."""
        if t[0] != "Call" or t[1] not in self.owners:
            return False
        f = self.functions[self.owners[t[1]]]
        return any("Optional" in repr(v.overload.sig["ret"]) for v in f.variants)

    def networks(self, name: str, f: Function) -> list[Json]:
        """For a function that makes one of the file's modules, a call of its
        forward: `def small() -> Net: return Net(64, 7)` may make a network that
        can't run, where forward on its own only fails for some settings."""
        body = f.variants[0].cases[0].body if f.makes and len(f.variants) == 1 else None
        if not body or f.variants[0].flagged:
            return []
        *asserts, last_one = body
        if last_one[0] != "At" or any(
            s[0] != "At" or s[3][0] not in ("Assume", "Assert") for s in asserts
        ):
            return []
        _, line, text, returned = last_one
        if returned[0] != "Return" or returned[1][0] != "Call":
            return []
        cls, _, method = returned[1][1].rpartition(".")
        forward = self.functions.get(f"{cls}.forward")
        if method != "__init__" or forward is None or forward.cls is None:
            return []
        if forward.cls.init in self.broken or f"{cls}.forward" in self.broken:
            return []
        init = self.functions[f"{cls}.__init__"].variants[0]
        given = dict(zip((p for p, _ in init.overload.sig["params"]), returned[1][2]))
        ints = forward.cls.ints
        own = f.variants[0].overload.sig["params"]
        try:
            entries = {n: self.entry(given[n], f.node) for n in ints}
        except (FrontendError, KeyError):
            return []  # what one of its ints is can't be said
        out = []
        asserts = [with_primes(s, {x for x, _ in own}) for s in asserts]
        for v in forward.variants:
            sig = v.overload.sig
            # its own names, in case the two have one in common
            params = [[f"{n}'", ty] for n, ty in own]
            values = {n: with_primes(e, {x for x, _ in own}) for n, e in entries.items()}
            args = [with_primes(given[n], {x for x, _ in own}) for n in ints]
            for n, ty in sig["params"][len(ints) :]:
                params.append([n, substituted(ty, values)])
                args.append(ir.Var(n))
            made = f"{name}().forward" + (f"[{','.join(v.labels)}]" if v.labels else "")
            self.made_by[made] = name
            call = ir.At(line, text, ir.Return(ir.Call(v.name, args)))
            out.append(
                {
                    "name": made,
                    "sig": {
                        "params": params,
                        "ret": substituted(sig["ret"], values),
                        "requires": substituted(sig["requires"], values),
                        "exists": [],
                        "ensures": [],
                    },
                    "body": [*asserts, call],
                }
            )
        return out

    def made_too_early(self, tree: ast.Module) -> None:
        """An error for each __init__ that assigns a module and never runs
        nn.Module's own __init__, as torch raises one."""
        made = {n.name for n in tree.body if isinstance(n, ast.ClassDef) and self.is_module_def(n)}
        for node in tree.body:
            if not isinstance(node, ast.ClassDef) or node.name not in made:
                continue
            for m in node.body:
                if not isinstance(m, ast.FunctionDef) or m.name != "__init__":
                    continue
                if any(isinstance(n, ast.Attribute) and n.attr == "__init__" for n in ast.walk(m)):
                    continue
                for s in ast.walk(m):
                    if not (isinstance(s, ast.Assign) and isinstance(s.value, ast.Call)):
                        continue
                    f, x = s.value.func, s.targets[0]
                    if isinstance(x, ast.Attribute) and (
                        (isinstance(f, ast.Name) and f.id in made)
                        or self.qualname(f) in {*self.stubs.classes, MODULE_LIST, SEQUENTIAL}
                    ):
                        message = (
                            f"`{ast.unparse(x)}` is a module, which can only be assigned after "
                            "`super().__init__()`"
                        )
                        self.errors.append(Error(s.lineno, f"{node.name}.__init__", message))
                        break

    def branched(self, tree: ast.Module) -> ast.Module:
        """The program, where a layer that __init__ may make, as in self.up =
        nn.Linear(a, b) if a else None, is assigned in an `if`."""
        modules = {
            n.name for n in tree.body if isinstance(n, ast.ClassDef) and self.is_module_def(n)
        }
        makers = {
            n.name
            for n in tree.body
            if isinstance(n, ast.FunctionDef)
            and n.returns is not None
            and (last(n.returns) in modules or self.qualname(n.returns) in self.stubs.classes)
        }

        def makes(f: ast.expr) -> bool:
            if isinstance(f, ast.Name) and f.id in modules | makers:
                return True
            q = self.qualname(f)
            return q in self.stubs.classes or q in (MODULE_LIST, MODULE_DICT, SEQUENTIAL)

        new = copy.copy(tree)
        new.body = []
        for node in tree.body:
            if isinstance(node, ast.ClassDef) and node.name in modules:
                node = copy.copy(node)
                node.body = [
                    conditions.branched(m, makes)
                    if isinstance(m, ast.FunctionDef) and m.name == "__init__"
                    else m
                    for m in node.body
                ]
            elif isinstance(node, ast.FunctionDef) and node.name in makers:
                node = returning_call(node)
            new.body.append(node)
        return new

    def hoisted(self, tree: ast.Module) -> ast.Module:
        """The program, where [f(x) for f in self.heads] is a loop."""

        def joins(f: ast.expr) -> bool:
            return self.qualname(f) in LIST_FUNCTIONS

        def rewritten(node: ast.stmt) -> ast.stmt:
            if isinstance(node, ast.FunctionDef) and node.name != "__init__":
                node = comprehensions.hoisted(node, joins)
                gather.mark(node, lambda f: self.qualname(f) in CATS)
                return node
            if isinstance(node, ast.ClassDef):
                node = copy.copy(node)
                node.body = [rewritten(m) for m in node.body]
            return node

        new = copy.copy(tree)
        new.body = [rewritten(node) for node in tree.body]
        return new

    def note_once(self, line: int, message: str) -> None:
        if not any((n.line, n.message) == (line, message) for n in self.notes):
            self.notes.append(Error(line, None, message))

    def specialise(self, tree: ast.Module) -> list[ast.stmt]:
        """The program, where each class whose constructor takes more than
        numbers is replaced by its specialisations."""
        sp = Specialiser(self, tree)
        out: list[ast.stmt | Generic] = []

        def rewritten(fn: ast.FunctionDef, name: str) -> ast.FunctionDef:
            if fn.name == toplevel.NAME:
                return top(fn)
            try:
                return sp.rewrite(fn)
            except Raises as r:
                message = f"this always raises {r.what} (on line {r.stmt.lineno})"
                self.errors.append(Error(fn.lineno, name, message))
            except FrontendError as err:
                self.limit(err.line or fn.lineno, name, err)
            self.broken.add(name)
            return fn

        def top(fn: ast.FunctionDef) -> ast.FunctionDef:
            """The top level, without the statements that can't be rewritten."""
            fn = copy.copy(fn)
            fn.body = list(fn.body)
            for i, s in enumerate(fn.body):
                one = copy.copy(fn)
                one.body = [s]
                try:
                    fn.body[i] = sp.rewrite(one, fn).body[0]
                except Raises as r:
                    message = f"this always raises {r.what} (on line {r.stmt.lineno})"
                    self.errors.append(Error(s.lineno, toplevel.NAME, message))
                    fn.body[i] = toplevel.skipped(s, message)
                except FrontendError as err:
                    fn.body[i] = toplevel.skipped(s, err.message)
            return fn

        for node in tree.body:
            if isinstance(node, ast.FunctionDef) and sp.generics:
                node = rewritten(node, node.name)
            elif isinstance(node, ast.ClassDef) and node.name in sp.generics:
                out.append(sp.generics[node.name])
                self.run_generic(sp, sp.generics[node.name])
                continue
            elif isinstance(node, ast.ClassDef) and node.name in sp.classes and sp.generics:
                node = copy.copy(node)
                node.body = [
                    rewritten(m, f"{node.name}.{m.name}") if isinstance(m, ast.FunctionDef) else m
                    for m in node.body
                ]
            out.append(node)
        # a class whose structure its callers decide is known once they're all run
        return [
            s for x in out for s in (self.specialisations(sp, x) if isinstance(x, Generic) else [x])
        ]

    def run_generic(self, sp: Specialiser, g: Generic) -> None:
        try:
            sp.run(g, g.node)
        except FrontendError as err:
            name = f"{g.node.name}.__init__"
            self.limit(err.line or g.init.lineno, name, err)

    def specialisations(self, sp: Specialiser, g: Generic) -> list[ast.stmt]:
        name = g.node.name
        methods = [m for m in g.methods.values() if annotated(m) or m is g.init]
        for m in methods:
            self.origins[f"{name}.{m.name}"] = []
        if g.error is not None:
            self.report_unrolled(g)
            return []
        if not g.leaves and g.tree is None:
            names = ", ".join(f"`{n}`" for n in (g.fixed[()].names if () in g.fixed else []))
            message = (
                f"what this makes depends on {names}, so it's checked for the values that "
                f"`{name}(...)` is given in this file, and there are none"
            )
            self.limit(g.init.lineno, f"{name}.__init__", FrontendError(message))
            return []
        if not g.leaves:
            message = "this always raises an exception"
            self.errors.append(Error(g.init.lineno, f"{name}.__init__", message))
        for r in g.raising():
            self.note_once(
                r.raises.stmt.lineno,
                f"{r.name}.__init__ always raises {r.raises.what} here, so there's nothing to "
                "check",
            )
        if g.used:
            self.unused |= {x.name for x in g.leaves if x.name not in g.used}
        for leaf in g.leaves:
            self.specialised[leaf.name] = name
            self.given[leaf.name] = leaf.conditions
            for m in methods:
                # a method that __init__ calls is checked as a part of it
                part = "__init__" if m.name in g.inlined else m.name
                self.origins[f"{name}.{m.name}"].append(f"{leaf.name}.{part}")
        self.functions_of = {**self.functions_of, **{x.name: x.functions for x in g.leaves}}
        defs = list(sp.class_defs(g))
        self.report_unrolled(g)
        return defs

    def report_unrolled(self, g: Generic) -> None:
        for name, err in self.unroll_errors:
            self.limit(err.line or g.init.lineno, name, err)
        self.unroll_errors = []

    def cases(self, f: Function, v: Variant, reported: set[tuple[int, str]]) -> list[Case]:
        """v's body for each case of the flags it tests. A flag is found when
        the body tests it, and the body is then translated for each value, so
        a flag tested only when another has some value only splits that case.
        An error is reported once for all of f's cases."""
        todo: list[dict[str, bool]] = [{}]
        out = []
        while todo:
            flags = todo.pop(0)
            labels = v.labels + [flag_label(k, b) for k, b in flags.items()]
            base = self.owners[v.name]
            name = f"{base}[{','.join(labels)}]" if labels else base
            case = Case(flags, name, copy.deepcopy(v.overload.sig))
            try:
                case.body = self.body(f, v, case)
            except NeedFlag as need:
                if len(flags) < MAX_FLAGS:
                    both = [{**flags, need.key: True}, {**flags, need.key: False}]
                    todo[:0] = [x for x in both if conditions.possible(x)]
                    continue
                e = FrontendError(
                    f"at most {MAX_FLAGS} flags can be tested: each one doubles the cases "
                    f"checked, and `{need.key}` is one more",
                    f.node,
                )
                self.report(f, case.name, e, reported)
            except FrontendError as e:
                self.report(f, case.name, e, reported)
            out.append(case)
        if any(c.flags for c in out):
            # an assert in __init__ that only some cases reach isn't a fact
            common = [x for x in out[0].sig["ensures"] if all(x in c.sig["ensures"] for c in out)]
            # about every instance. the case itself keeps it, so it's proved
            for c in out:
                c.facts = [x for x in c.sig["ensures"] if x not in common]
        return out

    def report(
        self, f: Function, name: str, e: FrontendError, reported: set[tuple[int, str]]
    ) -> None:
        line = e.line or f.node.lineno
        # the same error in each variant and case is reported once
        if (line, e.message) not in reported:
            reported.add((line, e.message))
            self.problem(f, name, e)

    def problem(self, f: Function, name: str, e: FrontendError) -> None:
        """An error in f, or if it's a dataset's method and what's wrong is only
        that something isn't supported, a note: most read files."""
        dataset = f.cls is not None and f.cls.name in self.datasets
        self.limit(e.line or f.node.lineno, name, e, noted=dataset)

    def limit(self, line: int, name: str, e: FrontendError, noted: bool = False) -> None:
        """An error in a function that's to be checked, or a note if what's wrong is
        only that something isn't supported, and the file says no shapes."""
        if (noted or self.shapeless) and not isinstance(e, Mistake):
            self.notes.append(Error(line, None, f"`{name}` isn't checked: {e.message}"))
        else:
            self.errors.append(Error(line, name, e.message))

    def variants(self, name: str, f: Function) -> list[Variant]:
        """f's signature for each choice of which Optional parameters are
        None, starting with none of them."""

        def build(nones: frozenset[str]) -> tuple[Overload, Scope]:
            if f.cls is not None and f.node.name == "__init__":
                return build_signature(
                    f.node,
                    stub=False,
                    init=True,
                    config_class=self.config_class,
                    resolve=lambda e: self.dim_value(f, e),
                )
            instance = None if f.cls is None else f.cls.ints
            ov, scope = build_signature(
                f.node,
                stub=False,
                instance=instance,
                module_class=self.module_class,
                config_class=self.config_class,
                nones=nones,
                value_kind=self.stubs.kind,
                resolve=lambda e: self.dim_value(f, e),
            )
            if f.cls is not None and f.cls.ints:
                ov.sig["instances"] = f.cls.instances() + ov.sig.get("instances", [])
            return ov, scope

        full = build(frozenset())
        for p in full[0].params:
            if p.module is not None:
                self.use_init(p.module)
        optional = [p.name for p in full[0].params if p.optional]
        if len(optional) > MAX_OPTIONAL:
            raise FrontendError(
                f"at most {MAX_OPTIONAL} parameters can be Optional: each one doubles "
                "the cases checked",
                f.node,
            )
        out = []
        for k in range(2 ** len(optional)):
            nones = frozenset(n for i, n in enumerate(optional) if k >> i & 1)
            if refused(f.node, nones) is not None:
                continue  # calls that give None are errors, so there's nothing to check
            ov, scope = full if not nones else build(nones)
            labels = [f"{n}=None" for n in optional if n in nones]
            out.append(
                Variant(nones, f"{name}[{','.join(labels)}]" if nones else name, ov, scope, labels)
            )
        return out

    def dim_value(self, f: Function, e: ast.expr) -> Json:
        """The value of {e} in one of f's shapes, as a dim entry: an int
        expression over f's parameters and self."""

        def value() -> Json:
            self.cls, self.in_instance = f.cls, False
            self.self_name = f.node.args.args[0].arg if f.cls is not None else None
            self.case = {}
            args = all_args(f.node)
            self.locals = {a.arg: a.arg for a in args if last(a.annotation) in ("int", "bool")}
            sizes = {a.arg: size_of(a.annotation) for a in args}
            for name, n in sizes.items():
                self.locals.update((x, x) for x in item_names(name, n or 0))
            configs = {a.arg: self.config_class(a.annotation) for a in args if a.annotation}
            self.config_locals = {n: Config.of(c, flags=True) for n, c in configs.items() if c}
            # a module is passed as its dims: {model.config.dim} is model.dim
            modules = {a.arg: self.module_class(a.annotation) for a in args if a.annotation}
            self.module_locals = {
                n: Instance(c, [ir.Var(f"{n}.{x}") for x in c.ints], own=False)
                for n, c in modules.items()
                if c
            }
            return self.entry(self.term(named_items(e, f.cls, sizes)), e)

        try:
            return self.as_instance(f.cls or ModuleClass("", []), value, own=True)
        except NeedFlag as need:
            raise ShapeError(
                f"`{{{ast.unparse(e)}}}` depends on the flag `{need.key}`, and a signature can't"
            ) from None
        except FrontendError as err:
            raise ShapeError(f"in `{{{ast.unparse(e)}}}`: {err.message}") from None

    def entry(self, t: Json, e: ast.expr) -> Json:
        """An int term as a dim entry."""
        if t[0] == "Var":
            return ir.Id(t[1])
        if t[0] == "Lit":
            return ir.Int(t[1])
        if t[0] == "Call":
            op = ENTRY_OPS.get(t[1].split(" ")[0])
            if op is not None:
                return ir.binop(op, *(self.entry(a, e) for a in t[2]))
            if t[1].split(" ")[0] == "operator.neg":
                return ir.binop("Sub", ir.Int(0), self.entry(t[2][0], e))
        if t[0] == "If" and t[1][0] in ("Lt", "Eq", "Not"):
            holds, a, b = self.indicator(t[1], e), self.entry(t[2], e), self.entry(t[3], e)
            other = ir.binop("Sub", ir.Int(1), holds)
            return ir.binop("Add", ir.binop("Mul", holds, a), ir.binop("Mul", other, b))
        raise FrontendError(f"`{ast.unparse(e)}` isn't an int expression a dim can state", e)

    def indicator(self, c: Json, e: ast.expr) -> Json:
        """1 if a comparison of ints holds, and 0 if not, as a dim entry."""
        if c[0] == "Not":
            return ir.binop("Sub", ir.Int(1), self.indicator(c[1], e))
        if c[0] not in ("Lt", "Eq"):
            raise FrontendError(f"`{ast.unparse(e)}` isn't an int expression a dim can state", e)
        a, b = self.entry(c[1], e), self.entry(c[2], e)
        more = ir.binop("Sub", b, a)
        if c[0] == "Lt":
            return ir.binop("Min", ir.binop("Max", more, ir.Int(0)), ir.Int(1))
        apart = ir.binop("Max", more, ir.binop("Sub", a, b))
        return ir.binop("Sub", ir.Int(1), ir.binop("Min", apart, ir.Int(1)))

    def module_class(self, ann: ast.expr) -> ModuleClass | None:
        """The module class an annotation names, e.g. nn.Dropout."""
        return self.class_named(ann)

    def config_class(self, ann: ast.expr) -> ConfigClass | None:
        """The config class an annotation names, e.g. GPTConfig or the
        forward reference "GPTConfig"."""
        if isinstance(ann, ast.Constant) and isinstance(ann.value, str):
            try:
                ann = ast.parse(ann.value, mode="eval").body
            except SyntaxError:
                return None
        if isinstance(ann, ast.Name) and not self.is_local(ann.id):
            return self.configs.get(ann.id)
        return None

    # ---- configs ----

    def is_dataclass(self, node: ast.ClassDef) -> bool:
        return any(
            self.qualname(d.func if isinstance(d, ast.Call) else d) == DATACLASS
            for d in node.decorator_list
        )

    def config_def(self, node: ast.ClassDef) -> None:
        """A @dataclass: a config class, known by its annotated fields."""
        kinds: dict[str, str] = {}
        methods = {s.name: s for s in node.body if isinstance(s, ast.FunctionDef)}
        for s in node.body:
            if isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name):
                kinds[s.target.id] = (
                    setting_type(s.annotation) or number_or_str(s.annotation) or "other"
                )
            elif isinstance(s, ast.FunctionDef) and annotated(s) and s.name != "__post_init__":
                self.notes.append(
                    Error(
                        s.lineno,
                        None,
                        f"skipped `{node.name}.{s.name}`: methods of dataclasses aren't checked",
                    )
                )
        facts: list[ast.expr] = []
        init = methods.get("__post_init__")
        if init is not None and init.args.args:
            after = PostInit(init, kinds, methods)
            kinds = after.kinds
            me = {after.self_name: ast.Name(CONFIG, ast.Load())}
            facts = [inlined(e, me) for e, _ in after.facts]
        # a string that __post_init__ doesn't replace may be left
        kinds = {n: "other" if k.endswith(OR_STR) else k for n, k in kinds.items()}
        self.configs[node.name] = ConfigClass(node.name, kinds, facts, node)

    def config_value(self, e: ast.expr) -> Config | None:
        """The config e is, if it's a config parameter, or an attribute that
        __init__ assigns one, like self.config."""
        if isinstance(e, ast.Name):
            return self.config_locals.get(e.id)
        if self.is_new_config(e) and not self.in_init:
            return self.config_made(e, e.func.id)
        if not isinstance(e, ast.Attribute):
            return None
        base = self.instance(e.value)
        if base is None or not base.cls.user:
            return None
        key = (base.cls.name, e.attr)
        if key in self.config_fields:
            return None  # an attribute defined in terms of itself is reported elsewhere
        value = self.field_value(base, e.attr, e)
        if value is None:
            return None  # an attribute defined in terms of itself is reported elsewhere
        self.config_fields.add(key)
        try:
            cfg = self.as_instance(base.cls, lambda: self.config_value(value), base.own)
        finally:
            self.config_fields.discard(key)
        if cfg is None:
            return None
        terms = {n: None if t is None else substitute(t, base) for n, t in cfg.terms.items()}
        return Config(cfg.cls, terms, cfg.own and base.own)

    def is_new_config(self, e: ast.expr) -> bool:
        return (
            isinstance(e, ast.Call)
            and isinstance(e.func, ast.Name)
            and not self.is_local(e.func.id)
            and e.func.id in self.configs
        )

    def config_made(self, e: ast.Call, label: str) -> Config:
        """The config that e makes in a function: its fields get variables of
        their own, and then __post_init__ runs."""
        text = f"`{ast.unparse(e)}`"
        if self.before is None:
            raise FrontendError(
                f"a config can't be made in a part of an expression that may not run: {text}", e
            )
        for before, node, made in self.configs_made:
            if before is self.before and node is e:
                return made  # an argument that's looked at again
        cls = self.configs[e.func.id]
        params, problem = dataclass_fields(cls.node)
        if problem:
            raise FrontendError(f"making a `{cls.name}` isn't supported: {problem}", e)
        while any(n.startswith(f"({label}).") for n in self.taken):
            label += "'"
        fields = {n for n, _, _ in params} | cls.kinds.keys()
        building = Building(f"({label})", {n for n in fields if cls.kinds.get(n) == "other"})
        stmts: list[ast.stmt] = []
        plain = {
            s.target.id
            for s in cls.node.body
            if isinstance(s, ast.AnnAssign)
            and isinstance(s.target, ast.Name)
            and ast.unparse(s.annotation) in ("int", "bool", "float")
        }
        for name, value in self.config_arguments(cls, params, e).items():
            if name in plain and self.static_none(value):
                raise FrontendError(f"`{name}` of `{cls.name}` can't be None: {text}", e)
            stmts += building.set(name, value)
        init = next(
            (
                s
                for s in cls.node.body
                if isinstance(s, ast.FunctionDef) and s.name == "__post_init__" and s.args.args
            ),
            None,
        )
        if init is not None:
            # a name in it is one of the file's, and not a local here
            own = {n.id for n in ast.walk(init) if isinstance(n, ast.Name)}
            self.not_shadowed(own - {init.args.args[0].arg}, cls, e)
            try:
                stmts += building.run(moved(init, e))
            except Unmodeled as err:
                raise FrontendError(
                    f"making a `{cls.name}` isn't supported, because of its `__post_init__`: {err}",
                    e,
                ) from None
        outer = self.before
        out: list[Json] = []
        try:
            ends = self.statements(stmts, out)
        finally:
            self.before = outer
        outer += out
        if ends:
            what = next((s for s in reversed(stmts) if isinstance(s, ast.Raise)), e)
            raise FrontendError(f"`{self.text(what)}`: this always raises an error", e)
        kinds, terms = dict(cls.kinds), {}
        for n, k in cls.kinds.items():
            if k == "other":
                continue
            v = building.value(n)
            if v is None:
                raise FrontendError(f"what `{cls.name}.{n}` is isn't known: {text}", e)
            if self.static_none(v):
                if not k.endswith("?"):
                    raise FrontendError(f"`{n}` of `{cls.name}` can't be None: {text}", e)
                kinds[n], terms[n] = "None", ir.Lit(1)
                continue
            kinds[n] = k.removesuffix("?")
            terms[n] = ir.Scalar() if kinds[n] == "float" else self.term(v)
        self.taken |= {n for n in self.locals if n.startswith(f"({label})")} | {f"({label})."}
        made = Config(replace(cls, kinds=kinds), terms, own=False, made=True)
        self.configs_made.append((outer, e, made))
        return made

    def not_shadowed(self, names: set[str], cls: ConfigClass, e: ast.AST) -> None:
        for n in sorted(names):
            if self.is_local(n):
                raise FrontendError(
                    f"making a `{cls.name}` here isn't supported: the class uses `{n}`, which is "
                    "a local variable here",
                    e,
                )

    def config_arguments(
        self, cls: ConfigClass, params: list[tuple[str, ast.expr | None, bool]], e: ast.Call
    ) -> dict[str, ast.expr]:
        """The value of each field, in the order that they're evaluated."""
        if any(isinstance(a, ast.Starred) for a in e.args) or any(
            k.arg is None for k in e.keywords
        ):
            raise FrontendError(f"`*` and `**` aren't supported in `{ast.unparse(e)}`", e)
        positional = [n for n, _, only in params if not only]
        if len(e.args) > len(positional):
            raise FrontendError(f"`{cls.name}` takes at most {len(positional)} arguments", e)
        out = dict(zip(positional, e.args))
        for k in e.keywords:
            if k.arg not in {n for n, _, _ in params}:
                raise FrontendError(f"`{cls.name}` has no field `{k.arg}`", e)
            if k.arg in out:
                raise FrontendError(f"`{k.arg}` is given twice: `{ast.unparse(e)}`", e)
            out[k.arg] = k.value
        for n, default, _ in params:
            if n in out:
                continue
            if default is None:
                raise FrontendError(f"`{ast.unparse(e)}` must be given `{n}`", e)
            used = {x.id for x in ast.walk(default) if isinstance(x, ast.Name)}
            if cls.kinds.get(n) != "other":
                self.not_shadowed(used, cls, e)
            out[n] = moved(default, e)
        return out

    def config_field(self, cfg: Config, name: str, e: ast.AST) -> Json:
        """The term for a config's field, e.g. config.n_embd."""
        kind = cfg.cls.kinds.get(name)
        if kind is None:
            raise FrontendError(f"`{cfg.cls.name}` has no field `{name}`", e)
        if kind == "other":
            raise FrontendError(
                f"only the int, bool and float fields of a config can be used, and "
                f"`{cfg.cls.name}.{name}` isn't one",
                e,
            )
        t = cfg.terms[name]
        if isinstance(e, ast.Attribute) and (kind == "None" or self.is_none_setting(e)):
            raise FrontendError(f"`{ast.unparse(e)}` is None here", e)
        if t is None:
            raise FrontendError(
                f"`{cfg.cls.name}.{name}` is a flag, not an instance dim, so it's only known "
                "in `__init__`",
                e,
            )
        return t

    # ---- settings: Optional[int] and Optional[float], in a config or on a
    # constructor. Whether one is None is a flag, so a body that tests it is
    # checked for each case. An int is an instance dim, which has some value
    # in the case where it's None too, that nothing uses

    def setting(self, e: ast.expr) -> tuple[str, Json] | None:
        """The setting that e is, as its name and its value: a parameter of
        __init__, a config's field, or an attribute __init__ sets to one."""
        cls = self.cls
        if isinstance(e, ast.Name):
            if cls is None or e.id not in cls.optionals:
                return None
            if not self.in_instance and not (self.in_init and self.locals.get(e.id) == e.id):
                return None  # not a parameter of __init__, or reassigned
            if not self.own:
                raise FrontendError(f"`{e.id}` is a setting of another module, which may be None")
            return e.id, ir.Scalar() if e.id in cls.floats else ir.Var(e.id)
        if not isinstance(e, ast.Attribute):
            return None
        cfg = self.config_value(e.value)
        if cfg is not None:
            if not cfg.cls.kinds.get(e.attr, "").endswith("?"):
                return None
            if not cfg.own:
                raise FrontendError(
                    f"`{ast.unparse(e)}` is a setting of another module, which may be None", e
                )
            return e.attr, cfg.terms[e.attr]
        base = self.field_of(e)
        if base is None:
            return None
        value = base.cls.fields[e.attr]
        if not isinstance(value, (ast.Name, ast.Attribute)):
            return None
        key = (base.cls.name, e.attr)
        if key in self.setting_fields:
            return None  # an attribute defined in terms of itself is reported elsewhere
        self.setting_fields.add(key)
        try:
            return self.as_instance(base.cls, lambda: self.setting(value), base.own)
        finally:
            self.setting_fields.discard(key)

    def is_none_setting(self, e: ast.expr) -> bool:
        """Whether e is a setting that's None in the case translated."""
        s = self.setting(e)
        return s is not None and self.flag(f"{s[0]}{IS_NONE}")

    def flatten(self, params: list[Param], terms: list[Json], e: ast.AST) -> list[Json]:
        """The IR arguments for bound terms: a module is passed as its
        instance dims, a config as its ints and flags, and None not at all."""
        out: list[Json] = []
        for p, t in zip(params, terms):
            if t is NONE or t is OPAQUE:
                continue
            if p.module is not None:
                out += t
            elif p.size is not None:
                out += t
            elif p.config is not None:
                out += [self.config_field(t, n, e) for n in p.config.passed]
            else:
                out.append(t)
        return out

    # ---- classes ----

    def rebound(self, tree: ast.Module) -> None:
        """Check that what a name was read as is what it is when it's used: a
        function or a class that something else replaces later is an error,
        and an import that's replaced isn't used."""
        bound: dict[str, list[Binding]] = {}
        for b in bindings(tree.body):
            bound.setdefault(b.name, []).append(b)
        for name, bs in bound.items():
            if all(isinstance(b.node, (ast.Import, ast.ImportFrom)) for b in bs):
                # the last one that must run is the alias, unless one may follow
                if len(bs) > 1 and any(b.maybe for b in bs) and name in self.aliases:
                    self.aliases_only(name, bs)
                continue
            self.aliases.pop(name, None)
            self.check_last(name, bs, name)
        for node in tree.body:
            if isinstance(node, ast.ClassDef) and self.is_module_def(node):
                self.replaced_methods(node, tree)
        for b in bindings(tree.body):
            if b.maybe and (
                (isinstance(b.node, ast.FunctionDef) and annotated(b.node))
                or (isinstance(b.node, ast.ClassDef) and self.is_module_def(b.node))
            ):
                self.notes.append(
                    Error(
                        b.node.lineno,
                        None,
                        f"skipped `{b.name}`: only definitions at the top level are checked",
                    )
                )

    def aliases_only(self, name: str, bs: list[Binding]) -> None:
        """An import that's only sometimes replaced by another names what both
        do, or nothing."""

        def target(n: ast.AST) -> str | None:
            if isinstance(n, ast.Import):
                return next(
                    (
                        a.name if a.asname else name
                        for a in n.names
                        if (a.asname or a.name.split(".")[0]) == name
                    ),
                    None,
                )
            assert isinstance(n, ast.ImportFrom)
            return next(
                (f"{n.module}.{a.name}" for a in n.names if (a.asname or a.name) == name), None
            )

        if len({target(b.node) for b in bs}) > 1:
            del self.aliases[name]

    def check_last(self, name: str, bs: list[Binding], key: str) -> None:
        """An error if a def or a class isn't the last to bind its name."""
        defs = [
            b for b in bs if isinstance(b.node, (ast.FunctionDef, ast.ClassDef)) and not b.maybe
        ]
        if not defs or bs[-1] is defs[-1]:
            return
        kind = "class" if isinstance(defs[-1].node, ast.ClassDef) else "def"
        line = getattr(bs[-1].node, "lineno", 0)
        message = (
            f"`{name}` is bound again here, so it may not be the `{kind}` on line "
            f"{defs[-1].node.lineno}, which is what the checker reads it as"
        )
        self.limit(line, key, FrontendError(message))

    def replaced_methods(self, node: ast.ClassDef, tree: ast.Module) -> None:
        """An error for each method of a module class that isn't what a call
        to it runs."""
        bound: dict[str, list[Binding]] = {}
        for b in bindings(node.body):
            bound.setdefault(b.name, []).append(b)
        for name, bs in bound.items():
            self.check_last(name, bs, f"{node.name}.{name}")
        methods = {n for n, bs in bound.items() if isinstance(bs[-1].node, ast.FunctionDef)}
        for name in sorted(methods & HOOKS):
            message = f"a module that defines `{name}` isn't supported"
            self.limit(bound[name][-1].node.lineno, f"{node.name}.{name}", FrontendError(message))
        for n in ast.walk(tree):
            if (
                isinstance(n, ast.Attribute)
                and not isinstance(n.ctx, ast.Load)
                and n.attr in methods
            ):
                message = (
                    f"`{ast.unparse(n)}` is assigned here, so a call to the method "
                    f"`{n.attr}` may not run its `def`"
                )
                self.limit(n.lineno, f"{node.name}.{n.attr}", FrontendError(message))

    def is_module_def(self, node: ast.ClassDef) -> bool:
        """Whether a class's instances are modules, or datasets, which are
        checked in the same way."""
        if node.name in self.datasets:
            return True
        return [self.qualname(b) for b in node.bases] == ["torch.nn.Module"] and not node.keywords

    def unsupported_decorator(self, fn: ast.FunctionDef, name: str, d: ast.expr) -> None:
        message = f"the decorator `@{ast.unparse(d)}` isn't supported yet"
        self.limit(fn.lineno, name, FrontendError(message))

    def class_def(self, node: ast.ClassDef) -> None:
        """An nn.Module subclass: its annotated methods are checked, and its
        __init__ gives its instance dims and its attributes."""
        if not self.is_module_def(node):
            self.notes.append(
                Error(
                    node.lineno,
                    None,
                    f"skipped `{node.name}`: only classes that subclass nn.Module are checked",
                )
            )
            return
        methods = [m for m in node.body if isinstance(m, ast.FunctionDef)]
        init = next((m for m in reversed(methods) if m.name == "__init__"), None)
        cls = ModuleClass(node.name, [], user=True, functions=self.functions_of.get(node.name, {}))
        self.instance_dims(cls, init)
        if init is not None:
            cls.self_name = init.args.args[0].arg if init.args.args else "self"
            cls.fields, cls.appended = fields_of(init, cls.self_name)
        errors: list[FrontendError] = []
        cls.constants = class_constants(node, self.assigned_attributes)
        cls.attrs = declared_attributes(
            node, cls.ints, stub=False, errors=errors, skip=cls.constants
        )
        cls.attr_dtypes = {
            s.target.id: of_annotation(s.annotation)
            for s in node.body
            if isinstance(s, ast.AnnAssign) and isinstance(s.target, ast.Name)
        }
        for e in errors:
            self.limit(e.line or node.lineno, node.name, e)
        self.classes[node.name] = cls
        for m in methods:
            key = f"{node.name}.{m.name}"
            unknown = [d for d in m.decorator_list if not self.is_transparent(d)]
            if unknown:
                if annotated(m):
                    self.unsupported_decorator(m, key, unknown[0])
                continue
            # an __init__ with nothing to annotate is checked too
            nothing = (
                m.name == "__init__"
                and len(m.args.args) == 1
                and not (m.args.posonlyargs or m.args.kwonlyargs or m.args.vararg or m.args.kwarg)
            )
            if annotated(m) or nothing:
                self.functions[key] = Function(m, cls)
                self.unannotated.discard(key)
            else:
                self.functions.pop(key, None)
                self.unannotated.add(key)
                self.open_methods[key] = m
                self.unchecked_writes(m, cls, key)

    def unchecked_writes(self, m: ast.FunctionDef, cls: ModuleClass, key: str) -> None:
        """A note for the attributes of self that a method which isn't checked
        assigns, since the other methods rely on what __init__ made them."""
        if m.name == "__init__" or not m.args.args:
            return
        me = m.args.args[0].arg
        names = {
            n.attr: n.lineno
            for n in ast.walk(m)
            if isinstance(n, ast.Attribute)
            and not isinstance(n.ctx, ast.Load)
            and isinstance(n.value, ast.Name)
            and n.value.id == me
            and n.attr in cls.fields
        }
        for name, line in names.items():
            self.notes.append(
                Error(
                    line,
                    None,
                    f"`{key}` has no annotations, so it isn't checked: the other methods "
                    f"assume that it keeps the value or shape of `{name}`",
                )
            )

    def is_transparent(self, d: ast.expr) -> bool:
        """Whether a decorator is one that doesn't change what a function
        returns, like @torch.no_grad()."""
        return self.qualname(d.func if isinstance(d, ast.Call) else d) in DECORATORS

    def instance_dims(self, cls: ModuleClass, init: ast.FunctionDef | None) -> None:
        """cls's instance dims: the int parameters of __init__, and the int
        fields of its config parameters, named by field. Also its flags, the
        bool parameters."""
        if init is None:
            return
        ints = instance_ints(init)
        a = init.args
        for arg in (a.posonlyargs + a.args)[1:] + a.kwonlyargs:
            kind = setting_type(arg.annotation)
            if kind == "bool":
                cls.flags.append(arg.arg)
            if kind in ("float", "float?"):
                cls.floats.append(arg.arg)
            if kind in ("int?", "float?"):
                cls.optionals.add(arg.arg)
            if arg.arg in ints:
                cls.ints.append(arg.arg)
                continue
            cfg = None if arg.annotation is None else self.config_class(arg.annotation)
            if cfg is None:
                continue
            cls.configs[arg.arg] = cfg
            for n in cfg.ints:
                if n not in cls.ints:  # a clash is an error in __init__'s signature
                    cls.ints.append(n)
                    cls.sources[n] = (arg.arg, n)

    def is_local(self, name: str) -> bool:
        """A local variable of the body translated: a value, a module or config
        parameter, None, or a value that isn't a shape."""
        return (
            name in self.locals
            or name in self.module_locals
            or name in self.config_locals
            or name in self.nones
            or name in self.value_locals
        )

    def class_named(self, e: ast.expr) -> ModuleClass | None:
        """The module class an expression like nn.Linear or Encoder names."""
        if isinstance(e, ast.Name) and not self.is_local(e.id) and e.id in self.classes:
            return self.classes[e.id]
        q = self.qualname(e)
        return None if q is None else self.stubs.classes.get(q)

    def instance(self, e: ast.expr) -> Instance | None:
        """The module e is, if it's self, a module parameter, or a module
        attribute of one of those."""
        if isinstance(e, ast.Name):
            if e.id in self.module_locals:
                return self.module_locals[e.id]
            if self.cls is None or e.id != self.self_name or self.is_local(e.id):
                return None
            return Instance(self.cls, [ir.Var(n) for n in self.cls.ints], self.own)
        if isinstance(e, ast.Attribute):
            base = self.instance(e.value)
            if base is None or not base.cls.user:
                return None
            value = self.in_made(base.cls, self.field_value(base, e.attr, e))
            cls = self.dict_class(base.cls, e.attr, value)
            if cls is not None:
                return Instance(cls, base.ints, base.own)
            if not (isinstance(value, ast.Call) and self.in_class(base.cls, value.func)):
                return None
            return self.field_instance(base, e.attr, e)
        return None

    def dict_class(self, cls: ModuleClass, name: str, value: ast.expr | None) -> ModuleClass | None:
        """For an attribute that __init__ sets to an nn.ModuleDict, like
        self.transformer: its entries, as the fields of a class of their own.
        It has cls's instance dims and configs, which the entries' arguments
        are over, so self.transformer.wte is built like an attribute of cls."""
        if not isinstance(value, ast.Call):
            return None
        if id(value) in self.dict_classes:
            return self.dict_classes[id(value)]
        entries = self.as_instance(cls, lambda: self.dict_entries(value))
        if entries is None:
            return None
        d = ModuleClass(
            f"{cls.name}.{name}",
            cls.ints,
            user=True,
            fields=dict(entries),
            self_name=DICT_SELF,
            configs=cls.configs,
            sources=cls.sources,
            flags=cls.flags,
            floats=cls.floats,
            optionals=cls.optionals,
            appended=cls.appended,
            module_dict=True,
        )
        self.dict_classes[id(value)] = d
        return d

    def dict_entries(self, value: ast.Call) -> dict[str, ast.expr] | None:
        """For nn.ModuleDict(dict(k=v, ...)) or nn.ModuleDict({"k": v, ...}),
        its entries; None if value isn't an nn.ModuleDict."""
        if self.qualname(value.func) != MODULE_DICT:
            return None
        arg = value.args[0] if len(value.args) == 1 and not value.keywords else None
        if (
            isinstance(arg, ast.Call)
            and self.is_builtin(arg.func, "dict")
            and not arg.args
            and all(k.arg is not None for k in arg.keywords)
        ):
            return {k.arg: k.value for k in arg.keywords}
        if isinstance(arg, ast.Dict) and all(
            isinstance(k, ast.Constant) and isinstance(k.value, str) and k.value.isidentifier()
            for k in arg.keys
        ):
            return {k.value: v for k, v in zip(arg.keys, arg.values)}
        raise FrontendError(
            f"an nn.ModuleDict must be built as {MODULE_DICT_FORM}, with names for keys", value
        )

    def in_made(self, cls: ModuleClass, value: ast.expr | None) -> ast.expr | None:
        """made, where the names are those of cls's __init__."""
        if not isinstance(value, ast.Call):
            return value
        return self.as_instance(cls, lambda: self.made(value))

    def makes_module(self, e: ast.expr | None) -> Function | None:
        """The function that e calls, if it's one that makes a module."""
        if not (isinstance(e, ast.Call) and isinstance(e.func, ast.Name)):
            return None
        if self.is_local(e.func.id):
            return None
        f = self.functions.get(e.func.id)
        return f if f is not None and f.makes is not None else None

    def made(self, value: ast.Call) -> ast.Call:
        """The constructor call that a call like conv3x3(n, 2 * n) comes to:
        what the function returns, with its arguments written out. Any other
        call is returned as it is."""
        if id(value) in self.made_calls:
            return self.made_calls[id(value)][1]
        call, names = value, []
        while (f := self.makes_module(call)) is not None:
            if f.node.name in names:
                raise FrontendError(f"`{f.node.name}` calls itself", value)
            names.append(f.node.name)
            result = returned_module(f.node)
            env = bound_arguments(f.node, call)
            # its other names are the module's, which must mean the same here
            for n in ast.walk(result):
                if isinstance(n, ast.Name) and n.id not in env and self.shadows(n.id):
                    raise FrontendError(
                        f"`{f.node.name}` uses `{n.id}`, which is a parameter of "
                        f"`{self.cls.name}.__init__` here",
                        value,
                    )
            call = ast.copy_location(inlined(result, env), value)
        self.made_calls[id(value)] = (value, call)
        return call

    def shadows(self, name: str) -> bool:
        """Whether name is a parameter of the __init__ whose names are used."""
        init = None if self.cls is None else self.functions.get(self.cls.init)
        return init is not None and any(a.arg == name for a in all_args(init.node))

    def in_class(self, cls: ModuleClass, e: ast.expr) -> ModuleClass | None:
        """class_named, where the names are those of cls's __init__."""
        return self.as_instance(cls, lambda: self.class_named(e))

    def as_instance(self, cls: ModuleClass, f, own: bool = False):
        """Run f where the names are those of cls's __init__, standing for an
        instance's dims: its int parameters, and self. own is whether the
        instance is the self of the method translated, so its flags are the
        case's."""
        saved = (
            self.own,
            self.locals,
            self.module_locals,
            self.config_locals,
            self.nones,
            self.value_locals,
            self.dtypes,
            self.terms,
            self.cls,
            self.self_name,
            self.in_init,
            self.in_instance,
        )
        self.dtypes = dict.fromkeys(cls.ints, NUMBER)
        self.locals = {n: n for n in cls.ints if n not in cls.sources}
        self.module_locals, self.nones, self.value_locals = {}, set(), {}
        self.config_locals = {p: Config.of(c, flags=False) for p, c in cls.configs.items()}
        self.terms = {}
        self.cls, self.self_name, self.in_init, self.in_instance = cls, cls.self_name, False, True
        self.own = own
        try:
            return f()
        finally:
            (
                self.own,
                self.locals,
                self.module_locals,
                self.config_locals,
                self.nones,
                self.value_locals,
                self.dtypes,
                self.terms,
                self.cls,
                self.self_name,
                self.in_init,
                self.in_instance,
            ) = saved

    def field(self, base: Instance, name: str, e: ast.AST) -> ast.expr:
        """The value __init__ assigns to base.name, in the case translated."""
        cls = base.cls
        if name not in cls.fields:
            raise FrontendError(f"`{cls.name}` has no attribute `{name}` assigned in __init__", e)
        value = self.field_value(base, name, e)
        if value is None:
            raise FrontendError(
                f"`self.{name}` must be assigned once, at the top level of "
                f"`{cls.name}.__init__`, for its methods to know its value",
                e,
            )
        return value

    def field_value(self, base: Instance, name: str, e: ast.AST) -> ast.expr | None:
        """The value __init__ assigns to base.name, or None if it isn't one
        assignment. For one assigned inside `if`s, the tests around each
        assignment are decided in the case, in base's __init__, so they may
        split it; exactly one assignment must run."""
        value = base.cls.fields.get(name)
        if not isinstance(value, Guarded):
            return value

        def taken() -> list[ast.expr]:
            what = "an `if` around an attribute's assignment"
            return [
                v
                for guards, v in value.assignments
                if all(self.static_test(t, t, what) == want for t, want in guards)
            ]

        deciding, self.deciding = self.deciding, True
        try:
            values = self.as_instance(base.cls, taken, base.own)
        finally:
            self.deciding = deciding
        if len(values) > 1:
            raise FrontendError(
                f"`self.{name}` is assigned more than once in this case of "
                f"`{base.cls.name}.__init__`; it must be assigned once for its methods to "
                "know its value",
                e,
            )
        if not values:
            guards, _ = value.assignments[0]
            where = " and ".join(
                f"`if {ast.unparse(t)}:`" if want else f"the `else` of `if {ast.unparse(t)}:`"
                for t, want in guards
            )
            raise FrontendError(
                f"`self.{name}` isn't assigned in this case: `{base.cls.name}.__init__` assigns "
                f"it under {where}",
                e,
            )
        return values[0]

    def field_instance(self, base: Instance, name: str, e: ast.AST) -> Instance:
        """The module base.name: the arguments its constructor was called with
        in __init__, as terms over base's instance dims."""
        value = self.in_made(base.cls, self.field(base, name, e))
        assert isinstance(value, ast.Call)
        return self.built_instance(base, name, value, e)

    def list_instance(self, e: ast.expr) -> ModuleItems | None:
        """The modules of an nn.ModuleList attribute such as self.layers. They
        are all built by the same call, so one instance stands for each."""
        if not isinstance(e, ast.Attribute):
            return None
        base = self.instance(e.value)
        if base is None or not base.cls.user or e.attr not in base.cls.fields:
            return None
        value = self.field(base, e.attr, e)
        element = self.as_instance(base.cls, lambda: self.list_element(value), base.own)
        if element is None:
            return None
        inst = self.built_instance(base, e.attr, element.call, e, element.index)

        def bounds() -> list[Json]:
            terms = self.field_terms_of(
                base,
                f"{e.attr}'s range",
                lambda: list(self.range_bounds(element.over)),
                e,
                f"the length of `self.{e.attr}`",
            )
            return [substitute(t, base) for t in terms]

        return ModuleItems(inst, element.index is not None, bounds)

    def list_element(self, value: ast.expr) -> ListElement | None:
        """For nn.ModuleList([C(...) for i in range(n)]), the call that builds
        each module; None if value isn't an nn.ModuleList."""
        if not (isinstance(value, ast.Call) and self.qualname(value.func) == MODULE_LIST):
            return None
        comp = value.args[0] if len(value.args) == 1 and not value.keywords else None
        return self.element_of(comp, value, f"an nn.ModuleList must be built as {MODULE_LIST_FORM}")

    def element_of(self, comp: ast.expr | None, value: ast.expr, message: str) -> ListElement:
        """The call that builds each module of [C(...) for i in range(n)]."""
        if not (isinstance(comp, ast.ListComp) and len(comp.generators) == 1):
            raise FrontendError(message, value)
        gen = comp.generators[0]
        if (
            gen.ifs
            or gen.is_async
            or not isinstance(gen.target, ast.Name)
            or not isinstance(gen.iter, ast.Call)
            or not isinstance(gen.iter.func, ast.Name)
            or gen.iter.func.id != "range"
            or self.is_local("range")
        ):
            raise FrontendError(message, gen)
        element = comp.elt
        if not (
            isinstance(element, ast.Call)
            and (self.class_named(element.func) or self.makes_module(element)) is not None
        ):
            raise FrontendError(message, comp.elt)
        i = gen.target.id
        used = any(isinstance(n, ast.Name) and n.id == i for n in ast.walk(element))
        return ListElement(element, i if used else None, gen.iter)

    def constructor_ints(self, cls: ModuleClass, value: ast.Call) -> list[Json]:
        """The instance dims of the module that value, a call of cls, makes."""
        params = self.init_params(cls, value)
        keywords = {k: v for k, v in keywords_of(value).items() if k not in cls.functions}
        thunks = self.bind_thunks(params, list(value.args), keywords)
        by_name = dict(zip((p.name for p in params), thunks))
        pairs = {n: (p.name, i) for p in params if p.pair for i, n in enumerate(pair_names(p.name))}
        out = []
        for n in cls.ints:
            if n in pairs:
                param, i = pairs[n]
                out.append(by_name[param]()[i])
                continue
            param, fld = cls.sources.get(n, (n, None))
            t = by_name[param]()
            out.append(t if fld is None else self.config_field(t, fld, value))
        return out

    def module_value(self, e: ast.expr, label: str) -> Instance | None:
        """The module that e is, if it's one, in a function or a method. label
        names one that's made here."""
        if self.in_init:
            return None
        if (
            isinstance(e, ast.Call)
            and isinstance(e.func, ast.Attribute)
            and e.func.attr in SAME_MODULE
        ):
            # Net(3).to(device)
            inst = self.module_value(e.func.value, label)
            if inst is not None and f"{inst.cls.name}.{e.func.attr}" not in self.functions:
                return inst
            return None
        if self.is_new_module(e):
            return self.made_here(e, label)
        if isinstance(e, ast.Name) and e.id == self.self_name:
            return None
        return self.instance(e)

    def made_here(self, e: ast.Call, label: str) -> Instance:
        """The module that e makes in a function. Its instance dims get names of
        their own, since the variables that e uses may change later."""
        if self.before is None:
            raise FrontendError(
                f"a module can't be made in a part of an expression that may not run: "
                f"`{ast.unparse(e)}`",
                e,
            )
        value = self.made(e)
        cls = self.class_named(value.func)
        assert cls is not None
        if cls.name == SEQUENTIAL:
            parts = []
            for i, a in enumerate(self.sequence(value)):
                if isinstance(a, ListElement) or not self.is_new_module(a):
                    raise FrontendError(
                        "an nn.Sequential that's made in a function must be given new modules, "
                        "e.g. `nn.Sequential(nn.Linear(3, 4), nn.ReLU())`",
                        e,
                    )
                parts.append(Part(self.made_here(a, f"{label}[{i}]")))
            return Instance(cls, [], parts=parts)
        self.use_init(cls)

        def let(name: str, t: Json) -> None:
            self.before.append(ir.At(e.lineno, self.text(e), ir.Let(name, t)))

        let(f"({label})", self.built(e, module=True))
        ints = []
        for n, t in zip(cls.ints, self.constructor_ints(cls, value)):
            name = f"{label}.{n}"
            while name in self.taken:
                name += "'"
            self.taken.add(name)
            let(name, t)
            # so that it's known wherever the locals are
            self.locals[name] = name
            ints.append(ir.Var(name))
        return Instance(cls, ints)

    def built_instance(
        self, base: Instance, name: str, value: ast.Call, e: ast.AST, index: str | None = None
    ) -> Instance:
        """The module the call value builds for base.name in __init__. index is
        the variable that numbers the modules of an nn.ModuleList, if the call
        uses it: INDEX, in the instance's terms."""
        value = self.in_made(base.cls, value)
        cls = self.in_class(base.cls, value.func)
        assert cls is not None

        def terms() -> list[Json]:
            if index is not None:
                self.locals[index] = INDEX
            return self.constructor_ints(cls, value)

        if cls.name == SEQUENTIAL:
            return Instance(cls, [], parts=self.parts(base, name, value, e))
        ints = self.field_terms_of(base, name, terms, e, f"the arguments that build `self.{name}`")
        return Instance(cls, [substitute(t, base) for t in ints])

    def parts(self, base: Instance, name: str, value: ast.Call, e: ast.AST) -> list[Part]:
        """The modules of base.name, which value, an nn.Sequential(...), builds."""
        out = []
        for i, a in enumerate(self.sequence(value)):
            part = f"{name}[{i}]"
            if not isinstance(a, ListElement):
                if self.as_instance(base.cls, lambda a=a: self.is_new_module(a)):
                    out.append(Part(self.built_instance(base, part, a, e)))
                    continue
                raise FrontendError(f"{SEQUENTIAL_FORM}: `{ast.unparse(a)}`", a)
            low, high = self.field_terms_of(
                base,
                f"{part}'s range",
                lambda a=a: list(self.range_bounds(a.over)),
                e,
                f"the number of modules in `self.{name}`",
            )
            inst = self.built_instance(base, part, a.call, e)
            out.append(Part(inst, (substitute(low, base), substitute(high, base))))
        return out

    def is_new_module(self, e: ast.expr) -> bool:
        """Whether e is a call that makes a module."""
        return isinstance(e, ast.Call) and (
            self.class_named(e.func) is not None or self.makes_module(e) is not None
        )

    def sequence(self, value: ast.Call) -> list[ast.expr | ListElement]:
        """The arguments of an nn.Sequential(...): modules, and *[C(...) for _
        in range(n)]."""
        if value.keywords:
            raise FrontendError(SEQUENTIAL_FORM, value)
        out: list[ast.expr | ListElement] = []
        for a in value.args:
            if not isinstance(a, ast.Starred):
                out.append(a)
                continue
            element = self.element_of(a.value, a, SEQUENTIAL_FORM)
            if element.index is not None:
                raise FrontendError(
                    "the modules of `*[...]` in an nn.Sequential must all be built alike, so "
                    f"they can't use `{element.index}`",
                    a,
                )
            out.append(element)
        return out

    def apply(self, inst: Instance, args: list[Arg], keywords: dict[str, ast.expr], e) -> Json:
        """A call to an nn.Sequential: each module is given what the one
        before it returns."""
        if inst.parts is None:
            raise FrontendError("the modules of this nn.Sequential aren't known here", e)
        if len(args) != 1 or keywords or isinstance(args[0], ast.Starred):
            raise FrontendError("an nn.Sequential takes one argument", e)
        t = self.arg_term(args[0], None)
        for p in inst.parts:
            if p.bounds is None:
                t = self.method_call(p.inst, "forward", [("x", t)], {}, e)
                continue
            # a loop, which is a statement of its own
            if self.before is None:
                raise FrontendError(
                    "a call to an nn.Sequential that repeats a module must be in a statement of "
                    "its own, like `x = self.layer(x)`",
                    e,
                )
            # no local can have this name, and the same call again in this
            # statement gives the same value
            name = self.text(e)
            index = f"{name} (index)"
            outer, self.before = self.before, None  # what's in the loop can't go before it
            try:
                step = self.method_call(p.inst, "forward", [("x", ir.Var(name))], {}, e)
            finally:
                self.before = outer
            loop = ir.For(index, *p.bounds, [[name, name]], [ir.Let(name, step)])
            self.before += [
                ir.At(e.lineno, name, ir.Let(name, t)),
                ir.At(e.lineno, name, loop),
            ]
            t = ir.Var(name)
        return t

    def value_field(self, base: Instance, name: str, e: ast.AST) -> Json:
        """Any other attribute, e.g. self.d_k = d_model // h: the expression
        __init__ assigns it, evaluated again from base's instance dims. It
        has no other inputs, so it has the same shape (or int value)."""
        value = self.field(base, name, e)
        (term,) = self.field_terms_of(base, name, lambda: [self.term(value)], e, f"`self.{name}`")
        return substitute(term, base)

    def field_terms_of(
        self, base: Instance, name: str, compute, e: ast.AST, what: str
    ) -> list[Json]:
        """compute() where the names are those of base's class's __init__,
        once per attribute."""
        cls = base.cls
        key = (cls.name, name, base.own)
        if key in self.field_terms:
            if self.field_terms[key] is None:
                raise CycleError(f"`self.{name}` is defined in terms of itself", e)
            return self.field_terms[key]
        self.field_terms[key] = None
        try:
            terms = self.as_instance(cls, compute, base.own)
        except CycleError as err:
            del self.field_terms[key]
            raise CycleError(err.message, e) from None  # reported where it's used
        except (FrontendError, BindError) as err:
            del self.field_terms[key]
            message = err.message if isinstance(err, FrontendError) else str(err)
            raise FrontendError(
                f"{what} can't be computed outside `{cls.name}.__init__`: {message}", e
            ) from None
        self.field_terms[key] = terms
        return terms

    def init_params(self, cls: ModuleClass, e: ast.AST) -> list[Param]:
        """The parameters of cls's constructor, not counting self."""
        if cls.user:
            f = self.functions.get(cls.init)
            if f is None:
                if cls.init in self.unannotated:
                    raise FrontendError(f"`{cls.init}` has no annotations", e)
                return []
            if f.overload is None:
                raise FrontendError(f"`{cls.init}`'s signature has errors", e)
            return f.overload.params
        callee = self.stubs.functions.get(cls.init)
        return [] if callee is None else callee.overloads[0].params

    def construct(self, cls: ModuleClass, e: ast.Call) -> Json:
        """A call to cls's constructor, which returns None; the frontend
        keeps track of the instance."""
        args, keywords = list(e.args), keywords_of(e)
        if cls.name == SEQUENTIAL:
            built = []
            for a in self.sequence(e):
                if isinstance(a, ListElement):
                    some = ir.Compare("Lt", *self.range_bounds(a.over))
                    built.append(ir.If(some, self.maybe_built(a.call), ir.Tuple([])))
                elif self.is_new_module(a):
                    built.append(self.built(a, module=True))
                else:
                    raise FrontendError(f"{SEQUENTIAL_FORM}: `{ast.unparse(a)}`", a)
            return ir.Tuple(built)
        if cls.user:
            params = self.init_params(cls, e)
            if cls.init not in self.functions:
                if args or keywords:
                    raise FrontendError(f"`{cls.name}` takes no arguments", e)
                return ir.Tuple([])
            given = {n: keywords.pop(n) for n in cls.functions}
            try:
                terms = self.bind(params, args, keywords)
            except BindError as err:
                raise not_bound(cls.name, err, e) from None
            by_name = {p.name: t for p, t in zip(params, terms)}
            for name, f in given.items():
                self.check_function(cls, name, f, by_name, e)
            return ir.Call(cls.init, self.flatten(params, terms, e))
        callee = self.stubs.functions.get(cls.init)
        if callee is None:
            if args or keywords:
                raise FrontendError(f"no stub for `{cls.init}`", e)
            return ir.Tuple([])
        return self.stub_call(callee, args, keywords, e)

    # ---- functions that a constructor is given ----

    def function_type(self, cls: ModuleClass, name: str) -> tuple[Json, Json, list[str]]:
        """What a Callable[[T], U] parameter of cls's __init__ takes and
        returns, over the instance dims and T's other dims, which are listed."""
        ann = cls.functions[name]
        elts = ann.slice.elts if isinstance(ann.slice, ast.Tuple) else []
        if len(elts) != 2 or not isinstance(elts[0], ast.List) or len(elts[0].elts) != 1:
            raise FrontendError(
                f"`{name}` must be a function of one array, "
                '`Callable[[Float[Tensor, "..."]], Float[Tensor, "..."]]`',
                ann,
            )
        what = f"parameter {name}"
        scope = Scope(False, set(cls.ints))
        takes, _ = typ_of(elts[0].elts[0], scope, True, what)
        returns, _ = typ_of(elts[1], scope, False, what)
        dims = []
        for entry in takes[1] if takes[0] == "Array" else [None]:
            if entry is None or entry[0] not in ("Id", "Int"):
                raise FrontendError(f"the dims that `{name}` takes must be names or numbers", ann)
            if entry[0] == "Id" and entry[1] not in cls.ints and entry[1] not in dims:
                dims.append(entry[1])
        known = {*cls.ints, *dims}
        for entry in returns[1] if returns[0] == "Array" else [None]:
            if entry is None or not dim_names(entry) <= known:
                raise FrontendError(f"`{name}` must return a shape over the dims it takes", ann)
        return takes, returns, dims

    def call_function(self, base: Instance, name: str, args: list[Arg], keywords, e) -> Json:
        """self.f(x), for a function that __init__ was given: what it returns
        is what the annotation says, which check_function checks where the
        module is made. Its own dims are at least 1 (see there)."""
        takes, returns, dims = self.function_type(base.cls, name)
        if len(args) != 1 or keywords or isinstance(args[0], ast.Starred):
            raise FrontendError(f"`{ast.unparse(e.func)}` takes one array", e)
        key = f"{base.cls.name}.{name}"
        params = [[n, ir.IntType()] for n in base.cls.ints]
        at_least_1 = [["Le", ir.Int(1), ir.Id(d)] for d in dims]
        sig = ir.signature([*params, [f"({name}'s argument)", takes]], returns, at_least_1, [], [])
        sig["instances"] = base.cls.instances()
        self.env[key] = [sig]
        return ir.Call(key, [*base.ints, self.arg_term(args[0], None)])

    def check_function(
        self, cls: ModuleClass, name: str, f: ast.expr, by_name: dict[str, Json], e: ast.AST
    ) -> None:
        """Check that f, a module made here for cls's parameter name, takes
        and returns what the annotation says, whatever its argument: one with
        any sizes, of at least 1. Most layers reject an empty array, and an
        annotation has no place to say so."""
        where = f"`{name}` of `{self.specialised.get(cls.name, cls.name)}`"
        if not (self.in_init and self.before is not None and self.is_new_module(f)):
            raise FrontendError(
                f"{where} must be given a new module, in `__init__` and not in a list of modules",
                e,
            )
        if cls.sources:
            raise FrontendError(f"{where} can't be checked if `__init__` takes a config", e)
        takes, returns, dims = self.function_type(cls, name)
        ints = [by_name[n] for n in cls.ints]
        params = [[n, ir.IntType()] for n in cls.ints]
        key = f"{cls.name}.{name}"
        at_least_1 = [["Le", ir.Int(1), ir.Id(d)] for d in dims]
        some, result = f"an argument of {key}", f"the result of {key}"
        self.env[some] = [ir.signature(params, takes, [], dims, at_least_1)]
        self.env[result] = [
            ir.signature(
                [*params, ["(argument)", takes], ["(result)", returns]], ir.NoneType(), [], [], []
            )
        ]
        me = self.instance(ast.Name(self.self_name, ast.Load()))
        inst = self.built_instance(me, f"{key} on line {e.lineno}: {id(f)}", f, e)
        x, y = f"({some})", f"({result})"
        text = self.text(f)
        self.before += [ir.At(f.lineno, text, ir.Let(x, ir.Call(some, ints)))]
        t = self.method_call(inst, "forward", [("x", ir.Var(x))], {}, f)
        self.before += [
            ir.At(f.lineno, text, ir.Let(y, t)),
            ir.At(
                f.lineno, text, ir.Let("(checked)", ir.Call(result, [*ints, ir.Var(x), ir.Var(y)]))
            ),
        ]

    def given_function(self, e: ast.expr) -> tuple[Instance, str] | None:
        """The module and the parameter, if e is self.f, which __init__ sets
        to a Callable that it was given."""
        if not isinstance(e, ast.Attribute):
            return None
        base = self.field_of(e)
        value = None if base is None else base.cls.fields[e.attr]
        if isinstance(value, ast.Name) and value.id in base.cls.functions:
            return base, value.id
        return None

    def method_call(
        self, inst: Instance, name: str, args: list[Arg], keywords: dict[str, ast.expr], e: ast.AST
    ) -> Json:
        """A call to an instance's method, which takes its dims first."""
        key = f"{inst.cls.name}.{name}"
        if inst.cls.name == SEQUENTIAL and name == "forward":
            return self.apply(inst, args, keywords, e)
        if name == "__init__":
            raise FrontendError("calling `__init__` isn't supported", e)
        if name in inst.cls.attrs:
            raise FrontendError(f"`{name}` isn't a module, so it can't be called", e)
        if inst.cls.module_dict and name == "forward":
            raise FrontendError(
                f"`{inst.cls.name}` is an nn.ModuleDict, so it can't be called; its entries can",
                e,
            )
        if inst.cls.module_dict and name not in inst.cls.fields:
            raise FrontendError(f"`{inst.cls.name}` has no entry `{name}`", e)
        if inst.cls.user:
            f = self.functions.get(key)
            if name in inst.cls.fields:
                value = self.field(inst, name, e)  # it must be assigned once
                if is_none(value):
                    raise FrontendError(f"`self.{name}` is None here, so it can't be called", e)
                raise FrontendError(f"`self.{name}` isn't a module, so it can't be called", e)
            if f is None:
                if key in self.unannotated:
                    return self.follow_method(key, inst, args, keywords, e)
                raise FrontendError(f"`{inst.cls.name}` has no method `{name}`", e)
            return self.user_call(key, f, inst.ints, args, keywords, e)
        callee = self.stubs.functions.get(key)
        if callee is None:
            raise FrontendError(f"no stub for `{key}`", e)
        self.use_init(inst.cls)
        return self.stub_call(callee, args, keywords, e, prefix=inst.ints)

    def use_init(self, cls: ModuleClass) -> None:
        """A stub class's instances satisfy its constructor's requires, so the
        checker needs its signature."""
        init = self.stubs.functions.get(cls.init)
        if not cls.user and init is not None:
            self.env[init.name] = [ov.sig for ov in init.overloads]

    def attribute_call(self, inst: Instance, attr: str, value: Json | None = None) -> Json:
        """Reading a declared attribute, or with a value, assigning it: calls
        to functions of the instance's dims, whose types are the declaration
        (see attribute_signatures)."""
        getter, setter = attribute_signatures(inst.cls.ints, inst.cls.attrs[attr])
        if inst.cls.ints:
            # the declaration may rely on the class invariant
            getter["instances"] = setter["instances"] = inst.cls.instances()
        self.use_init(inst.cls)
        if value is None:
            self.env[inst.cls.getter(attr)] = [getter]
            return ir.Call(inst.cls.getter(attr), list(inst.ints))
        self.env[inst.cls.setter(attr)] = [setter]
        return ir.Call(inst.cls.setter(attr), list(inst.ints) + [value])

    def user_call(
        self,
        key: str,
        f: Function,
        prefix: list[Json],
        args: list[Arg],
        keywords: dict[str, ast.expr],
        e: ast.AST,
    ) -> Json:
        """A call to a user function or method (after prefix, its instance
        dims). The Optional parameters given None select the variant called,
        and a module argument is passed as its dims."""
        if f.overload is None:
            raise FrontendError(f"`{key}`'s signature has errors", e)
        params = f.overload.params
        try:
            terms = self.bind(params, args, keywords)
        except BindError as err:
            raise not_bound(key, err, e) from None
        nones = frozenset(p.name for p, t in zip(params, terms) if t is NONE)
        variant = f.variant(nones)
        if variant is None:
            name, line = refused(f.node, nones)
            raise FrontendError(
                f"`{name}` is None here, and `{key}` always raises then (on line {line})", e
            )
        marks = self.marks(params, by_name(params, args, keywords))
        return ir.Call(variant.name, [*prefix, *self.flatten(params, terms, e), *marks])

    # ---- statements ----

    def body(self, f: Function, v: Variant, case: Case) -> list[Json]:
        params = v.overload.params
        present = [p for p in params if p.name not in v.nones]
        self.locals = {
            p.name: p.ir_name
            for p in present
            if p.module is None and p.config is None and p.value is None
        }
        self.module_locals = {
            p.name: Instance(p.module, [ir.Var(n) for n in p.ints])
            for p in present
            if p.module is not None
        }
        self.config_locals = {
            p.name: Config.of(p.config, flags=True) for p in present if p.config is not None
        }
        # IR names that locals can't take: the instance dims, and config fields
        self.reserved = set(f.cls.ints if f.cls is not None else ()) | {
            n for c in self.config_locals.values() for n in c.cls.passed
        }
        self.nones = set(v.nones)
        self.value_locals = {p.name: p.value for p in present if p.value is not None}
        self.dtypes = {a.arg: of_annotation(a.annotation) for a in all_args(f.node)}
        self.sizes = {p.name: p.size for p in present}
        self.lists = set()
        self.permuted = {}
        self.drawn = {}
        self.data = {}
        self.gone_over = training.only_gone_over(f.node)
        self.gathered = {}
        self.empty = gather.always_empty(f.node, lambda e: self.qualname(e) in LIST_FUNCTIONS)
        self.parameter_values(f.node, all_args(f.node))
        self.masks_in(f.node)
        self.growing = appended_names(f.node.body)
        self.own_names = {x for s in f.node.body for x in toplevel.stored(s)}
        self.after_loop, self.not_none = set(), set()
        self.one_branch = set()
        self.branches = self.splits = 0
        self.taken = {n for p in present if p.module is not None for n in p.ints}
        self.configs_made = []
        self.case_name = case.name
        self.optional_locals = set()
        self.returned_none.pop(case.name, None)
        self.sig = case.sig
        self.case = case.flags
        # fields may depend on the flags, so they're computed again per case
        self.field_terms, self.field_dtypes = {}, {}
        self.own = True
        self.terms = {}
        self.scope = v.scope
        self.cls = f.cls
        self.in_init = f.cls is not None and f.node.name == "__init__"
        self.self_name = f.node.args.args[0].arg if f.cls is not None else None
        self.making = f.makes
        if f.makes is not None:
            returned_module(f.node)  # callers must know what it makes
        self.returns_none = v.overload.sig["ret"] == ir.NoneType() and f.makes is None
        stmts = list(f.node.body)
        if stmts and is_docstring(stmts[0]):
            stmts.pop(0)
        facts = self.config_facts(f) + self.tuples(f, present)
        if f.node.name == toplevel.NAME:
            self.skipped, self.unknown = {}, {}
            try:
                out, returned = self.block(stmts)
                self.note_skipped()
                self.top_level = bool(out)
            finally:
                self.skipped = None
        else:
            out, returned = self.block(stmts)
            if not self.in_init:
                self.sig["ensures"] += self.asserted(stmts)
        out = self.case_conditions(f, case) + self.case_facts(f, case) + facts + out
        # falling off the end returns None
        if self.returns_none and not returned:
            out.append(ir.Return(ir.Tuple([])))
        return out

    def note_skipped(self) -> None:
        """A note of the lines that weren't checked, and why the first wasn't.
        What only calls other libraries, like a logger, isn't worth one."""

        def other_library(s: ast.stmt) -> bool:
            f = s.value.func if isinstance(s, ast.Expr) and isinstance(s.value, ast.Call) else None
            while isinstance(f, ast.Attribute):
                f = f.value
            root = self.aliases.get(f.id, "torch") if isinstance(f, ast.Name) else "torch"
            return root.split(".")[0] not in ("torch", "einops")

        def has_error(s: ast.stmt) -> bool:
            last = s.lineno if hasattr(s, "body") else s.end_lineno or s.lineno
            return any(n in self.misuses for n in range(s.lineno, last + 1))

        found = {
            k: why
            for k, (s, why) in sorted(self.skipped.items())
            if not other_library(s) and not has_error(s)
        }
        reasons = {}
        for (line, _), why in found.items():
            if "isn't known, from line" not in why:
                reasons.setdefault(why, line)
        if found:
            why = "; ".join(f"{why} (line {n})" for why, n in list(reasons.items())[:4])
            why = why or next(iter(found.values()))
            why += "; ..." if len(reasons) > 4 else ""
            self.note_once(min(found)[0], f"{toplevel.lines(found)} not checked: {why}")

    def tuples(self, f: Function, params: list[Param]) -> list[Json]:
        """The parameters that are tuples of ints, from the ints."""
        out = []
        for p in params:
            if p.size is not None:
                ints = ir.Tuple([ir.Var(n) for n in item_names(p.name, p.size)])
                out.append(ir.At(f.node.lineno, p.name, ir.Let(p.ir_name, ints)))
        return out

    def config_facts(self, f: Function) -> list[Json]:
        """What __post_init__ made true of each config parameter. A method's
        instance dims may be a config's fields, and __init__ states these
        facts of them, like its asserts."""
        out: list[Json] = []
        for name, cfg in list(self.config_locals.items()):
            for fact in cfg.cls.facts:
                test = inlined(fact, {CONFIG: ast.Name(name, ast.Load())})
                out += self.assertion(ast.copy_location(ast.Assert(test), fact))
        self.terms = {}
        return out

    def case_conditions(self, f: Function, case: Case) -> list[Json]:
        """What the case says of self's instance dims, which don't change once
        it's made."""
        out = []
        for key, value in case.flags.items():
            if key in self.conditions:
                c = self.conditions[key]
                fact = ir.Assert(c if value else ir.Not(c))
                out.append(ir.At(f.node.lineno, f"the case {flag_label(key, value)}", fact))
        return out

    def case_facts(self, f: Function, case: Case) -> list[Json]:
        """What self's __init__ asserted, for a method: the facts of every
        case of __init__ that has the flags this case does."""
        init = (
            None if f.cls is None or self.in_init else self.functions.get(f"{f.cls.name}.__init__")
        )
        if init is None:
            return []
        built = [
            c.facts
            for v in init.variants
            for c in v.cases
            if all(case.flags.get(k, b) == b for k, b in c.flags.items())
        ]
        facts = [x for x in built[0] if all(x in fs for fs in built)] if built else []
        line = f.node.lineno
        return [ir.At(line, "the asserts of `__init__`", ir.Assume(x)) for x in facts]

    def block(self, stmts: list[ast.stmt]) -> tuple[list[Json], bool]:
        """The statements' IR, and whether they return. An `if` on whether a
        local is None is decided here, so only the branch taken is
        translated."""
        out: list[Json] = []
        try:
            return out, self.statements(stmts, out)
        except FrontendError as err:
            if not any(key in self.conditions for key in self.case):
                raise
            # it may be only this case that's wrong, and one that can't be: the
            # settings that make it may break another assert or condition
            text = "" if err.node is None else self.text(err.node)
            out.append(ir.At(err.line or stmts[0].lineno, text, ir.Never(err.message)))
            return out, True

    def statements(self, stmts: list[ast.stmt], out: list[Json]) -> bool:
        """block, adding to out. At the top level of a file, without the
        statements that aren't supported."""
        if self.skipped is None:
            return self.each_statement(stmts, out)
        while True:
            jumps, n_jumps, before = self.jumps, len(self.jumps), self.before
            branches, splits = self.branches, self.splits
            reached: list[Reached] = []
            try:
                return self.each_statement(stmts, out, reached)
            except FrontendError as err:
                i, n, state = reached[-1]
                del out[n:]
                self.restore(state)
                self.jumps, self.before = jumps, before
                del jumps[n_jumps:]
                self.branches, self.splits = branches, splits
                if isinstance(err, Lost) and err.name in self.locals:
                    # it isn't known in the loop either, then
                    self.forget(err.name)
                    self.unknown[err.name] = err.line
                    stmts = stmts[i:]
                    continue
                self.skip(stmts[i], err)
                stmts = stmts[i + 1 :]

    def skip(self, s: ast.stmt, err: FrontendError, noted: bool = True) -> None:
        """Go on after a statement of the top level that isn't supported,
        without what it may change."""
        if isinstance(s, ast.Expr) and isinstance(s.value, (ast.Name, ast.Constant)):
            return  # it does nothing
        if toplevel.leaves_loop(s):
            raise err  # the loop is skipped
        if isinstance(err, Mistake):
            found = Error(err.line or s.lineno, toplevel.NAME, err.message)
            if found not in self.errors:
                self.errors.append(found)
        elif noted:
            why = err.message
            unknown = sorted(toplevel.names(s) & self.unknown.keys())
            if unknown and not hasattr(s, "body"):
                why = f"`{unknown[0]}` isn't known, from line {self.unknown[unknown[0]]}"
            self.skipped.setdefault((s.lineno, s.end_lineno or s.lineno), (s, why))
        self.changed([s], assigned_names([s]))
        lost = toplevel.stored(s)
        exposed = toplevel.exposed(s)
        modules = {i.cls.name for n, i in self.module_locals.items() if n in exposed}
        lost |= {n for n, i in self.module_locals.items() if i.cls.name in modules}
        lost |= exposed & (self.config_locals.keys() | self.lists)
        if toplevel.sets_part(s):
            # an attribute of something that may have several names
            lost |= self.module_locals.keys() | self.config_locals.keys() | self.lists
        if toplevel.may_stop(s):
            lost |= toplevel.names(s)
        if toplevel.dynamic(s):
            lost |= {*self.locals, *self.module_locals, *self.config_locals, *self.nones}
            lost |= self.value_locals.keys()
        for name in lost:
            self.forget(name)
            self.unknown[name] = s.lineno

    def each_statement(
        self, stmts: list[ast.stmt], out: list[Json], reached: list[Reached] | None = None
    ) -> bool:
        following = self.following
        try:
            return self.in_turn(stmts, out, reached, following)
        finally:
            self.following = following

    def in_turn(
        self,
        stmts: list[ast.stmt],
        out: list[Json],
        reached: list[Reached] | None,
        following: list[list[ast.stmt]],
    ) -> bool:
        for i, s in enumerate(stmts):
            self.changed(stmts[max(i - 1, 0) : i])
            self.following = [stmts[i + 1 :], *following]
            if reached is not None:
                reached.append((i, len(out), self.state()))
                if hasattr(s, "understood"):
                    self.skip(s, FrontendError("", s), noted=False)
                    continue
                if s.lineno in self.without and not hasattr(s, "skipped"):
                    why = self.without[s.lineno]
                    message = f"an error is on line {s.lineno}" if why is None else why
                    self.skip(s, FrontendError(message, s), noted=why is not None)
                    continue
                if hasattr(s, "skipped"):
                    self.skip(s.skipped[0], FrontendError(s.skipped[1], s))
                    continue
            if isinstance(s, ast.Raise) or self.exits(s):
                out.append(ir.At(s.lineno, self.text(s), ir.Raise()))
                return True
            if isinstance(s, (ast.Break, ast.Continue)):
                # the loop fills in names, once it knows what it carries
                names: list[str] = []
                self.jumps.append((s, names, self.state()))
                jump = ir.Break if isinstance(s, ast.Break) else ir.Continue
                out.append(ir.At(s.lineno, self.text(s), jump(names)))
                return True
            if isinstance(s, ast.Pass) or (
                isinstance(s, ast.Expr)
                and (isinstance(s.value, ast.Constant) or hasattr(s, "result"))
            ):
                continue
            if isinstance(s, ast.Assert):
                if self.never(s.test):
                    out.append(ir.At(s.lineno, self.text(s), ir.Raise()))
                    return True
                out += self.assertion(s)
                continue
            if self.in_init and is_super_init(s):
                continue  # nn.Module's __init__
            groups = training.group_loop(s) if isinstance(s, ast.For) else None
            if groups is not None and self.value_kind(groups[0]) == training.OPTIMIZER:
                for x in groups[1]:
                    out.append(ir.At(x.lineno, self.text(x), ir.Let("(option)", self.term(x))))
                continue
            if isinstance(s, ast.For):
                self.changed([s], assigned_names([s]))
                kept, before = self.kept_after(s), self.state()
                replaced = [] if self.skipped is None else self.replaced(s)
                try:
                    stated = self.whole_loop(s, kept, replaced)
                except Replaced as err:
                    self.restore(before)
                    stated = self.whole_loop(s, kept, [err.name])
                out += stated[0]
                if stated[1]:
                    return True
                self.masks = before.masks
                continue
            if isinstance(s, ast.With) and all(self.is_context(x) for x in s.items):
                inner, returned = self.block(s.body)
                out += inner
                if returned:
                    return True
                continue
            if isinstance(s, ast.Expr) and self.is_mode_call(s.value):
                continue
            if isinstance(s, ast.If):
                if len(s.body) == 1 and isinstance(s.body[0], ast.Raise) and not s.orelse:
                    # if n % k != 0: raise ...: like an assert
                    test = ast.copy_location(negated(s.test), s.test)
                    out += self.assertion(ast.copy_location(ast.Assert(test), s))
                    continue
                test = self.condition(s.test)
                if not isinstance(test, bool):
                    inner, returned, done = self.branch(s, test, stmts[i + 1 :])
                    out += inner
                    if returned or done:
                        return returned
                    continue
                inner, returned = self.block(s.body if test else s.orelse)
                out += inner
                if returned:
                    return True
                continue
            targets = s.targets if isinstance(s, ast.Assign) else []
            if isinstance(s, ast.AnnAssign) and s.value and optional_inner(s.annotation):
                targets = [s.target]
            if len(targets) == 1 and isinstance(targets[0], ast.Name) and self.static_none(s.value):
                # x = None, or another variable that's None: known statically,
                # like a None parameter
                name = targets[0].id
                self.assign(name)
                del self.locals[name]
                self.nones.add(name)
                continue
            if isinstance(s, ast.Expr) and self.is_print(s.value):
                outer, self.before = self.before, []
                self.statement = s, self.before
                try:
                    terms = self.printed(s.value)
                    out += self.before
                finally:
                    self.before = outer
                if terms:
                    # checked for their preconditions, and otherwise unused
                    out.append(ir.At(s.lineno, self.text(s), ir.Let("(print)", ir.Tuple(terms))))
                continue
            outer, self.before = self.before, []
            self.statement = s, self.before
            try:
                stmt = self.stmt(s)
                out += self.before
            finally:
                self.before = outer
            if stmt is not None:
                out.append(ir.At(s.lineno, self.text(s), stmt))
            if isinstance(s, ast.Return):
                return True
        self.changed(stmts[-1:])
        return False

    def branch(self, s: ast.If, test: Json, rest: list[ast.stmt]) -> tuple[list[Json], bool, bool]:
        """An `if` whose test isn't known until the code runs: both branches
        are checked. Gives its IR, whether every path returns, and whether the
        IR covers rest, the statements after it, too.

        Usually the branches join after it: a local that either assigns is
        whichever value the branch that ran leaves. But if they leave
        different kinds of value, like a mask in one and None in the other,
        what follows is translated once after each branch, since None selects
        what's called."""
        before = self.state()
        self.branches += 1
        try:
            body, body_returns = self.block(s.body)
            after_body = self.state()
            self.restore(before)
            orelse, orelse_returns = self.block(s.orelse)
            after_orelse = self.state()
            names: list[str] = []
            if body_returns != orelse_returns:
                # what follows runs after the other branch only
                self.restore(after_orelse if body_returns else after_body)
                names = sorted(set(self.locals.values()))
            elif not body_returns:
                assigned = assigned_names(s.body) | assigned_names(s.orelse)
                differ = [
                    n
                    for n in assigned
                    if kind(after_body, n) != kind(after_orelse, n)
                    and None not in (kind(after_body, n), kind(after_orelse, n))
                ]
                only_one = [
                    n
                    for n in assigned
                    if (kind(after_body, n) is None) != (kind(after_orelse, n) is None)
                ]
                if any(read_first(rest, n) for n in only_one):
                    # if self.window > 0: x, pad = ...
                    # if self.window > 0: ... pad ...
                    # is checked for each case of a test of self's ints
                    deciding, self.deciding = self.deciding, True
                    try:
                        self.decided(s.test)
                    finally:
                        self.deciding = deciding
                if rest and differ:
                    return self.split(s, test, (body, after_body), (orelse, after_orelse), rest)
                names = self.join(assigned, (body, after_body), (orelse, after_orelse))
        finally:
            self.branches -= 1
        node = ir.Cond(test, body, orelse, names)
        return [ir.At(s.lineno, self.text(s), node)], body_returns and orelse_returns, False

    def split(
        self,
        s: ast.If,
        test: Json,
        body: tuple[list[Json], State],
        orelse: tuple[list[Json], State],
        rest: list[ast.stmt],
    ) -> tuple[list[Json], bool, bool]:
        """A run-time `if` with the statements after it in each branch."""
        if self.splits >= MAX_SPLITS:
            raise FrontendError(
                f"more than {MAX_SPLITS} `if`s leave a variable None, another kind of value, or "
                "another module, in only one branch",
                s,
            )
        self.splits += 1
        paths = []
        for stmts, state in [body, orelse]:
            self.restore(state)
            after, returned = self.block(rest)
            paths.append((stmts + after, returned, self.state()))
        self.splits -= 1
        (body_ir, body_returns, after_body), (orelse_ir, orelse_returns, after_orelse) = paths
        names = []
        if body_returns != orelse_returns:
            self.restore(after_orelse if body_returns else after_body)
            names = sorted(set(self.locals.values()))
        elif not body_returns:
            assigned = assigned_names([s, *rest])
            names = self.join(assigned, (body_ir, after_body), (orelse_ir, after_orelse))
        node = ir.Cond(test, body_ir, orelse_ir, names)
        return [ir.At(s.lineno, self.text(s), node)], body_returns and orelse_returns, True

    def state(self) -> State:
        """What's known about the locals at this point of the body."""
        return State(
            dict(self.locals),
            dict(self.module_locals),
            dict(self.config_locals),
            set(self.nones),
            dict(self.value_locals),
            dict(self.dtypes),
            set(self.lists),
            set(self.after_loop),
            set(self.one_branch),
            dict(self.permuted),
            dict(self.drawn),
            dict(self.data),
            dict(self.largest_of),
            dict(self.masks),
        )

    def restore(self, s: State) -> None:
        self.locals, self.module_locals = dict(s.locals), dict(s.module_locals)
        self.config_locals, self.nones = dict(s.config_locals), set(s.nones)
        self.value_locals, self.dtypes = dict(s.value_locals), dict(s.dtypes)
        self.lists, self.permuted = set(s.lists), dict(s.permuted)
        self.drawn, self.data = dict(s.drawn), dict(s.data)
        self.largest_of, self.masks = dict(s.largest_of), dict(s.masks)
        self.after_loop, self.one_branch = set(s.after_loop), set(s.one_branch)
        # a term may depend on what was known, e.g. on whether a local is None
        self.terms = {}

    def join(
        self,
        assigned: set[str],
        body: tuple[list[Json], State],
        orelse: tuple[list[Json], State],
    ) -> list[str]:
        """The state after a run-time `if`, given its branches and the states
        they leave, and the IR names of the locals to join. A name that they
        leave with different kinds of value can't be used afterwards."""
        a, b = body[1], orelse[1]
        self.restore(a)
        for n in a.locals.keys() & self.taken - b.locals.keys():
            del self.locals[n]  # of a module that only one branch makes
        names = []
        for n in sorted(assigned):
            if kind(a, n) != kind(b, n) or (
                # they may differ, if nothing reads it
                self.skipped is not None and not self.read_later(n)
            ):
                self.forget(n)
                self.one_branch.add(n)
            elif n in a.locals:
                name = a.locals[n]
                if name != b.locals[n]:
                    # one branch reassigns a parameter whose IR name is taken
                    name = name if name not in self.reserved else b.locals[n]
                    for stmts, s in [body, orelse]:
                        if s.locals[n] != name:
                            stmts.append(ir.Let(name, ir.Var(s.locals[n])))
                    self.locals[n] = name
                names.append(name)
                if a.dtypes.get(n) != b.dtypes.get(n):
                    self.dtypes.pop(n, None)
        self.permuted.update((n, p) for n, p in b.permuted.items() if n in self.locals)
        self.drawn = {n: d for n, d in a.drawn.items() if b.drawn.get(n) == d}
        self.data = {n: d for n, d in a.data.items() if b.data.get(n) == d}
        self.largest_of = {n: t for n, t in a.largest_of.items() if b.largest_of.get(n) == t}
        self.masks = {k: m for k, m in a.masks.items() if b.masks.get(k) == m}
        self.one_branch |= b.one_branch
        self.after_loop |= b.after_loop
        return names

    def forget(self, name: str) -> None:
        self.lose({name})
        self.locals.pop(name, None)
        self.module_locals.pop(name, None)
        self.config_locals.pop(name, None)
        self.nones.discard(name)
        self.value_locals.pop(name, None)
        self.dtypes.pop(name, None)
        self.lists.discard(name)
        self.permuted.pop(name, None)
        self.drawn.pop(name, None)
        self.data.pop(name, None)
        self.largest_of.pop(name, None)

    def is_context(self, item: ast.withitem) -> bool:
        """torch.no_grad() and the like, which don't affect shapes."""
        c = item.context_expr
        q = self.qualname(c.func) if isinstance(c, ast.Call) else None
        return item.optional_vars is None and (q in DECORATORS or q in CONTEXTS)

    def is_mode_call(self, e: ast.expr) -> bool:
        """model.eval() or model.train(), as a statement. The model's methods
        are checked whether it's training or not, but in one of its own that
        reads self.training, the flag would no longer be what it was."""
        if not (isinstance(e, ast.Call) and isinstance(e.func, ast.Attribute)):
            return False
        inst = self.instance(e.func.value) if e.func.attr in SAME_MODULE else None
        if inst is None or f"{inst.cls.name}.{e.func.attr}" in self.functions:
            return False
        if isinstance(e.func.value, ast.Name) and e.func.value.id == self.self_name:
            raise FrontendError(f"`{ast.unparse(e)}` isn't supported in the module's own method", e)
        if e.func.attr in ("eval", "train"):
            for a in [*e.args, *(k.value for k in e.keywords)]:
                self.condition(a)
        return True

    def formatted(self, e: ast.expr) -> list[ast.expr] | None:
        """What "{} of {}".format(i, n) puts in the string, if e is that."""
        if not (isinstance(e, ast.Call) and isinstance(e.func, ast.Attribute)):
            return None
        if e.func.attr != "format" or any(isinstance(a, ast.Starred) for a in e.args):
            return None
        if any(k.arg is None for k in e.keywords):
            return None
        if self.value_kind(e.func.value) != training.STRING:
            return None
        return [*e.args, *(k.value for k in e.keywords)]

    def is_print(self, e: ast.expr) -> bool:
        return isinstance(e, ast.Call) and self.is_builtin(e.func, "print")

    def is_builtin(self, f: ast.expr, name: str) -> bool:
        """Whether f names the builtin name, not a local or a user function."""
        return (
            isinstance(f, ast.Name)
            and f.id == name
            and not self.is_local(name)
            and name not in self.functions
            and name not in self.unannotated
            and name not in self.aliases
        )

    def printed(self, e: ast.Call) -> list[Json]:
        """The terms for what print(...) prints, other than strings: the
        values in an f-string, and other arguments."""
        if any(isinstance(a, ast.Starred) for a in e.args):
            raise FrontendError("`print(*args)` isn't supported", e)
        for k in e.keywords:
            if not isinstance(k.value, ast.Constant):
                raise FrontendError(f"`print`'s keyword `{k.arg}` isn't supported", k.value)
        out = []
        for a in e.args:
            values = [a]
            if isinstance(a, ast.JoinedStr):
                values = [v.value for v in a.values if isinstance(v, ast.FormattedValue)]
            elif self.formatted(a) is not None:
                values = self.formatted(a)
            values = [v for v in values if self.value_kind(v) is None]
            out += [self.term(v) for v in values if self.instance(v) is None]
        return out

    def loop(self, s: ast.For, kept: list[str], replaced: list[str]) -> Looped:
        """for layer in self.layers:, over an nn.ModuleList, or for i in
        range(n):, or for i, layer in enumerate(self.layers):. The body is
        translated once, with layer as the list's instance, and each local it
        reassigns must keep its shape: that's the loop's invariant, so one
        check covers any number of iterations. In a loop over a range, it may
        also grow by the same amount in each.

        If names are kept or replaced, it's a loop over all iterations but the
        last, and comes with what binds the variables of that one."""
        over, targets = self.progress(s.iter), [s.target]
        if isinstance(over, ast.Call) and self.is_builtin(over.func, "enumerate"):
            if not (isinstance(s.target, ast.Tuple) and len(s.target.elts) == 2):
                raise FrontendError("`enumerate` gives pairs, e.g. `for i, x in enumerate(xs)`", s)
            if len(over.args) != 1 or over.keywords:
                raise FrontendError("`enumerate` with a start isn't supported", over)
            over, targets = over.args[0], s.target.elts
        over, counted = self.progress(over), len(targets) == 2
        stepped = self.stepped(over, counted)
        bounds = self.range_bounds(over) if stepped is None else (ir.Lit(0), stepped.count)
        loaded = None if bounds else self.dataset(over)
        if loaded is not None:
            if loaded.size is None:
                raise FrontendError("a loop over a dataset is only supported with a DataLoader", s)
            if isinstance(targets[-1], ast.Name) and not loaded.alone:
                parts = unpacked(s, targets[-1].id, len(loaded.arrays))
                if parts is None:
                    raise FrontendError("each batch is a list of arrays, not an array", s)
                targets, s = [*targets[:-1], parts[0]], copy.copy(s)
                s.body = parts[1]
            batch = targets[-1:]
            targets = targets[:-1] + (batch if loaded.alone else batch[0].elts)
            bounds = (ir.Lit(0), self.data_length(loaded, over))
        arrays = self.list_local(over)  # for x in xs, over a list of arrays
        drawn = self.drawn_from(over)  # for i in torch.randint(n, (k,))
        if drawn is not None:
            over, arrays = over.func.value if isinstance(over, ast.Call) else over, None
            arrays = ir.Var(self.locals[over.id])
        items = None if bounds or arrays else self.list_instance(over)
        if items is None and bounds is None and arrays is None:
            raise FrontendError(
                "`for` is only supported over a range, over an nn.ModuleList attribute, "
                "e.g. `for layer in self.layers:`, or over a list of arrays made here: "
                f"`{self.text(s)}`",
                s,
            )
        if s.orelse:
            raise FrontendError("`for ... else` isn't supported", s)
        if not all(isinstance(t, ast.Name) for t in targets):
            raise FrontendError("the loop variable must be a name", s.target)
        # one that each iteration assigns before it reads it, and that nothing
        # reads later, may have any shape
        for name in assigned_names(s.body) & self.locals.keys() - self.lists:
            if not read_first(s.body, name):
                if name in replaced or not self.read_later(name):
                    self.forget(name)
        peeled = bool(kept or replaced)
        locals_before = dict(self.locals)
        modules_before = dict(self.module_locals)
        configs_before = dict(self.config_locals)
        # a None that the body replaces isn't one from the second iteration
        self.not_none |= self.nones & assigned_names(s.body)
        self.nones -= assigned_names(s.body)
        nones_before = set(self.nones)
        values_before = dict(self.value_locals)
        dtypes_before = dict(self.dtypes)
        lists_before = set(self.lists)
        assigned = assigned_names(s.body)
        if arrays is not None and over.id in assigned:
            raise FrontendError(f"the loop can't change `{over.id}`, which it goes over", s)
        modules = sorted(assigned & (modules_before.keys() | configs_before.keys()))
        if modules:
            raise FrontendError(f"the loop can't reassign the module `{modules[0]}`", s)
        target = targets[-1].id
        # an array the body reassigns may be of another type from the second iteration
        # unless every assignment gives the same kind, as in `mask = mask & (x > i)`
        self.dtypes = self.kept_dtypes(s, assigned)
        kept_kinds = assigned & self.dtypes.keys()
        self.drawn = {n: d for n, d in self.drawn.items() if n not in assigned}
        drawn_before = dict(self.drawn)
        self.data = {n: d for n, d in self.data.items() if n not in assigned}
        data_before = dict(self.data)
        self.largest_of = {n: t for n, t in self.largest_of.items() if n not in assigned}
        largest_before = dict(self.largest_of)
        # and an array may be as the last assignment to it in the body leaves it
        permuted_before = dict(self.permuted)
        last_values = {
            n.targets[0].id: n.value
            for x in s.body
            for n in ast.walk(x)
            if isinstance(n, ast.Assign) and isinstance(n.targets[0], ast.Name)
        }
        for name in sorted(last_values.keys() & self.locals.keys()):
            p = self.permutation(last_values[name])
            if p is not None:
                self.permuted[name] = p
        if items is not None and (items.indexed or counted or assigned & self.lists or peeled):
            bounds = items.bounds()
        if arrays is not None:
            length = self.stub_call(self.stubs.functions["builtins.len"], [("x", arrays)], {}, s)
            bounds = (ir.Lit(0), length)

        def enter() -> tuple[str, list[Json]]:
            """The name of an iteration's index, and what binds the loop's
            variables in it."""
            var = self.assign(target)
            if items is None and (arrays is None or drawn is not None):
                self.dtypes[target] = NUMBER
            if items is None and arrays is None and loaded is None and stepped is None:
                return var, []
            index = f"{var} (index)"
            first: list[Json] = []
            if items is not None:
                del self.locals[target]
                self.module_locals[target] = items.inst.mapped(lambda t: renamed(t, INDEX, index))
            elif arrays is not None:
                item = ir.Slice(arrays, [ir.IndexItem(ir.Var(index))])
                first = [ir.Let(var, item if drawn is None else drawn)]
            elif stepped is not None:
                first = [ir.Let(var, stepped.item(ir.Var(index)))]
            if counted:
                # enumerate counts from 0, whichever range numbers the modules
                count = ir.Var(index)
                if bounds[0] != ir.Lit(0):
                    args = [("i", count), ("start", bounds[0])]
                    count = self.stub_call(self.stubs.functions["operator.sub"], args, {}, s)
                first.append(ir.Let(self.assign(targets[0].id), count))
                self.dtypes[targets[0].id] = NUMBER
            if loaded is not None:
                first += self.batch(loaded, batch, over, ir.Var(index) if counted else None)
            for name, always in gathers.items():
                # a list of what's made of each batch, see gather.py
                if loaded is not None:
                    length = self.stubs.functions["builtins.len"]
                    rows, whole = (
                        self.stub_call(length, [("x", ir.Var(x))], {}, s)
                        for x in ("(the batch)", loaded.arrays[0])
                    )
                else:
                    rows, whole = stepped.rows(ir.Var(var)), stepped.whole
                size = f"(the rows of {name})"
                first.append(ir.Let(size, rows))
                self.gathered[name] = Gathered(ir.Var(size), whole if always else None)
            return index, first

        gathers = {}
        if (loaded is not None and not loaded.full) or (stepped is not None and stepped.rows):
            gathers = getattr(s, "gathers", {})
        last, setup, whole = None, [], bounds
        if peeled:
            # which one is last isn't known if there's a `break`
            any_one = any(map(breaks_loop, s.body))
            shown = f"the loop must run, for `{(kept or replaced)[0]}` to be known after it"
            outer, self.before = self.before, []
            if kept and self.skipped is not None:
                # sizes may not be known here, so only a loop that can't run is an error
                message = f"the loop never runs, so `{kept[0]}` isn't defined after it"
                runs = ir.Must(ir.Compare("Lt", *bounds), message)
                self.before.append(ir.At(s.lineno, self.text(s), runs))
            end = self.helper("loop_end" if any_one else "loop_last", shown, list(bounds), s)
            if any_one:
                ran = ir.Var(self.named("the others", end, s))
                ran = self.stub_call(self.stubs.functions["builtins.len"], [("x", ran)], {}, s)
                add, end = self.stubs.functions["operator.add"], ran
                if bounds[0] != ir.Lit(0):
                    end = self.stub_call(add, [("start", bounds[0]), ("ran", ran)], {}, s)
            end = ir.Var(self.named("the last iteration", end, s, NUMBER))
            setup, self.before = self.before, outer
            bounds = (bounds[0], end)
            locals_before[end[1]] = end[1]

            def last() -> list[Json]:
                index, first = enter()
                return [ir.At(s.lineno, self.text(s), x) for x in [ir.Let(index, end), *first]]

        var, first = enter()
        outer, self.jumps = self.jumps, []
        # the next iteration, and what follows the loop unless another one does
        self.following = [[s], *([] if peeled else self.following)]
        body, returned = self.block(s.body)
        jumps, self.jumps = self.jumps, outer
        body = first + body
        if any(isinstance(n, ast.Return) for x in s.body for n in ast.walk(x)):
            raise FrontendError("`return` inside a loop isn't supported", s)
        bound = {t.id for t in targets}
        carried = sorted(assigned & locals_before.keys() - bound)
        if returned:
            self.restore(jumps[-1][2] if jumps else self.state())
        for node, names, state in jumps:
            for name in carried:
                if name not in state.locals:
                    raise Lost(name, node)
                names.append(state.locals[name])
        for name in carried:
            if name not in self.locals:
                raise Lost(name, s)
            if dtypes_before.get(name) == NUMBER != self.dtypes.get(name) and always_assigned(
                without_jumps(s.body) or [], name
            ):
                raise Replaced(name, s)
        pairs = [[locals_before[name], self.locals[name]] for name in carried]
        # afterwards, a local the body reassigns has its shape from before the
        # loop. one the body binds, and the loop variable, may be unbound or
        # hold anything, so they're dropped
        self.locals, self.module_locals, self.nones = locals_before, modules_before, nones_before
        self.config_locals, self.value_locals = configs_before, values_before
        self.dtypes = {
            n: k for n, k in dtypes_before.items() if n not in assigned or n in kept_kinds
        }
        for _, _, state in jumps:
            permuted_before.update(state.permuted)
        self.permuted = {
            n: p for n, p in {**permuted_before, **self.permuted}.items() if n in self.locals
        }
        self.lists, self.drawn, self.data = lists_before, drawn_before, data_before
        self.largest_of = largest_before
        for name in (assigned | bound) - set(carried):
            self.locals.pop(name, None)
            self.module_locals.pop(name, None)
            self.nones.discard(name)
            self.value_locals.pop(name, None)
            self.lists.discard(name)
            self.after_loop.add(name)
        if bounds is not None:
            return Looped(ir.For(var, *bounds, pairs, body), whole, setup, last)
        return Looped(ir.Loop(pairs, body))

    def exits(self, s: ast.stmt) -> bool:
        """sys.exit(...) or exit(), which end the path like a `raise`."""
        if not (isinstance(s, ast.Expr) and isinstance(s.value, ast.Call)):
            return False
        f = s.value.func
        return self.qualname(f) in ("sys.exit", "os._exit") or any(
            self.is_builtin(f, name) for name in ("exit", "quit")
        )

    def read_later(self, name: str, loops_run: bool = False) -> bool:
        """Whether what a local is now may be read after this statement. With
        loops_run, not if a loop would first have to run zero times."""
        for block in self.following:
            jump = next((i for i, s in enumerate(block) if toplevel.leaves_loop(s)), len(block))
            use = first_use(block[: jump + 1], name, loops_run)
            if use is not None:
                return use
            if read_first(block[jump + 1 :], name):
                return True  # but if it's assigned there, the jump may skip that
        return False

    def lost_none(self, e: ast.Name) -> None:
        """An error if e was None before a loop that assigns it."""
        if e.id in self.not_none:
            raise FrontendError(
                f"`{e.id}` is None before the loop, and the loop gives it a value, so it "
                "isn't known which it is here",
                e,
            )

    def kept_after(self, s: ast.For) -> list[str]:
        """The locals that only the loop assigns, and that what follows it reads,
        like the loss of the last iteration, or the loop's variable: Python raises
        an error if there's none."""
        new = assigned_names(s.body) | assigned_names([ast.Expr(s.target)])
        new -= self.locals.keys() | self.module_locals.keys()
        new -= self.config_locals.keys() | self.value_locals.keys()
        return sorted(n for n in new if self.read_later(n, loops_run=True))

    def replaced(self, s: ast.For) -> list[str]:
        """The locals that each iteration gives a value which has nothing to do with
        the one before, and that what follows the loop reads."""
        body = without_jumps(s.body) or []
        known = assigned_names(s.body) & self.locals.keys() - self.lists
        return sorted(n for n in known if always_assigned(body, n) and self.read_later(n))

    def whole_loop(
        self, s: ast.For, kept: list[str], replaced: list[str]
    ) -> tuple[list[Json], bool]:
        """A loop's IR, and whether nothing runs after it. The last iteration is
        checked by itself, after the others, if what it leaves is read. The loop
        must run if that's in kept, and else what's replaced stays as it was."""
        body = without_jumps(s.body) if kept or replaced else None
        kept, replaced = (kept, replaced) if body is not None else ([], [])
        outer, self.before = self.before, []
        jumps, following, not_run = self.jumps, self.following, self.state()
        try:
            loop = self.loop(s, kept, replaced)
            node = ir.At(s.lineno, self.text(s), loop.node)
            if loop.last is None:
                return [*self.before, node], False
            self.terms, self.following = {}, following
            out = [*loop.setup, node, *loop.last()]
            self.branches += not kept
            try:
                inner, returned = self.block(body)
            finally:
                self.branches -= not kept
            out += inner
            if kept:
                return [*self.before, *out], returned
            names: list[str] = []
            if returned:
                self.restore(not_run)
                names = sorted(set(self.locals.values()))
            else:
                assigned = assigned_names([s])
                orelse: list[Json] = []
                names = self.join(assigned, (out, self.state()), (orelse, not_run))
            node = ir.Cond(ir.Compare("Lt", *loop.bounds), out, [] if returned else orelse, names)
            return [*self.before, ir.At(s.lineno, self.text(s), node)], False
        finally:
            self.before, self.jumps, self.following = outer, jumps, following

    def stepped(self, e: ast.expr, counted: bool) -> Stepped | None:
        """What range(a, b, step) gives, or range(n) if its ints are counted."""
        if not (isinstance(e, ast.Call) and self.is_builtin(e.func, "range")):
            return None
        if e.keywords or not (len(e.args) == 3 or counted and e.args):
            return None
        args = e.args if len(e.args) > 1 else [ast.copy_location(ast.Constant(0), e), *e.args]
        step = args[2] if len(args) == 3 else ast.copy_location(ast.Constant(1), e)
        down = isinstance(step, ast.UnaryOp) and isinstance(step.op, ast.USub)
        if is_zero(step):
            raise Mistake(f"a range can't have a step of 0: `{self.text(e)}`", e)
        # the range is made once, whatever the loop does to what it's made from
        terms = []
        for x, what in zip([*args[:2], step.operand if down else step], ("start", "stop", "step")):
            x = self.term(x)
            terms.append(x if x[0] == "Lit" else ir.Var(self.named(f"the {what}", x, e, NUMBER)))
        start, stop, by = terms
        span = [stop, start] if down else [start, stop]
        count = self.helper("range_count", "range", [*span, by], e)
        i, low, index = ir.Id("i"), ir.Id("start"), ir.Id("index")
        moved = ir.binop("Mul", ir.Id("step"), index)
        if down:
            facts = [
                ["Le", i, low],
                ["Lt", ir.Id("stop"), i],
                ["Eq", low, ir.binop("Add", i, moved)],
            ]
        else:
            facts = [
                ["Le", low, i],
                ["Lt", i, ir.Id("stop")],
                ["Eq", i, ir.binop("Add", low, moved)],
            ]
        name = "one of the ints of a range" + (" that goes down" if down else "")
        params = [[n, ir.IntType()] for n in ("start", "stop", "step", "index")]
        self.env[name] = [ir.signature(params, ["IntExpr", i], [], ["i"], facts)]

        def item(k: Json) -> Json:
            return ir.Call(name, [start, stop, by, k])

        def rows(i: Json) -> Json:
            return self.helper("range_rows", "range", [i, stop, by], e)

        if down or len(args) < 3:
            return Stepped(count, item)
        minus = self.stubs.functions["operator.sub"]
        whole = self.stub_call(minus, [("a", stop), ("b", start)], {}, e)
        return Stepped(count, item, rows, whole)

    def range_bounds(self, e: ast.expr) -> tuple[Json, Json] | None:
        """The terms for a and b in range(a, b), or 0 and n in range(n)."""
        if not (isinstance(e, ast.Call) and self.is_builtin(e.func, "range")):
            return None
        if e.keywords or not 1 <= len(e.args) <= 2:
            raise FrontendError(
                f"only `range(n)` and `range(a, b)` are supported: `{self.text(e)}`", e
            )
        terms = [self.term(a) for a in e.args]
        return (ir.Lit(0), terms[0]) if len(terms) == 1 else (terms[0], terms[1])

    def condition(self, test: ast.expr) -> bool | Json:
        """A conditional's test: its value, if it's known in each variant and
        case (see static_test), or else its IR. A comparison of ints is a fact
        its branches may use, and so is an int's truth."""
        if hasattr(test, "flag"):
            # args.eval: both branches are checked
            return ir.Truth(ir.Opaque(test.flag, test.flag, ir.Scalar()))
        if hasattr(test, "stopped"):
            return ir.Truth(ir.Scalar())  # whether a try was: see tries.py
        if isinstance(test, ast.UnaryOp) and isinstance(test.op, ast.Not):
            c = self.condition(test.operand)
            return (not c) if isinstance(c, bool) else ir.Not(c)
        if isinstance(test, ast.BoolOp):
            stop = isinstance(test.op, ast.Or)
            out = []
            for v in test.values:
                c = self.condition(v)
                if c is stop:
                    # what's after it isn't evaluated, and it decides the test
                    # unless an earlier operand does, the same way
                    if not out:
                        return stop
                    out.append(ir.Or([]) if not stop else ir.And([]))
                    break
                if not isinstance(c, bool):
                    out.append(c)
            if not out:
                return not stop
            return out[0] if len(out) == 1 else ir.Or(out) if stop else ir.And(out)
        try:
            return self.static_test(test, test, "a test")
        except NotStatic:
            pass
        value = self.test_field(test)
        if value is not None:
            # self.has_up = d_emb != 0
            return self.in_test_field(test, lambda: self.condition(value))
        c = self.int_condition(test)
        if c is not None:
            return c
        if isinstance(test, ast.Compare) and all(type(op) in COMPARISONS for op in test.ops):
            return self.compared(test)
        return ir.Truth(self.term(test))

    def compared(self, test: ast.Compare) -> Json:
        """The IR of a comparison, or a chain of them."""
        sides = [self.value_kind(x) for x in [test.left, *test.comparators]]
        if sides == [training.STRING] * 2:
            return ir.Truth(ir.Scalar())  # split == "train", which isn't known
        terms = [self.term(x) for x in [test.left, *test.comparators]]
        cs = []
        for op, a, b in zip(test.ops, terms, terms[1:]):
            if isinstance(op, (ast.Gt, ast.GtE)):
                a, b = b, a
            if isinstance(op, (ast.Lt, ast.Gt)):
                cs.append(ir.Compare("Lt", a, b))
            elif isinstance(op, (ast.LtE, ast.GtE)):
                cs.append(ir.Compare("Le", a, b))
            else:
                c = ir.Compare("Eq", a, b)
                cs.append(c if isinstance(op, ast.Eq) else ir.Not(c))
        return cs[0] if len(cs) == 1 else ir.And(cs)

    def int_condition(self, test: ast.expr) -> Json | None:
        """The IR of a test of self's instance dims: a comparison, or an int
        that's true unless it's 0. None if it isn't one."""
        if self.cls is None or not self.own or not self.cls.ints:
            return None
        allowed = (ast.Name, ast.Attribute, ast.Constant, ast.BinOp, ast.Compare)
        if not isinstance(test, allowed) or any(
            isinstance(n, ast.expr) and not isinstance(n, allowed) for n in ast.walk(test)
        ):
            return None
        if isinstance(test, ast.Compare):
            if len(test.ops) != 1 or type(test.ops[0]) not in COMPARISONS:
                return None
        elif isinstance(test, ast.Constant):
            return None
        try:
            if isinstance(test, ast.Compare):
                c = self.compared(test)
            else:
                if self.setting(test) is not None and self.is_none_setting(test):
                    return None
                c = ir.Not(ir.Compare("Eq", self.term(test), ir.Lit(0)))
        except FrontendError:
            return None
        return None if conditions.canonical(c, set(self.cls.ints)) is None else c

    def decided(self, test: ast.expr) -> bool | None:
        """Whether a test of self's instance dims holds in the case. One that
        the case doesn't have yet is added if it must be decided."""
        c = self.int_condition(test)
        if c is None:
            return self.decided_float(test)
        always = conditions.constant(c, set(self.cls.ints))
        if always is not None:
            return always
        key, base, holds = conditions.canonical(c, set(self.cls.ints))
        self.conditions[key] = base
        if key not in self.case:
            # what the case says, or the specialisation, may settle it
            value = conditions.implied(key, {**self.given.get(self.cls.name, {}), **self.case})
            if value is not None:
                return value == holds
            if not self.deciding:
                return None
        return self.flag(key) == holds

    def decided_float(self, test: ast.expr) -> bool | None:
        """decided, for a float that __init__ is given, compared with a number.
        It doesn't affect shapes, so the case isn't assumed to be possible."""
        if self.cls is None or not self.own or not self.cls.floats:
            return None
        written = self.of_parameters(test)
        found = None if written is None else conditions.of_test(written, set(), self.cls.floats)
        if found is None:
            return None
        key, _, holds = found
        if key not in self.case:
            given = self.given.get(self.cls.name, {})
            if key in given:
                return given[key] == holds
            if not self.deciding:
                return None
        return self.flag(key) == holds

    def of_parameters(self, test: ast.expr) -> ast.expr | None:
        """A comparison, where self.p is the float parameter of __init__ that
        it's assigned. None if it has something else."""
        if not isinstance(test, ast.Compare) or len(test.ops) != 1:
            return None
        sides = []
        for x in (test.left, test.comparators[0]):
            if isinstance(x, ast.Attribute):
                base = self.field_of(x)
                if base is None or not base.own:
                    return None
                x = base.cls.fields.get(x.attr)
                if not (isinstance(x, ast.Name) and x.id in base.cls.floats):
                    return None
            elif isinstance(x, ast.Name):
                if self.is_local(x.id) and not (self.in_init and self.locals.get(x.id) == x.id):
                    return None
            sides.append(x)
        return ast.copy_location(ast.Compare(sides[0], test.ops, [sides[1]]), test)

    def test_field(self, e: ast.expr) -> ast.expr | None:
        """For an attribute that __init__ sets to a test, like self.has_up =
        d_emb != 0, the test."""
        if not isinstance(e, ast.Attribute):
            return None
        base = self.field_of(e)
        if base is None or not base.own or (base.cls.name, e.attr) in self.test_fields:
            return None
        value = base.cls.fields[e.attr]
        if not isinstance(value, ast.expr):
            return None
        test = self.as_instance(base.cls, lambda: self.is_test(value), own=True)
        return value if test else None

    def is_test(self, e: ast.expr) -> bool:
        """Whether e is written as a test: a comparison, or not/and/or of some
        or of flags."""
        if isinstance(e, ast.UnaryOp):
            return isinstance(e.op, ast.Not)
        if isinstance(e, ast.BoolOp):
            # n or 4 is an int
            return any(self.is_test(v) or self.is_flag_expression(v) for v in e.values)
        return isinstance(e, ast.Compare)

    def in_test_field(self, e: ast.Attribute, f):
        base = self.field_of(e)
        key = (base.cls.name, e.attr)
        self.test_fields.add(key)
        try:
            return self.as_instance(base.cls, f, own=True)
        finally:
            self.test_fields.discard(key)

    def static_test(self, test: ast.expr, node: ast.AST, what: str) -> bool:
        """The value of a test that's known in each variant and case: on
        whether locals or attributes are None (x is None, x is not None), on a
        flag, and not/and/or of those."""
        if isinstance(test, ast.UnaryOp) and isinstance(test.op, ast.Not):
            return not self.static_test(test.operand, node, what)
        if isinstance(test, ast.BoolOp):
            # short-circuiting, so a later operand may be one that isn't known
            stop = isinstance(test.op, ast.Or)
            for v in test.values:
                if self.static_test(v, node, what) == stop:
                    return stop
            return not stop
        if (
            isinstance(test, ast.Compare)
            and len(test.ops) == 1
            and isinstance(test.ops[0], (ast.Is, ast.IsNot))
        ):
            left, right = test.left, test.comparators[0]
            if is_none(left):
                left, right = right, left
            if is_none(right) and self.setting(left) is not None:
                return self.is_none_setting(left) == isinstance(test.ops[0], ast.Is)
            if is_none(right) and isinstance(left, ast.Name):
                if not self.is_local(left.id):
                    self.lost_none(left)
                    raise FrontendError(f"`{left.id}` isn't a local variable", left)
                none = left.id in self.nones
                return none if isinstance(test.ops[0], ast.Is) else not none
            made = self.config_value(left.value) if isinstance(left, ast.Attribute) else None
            if is_none(right) and made is not None and made.made:
                none = made.cls.kinds.get(left.attr) == "None"
                return none if isinstance(test.ops[0], ast.Is) else not none
            if is_none(right) and isinstance(left, ast.Attribute) and self.field_of(left):
                none = self.static_none(left)
                return none if isinstance(test.ops[0], ast.Is) else not none
        value = self.flag_value(test)
        if value is not None:
            return value
        field = self.test_field(test)
        if field is not None:
            return self.in_test_field(test, lambda: self.static_test(field, node, what))
        if self.setting(test) is not None and self.is_none_setting(test):
            return False  # None
        value = self.decided(test)
        if value is not None:
            return value
        raise NotStatic(
            f"{what} isn't supported yet, except on whether variables are None "
            "(`x is None`, `x is not None`), on flags (a bool parameter of `__init__`, "
            "or an attribute it sets to one or to `hasattr(...)`), and on the ints that "
            f"`__init__` is given: `{self.text(node)}`",
            node,
        )

    # ---- flags ----

    def flag(self, key: str) -> bool:
        """A flag's value in the case translated. The first test of a flag
        makes the body be translated once for each value."""
        if key not in self.case:
            raise NeedFlag(key)
        return self.case[key]

    def names_flag(self, name: str) -> bool:
        """Whether name is a bool parameter of the __init__ of the class
        translated: in __init__ itself, or in the value of a field."""
        cls = self.cls
        if cls is None or name not in cls.flags:
            return False
        if self.in_init:
            return self.locals.get(name) == name  # __init__ can't reassign it
        return self.in_instance and not self.is_local(name)

    def is_flag_parameter(self, name: str) -> bool:
        """names_flag, for a flag whose value the case gives: one of self's."""
        if not self.names_flag(name):
            return False
        if self.in_instance and not self.own:
            raise FrontendError(
                f"`{name}` is a flag of another module; only the flags of `self` can be tested"
            )
        return True

    def field_of(self, e: ast.Attribute) -> Instance | None:
        """The instance whose field e is, if e is an attribute __init__ assigns
        (like self.bias), rather than a module, a declared attribute or a
        method."""
        base = self.instance(e.value)
        if base is None or not base.cls.user or e.attr not in base.cls.fields:
            return None
        if e.attr in base.cls.attrs:
            return None
        return base

    def flag_value(self, e: ast.expr) -> bool | None:
        """A flag's value in the case, or None if e isn't a flag: a bool
        parameter of __init__, or an attribute __init__ sets to a flag
        expression (see flag_expression)."""
        if isinstance(e, ast.Name) and self.is_flag_parameter(e.id):
            return self.flag(e.id)
        if not isinstance(e, ast.Attribute):
            return None
        cfg = self.config_flag(e)
        if cfg is not None and cfg.made:
            t = cfg.terms[e.attr]
            return bool(t[1]) if t[0] == "Lit" else None
        if cfg is not None:
            if not cfg.own:
                raise FrontendError(
                    f"`{ast.unparse(e)}` is a flag of another module; only the flags of `self` "
                    "can be tested",
                    e,
                )
            # in __init__ it's also an int that a run-time `if` can test, which
            # needn't double the cases
            if e.attr not in self.case and cfg.terms[e.attr] is not None and not self.deciding:
                return None
            return self.flag(e.attr)
        if self.is_training(e):
            return self.flag(TRAINING)
        constant = self.class_constant(e)
        if constant is not None:
            return constant.value if isinstance(constant.value, bool) else None
        base = self.field_of(e)
        if base is None:
            return None
        value = base.cls.fields[e.attr]
        if isinstance(value, Guarded):
            return None  # a flag is assigned once, at the top level
        if value is not None and not self.as_instance(
            base.cls, lambda: self.is_flag_expression(value), base.own
        ):
            return None
        value = self.field(base, e.attr, e)  # it must be assigned once
        if not base.own:
            raise FrontendError(
                f"`{ast.unparse(e)}` is a flag of another module; only the flags of `self` "
                "can be tested",
                e,
            )
        key = (base.cls.name, e.attr)
        if key in self.flag_fields:
            raise FrontendError(f"`self.{e.attr}` is defined in terms of itself", e)
        self.flag_fields.add(key)
        try:
            return self.as_instance(
                base.cls, lambda: self.flag_expression(value, f"self.{e.attr}"), own=True
            )
        finally:
            self.flag_fields.discard(key)

    def config_flag(self, e: ast.expr) -> Config | None:
        """The config whose bool field e is."""
        cfg = self.config_value(e.value) if isinstance(e, ast.Attribute) else None
        if cfg is None or self.cls is None or cfg.cls.kinds.get(e.attr) != "bool":
            return None
        return cfg

    def is_training(self, e: ast.Attribute) -> bool:
        """Whether e is nn.Module's training, of self: a flag, which train()
        and eval() set between calls."""
        if e.attr != "training":
            return False
        base = self.instance(e.value)
        if base is None or not base.cls.user or "training" in base.cls.fields:
            return False
        if "training" in base.cls.attrs:
            return False
        if not base.own or base.cls.module_dict:
            raise FrontendError(
                f"`{ast.unparse(e)}` is a flag of another module; only the flags of `self` "
                "can be tested",
                e,
            )
        return True

    def is_flag_expression(self, e: ast.expr) -> bool:
        """Whether e is a flag expression: True, False, a flag, hasattr(...),
        or not/and/or of those."""
        if isinstance(e, ast.Constant):
            return isinstance(e.value, bool)
        if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.Not):
            return self.is_flag_expression(e.operand)
        if isinstance(e, ast.BoolOp):
            return all(self.is_flag_expression(v) for v in e.values)
        if isinstance(e, ast.Name):
            return self.names_flag(e.id)
        if self.config_flag(e) is not None:
            return True
        if isinstance(e, ast.Attribute):
            base = self.field_of(e)
            value = None if base is None else base.cls.fields[e.attr]
            key = ("", "") if base is None else (base.cls.name, e.attr)
            if value is None or isinstance(value, Guarded) or key in self.flag_checks:
                return False
            self.flag_checks.add(key)
            try:
                return self.as_instance(base.cls, lambda: self.is_flag_expression(value), base.own)
            finally:
                self.flag_checks.discard(key)
        return self.is_hasattr(e)

    def is_hasattr(self, e: ast.expr) -> bool:
        """hasattr(x, "name"), whose value is only known when it runs."""
        return (
            isinstance(e, ast.Call)
            and isinstance(e.func, ast.Name)
            and e.func.id == "hasattr"
            and not self.is_local("hasattr")
            and len(e.args) == 2
            and not e.keywords
            and isinstance(e.args[1], ast.Constant)
            and isinstance(e.args[1].value, str)
        )

    def flag_expression(self, e: ast.expr, key: str) -> bool:
        """The value of a flag expression that's the value of the attribute
        key. It's decided by the flags it's made of, so self.use_bias = bias
        is the flag bias. hasattr(...) is a flag of its own: the attribute,
        if it's the whole expression."""
        if isinstance(e, ast.Constant) and isinstance(e.value, bool):
            return e.value
        if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.Not):
            return not self.flag_expression(e.operand, "")
        if isinstance(e, ast.BoolOp):
            stop = isinstance(e.op, ast.Or)
            for v in e.values:
                if self.flag_expression(v, "") == stop:
                    return stop
            return not stop
        if self.is_hasattr(e):
            return self.flag(key or self.text(e))
        deciding, self.deciding = self.deciding, True
        try:
            value = self.flag_value(e)
        finally:
            self.deciding = deciding
        if value is None:
            raise FrontendError(f"`{ast.unparse(e)}` isn't a flag", e)
        return value

    def static_none(self, e: ast.expr) -> bool:
        """Whether e is None, as far as the variant and case know: the literal
        None, a local that's None, a conditional expression that picks one of
        those, or an attribute whose value is one. Anything else isn't."""
        if is_none(e):
            return True
        if self.setting(e) is not None:
            return self.is_none_setting(e)
        if isinstance(e, ast.Name):
            return e.id in self.nones
        if isinstance(e, ast.IfExp):
            taken = self.condition(e.test)
            if not isinstance(taken, bool):
                return False
            return self.static_none(e.body if taken else e.orelse)
        if isinstance(e, ast.Attribute):
            cfg = self.config_value(e.value)
            if cfg is not None and cfg.made:
                return cfg.cls.kinds.get(e.attr) == "None"
            base = self.field_of(e)
            key = (e.attr, "" if base is None else base.cls.name)
            if base is None or key in self.none_fields:
                return False  # an attribute defined in terms of itself is reported elsewhere
            value = self.field_value(base, e.attr, e)
            if value is None:
                return False
            self.none_fields.add(key)
            try:
                return self.as_instance(base.cls, lambda: self.static_none(value), base.own)
            finally:
                self.none_fields.discard(key)
        return False

    # ---- asserts ----

    def never(self, test: ast.expr) -> bool:
        """Whether an assert of test fails in the case translated, so that what
        follows doesn't run. That a parameter isn't None isn't counted: for a
        caller that gives None it's better to say where that matters."""
        if isinstance(test, ast.BoolOp) and isinstance(test.op, ast.And):
            return any(self.never(v) for v in test.values)
        if isinstance(test, ast.Constant):
            return not test.value  # `assert False, "not written yet"` is like raise
        if any(isinstance(n, ast.Name) and n.id in self.nones for n in ast.walk(test)):
            return False
        try:
            return not self.static_test(test, test, "an assert")
        except NeedFlag:
            raise
        except (FrontendError, BindError):
            return False

    def assertion(self, s: ast.Assert) -> list[Json]:
        """An assert, which the rest of the body may assume: comparisons of
        ints with + - * //, and `a % b == 0`, written b * (a // b) == a. A call
        or attribute in one, like x.size(1), is evaluated first. Another
        test, like x.shape == (n, d), is stated if the checker knows what it
        says. A conjunct that can't be translated is dropped, which is sound.

        In __init__, a fact about the instance dims holds for every instance,
        so it's also an ensures of the constructor, part of the class
        invariant."""
        first: list[Json] = []  # what the tests evaluate, as a dataset's length
        lets: list[tuple[str, Json]] = []
        cs: list[Json] = []
        others: list[Json] = []
        conjuncts = (
            s.test.values
            if isinstance(s.test, ast.BoolOp) and isinstance(s.test.op, ast.And)
            else [s.test]
        )
        for test in conjuncts:
            mark = len(lets)
            outer, self.before = self.before, []
            try:
                cs += self.comparison(test, lambda e: self.assert_arith(e, lets))
                first += self.before
            except (Unstated, FrontendError, BindError):
                del lets[mark:]
                self.before = []
                try:
                    c = self.condition(test)
                except (FrontendError, BindError):
                    continue
                first += self.before
                if not isinstance(c, bool):
                    others.append(c)
            finally:
                self.before = outer
        text = self.text(s)
        out = first + [ir.At(s.lineno, text, ir.Let(x, t)) for x, t in lets]
        out += [ir.At(s.lineno, text, ir.Assume(c)) for c in cs]
        out += [ir.At(s.lineno, text, ir.Assert(c)) for c in others]
        if self.in_init and not self.branches:
            assert self.cls is not None
            self.sig["ensures"] += [c for c in cs if about_ints(c, self.cls.ints)]
        return out

    def asserted(self, stmts: list[ast.stmt]) -> list[Json]:
        """What a function asserts whenever it returns, about the dims and ints
        in its signature. The body proves these, and a call that contradicts one
        always fails."""
        ints: dict[str, Json] = {}  # what a name stands for
        arrays: dict[str, list[Json]] = {}
        names: set[str] = set()
        for name, ty in self.sig["params"]:
            if ty[0] == "Int":
                ints[name] = ir.Id(name)
                names.add(name)
            elif ty[0] == "Array":
                arrays[name] = ty[1]
                names |= ids(ty[1])
        own = {self.self_name, *self.config_locals}
        # the parameters that are tuples of ints
        sizes = {
            n: [ir.Id(x) for x in item_names(n, k)]
            for n, k in self.sizes.items()
            if k and set(item_names(n, k)) <= names
        }

        def dims(e: ast.expr) -> list[Json] | None:
            """x.shape or x.size(), of an array that was given."""
            if isinstance(e, ast.Call) and not e.args and not e.keywords and last(e.func) == "size":
                e = ast.Attribute(e.func.value, "shape") if isinstance(e.func, ast.Attribute) else e
            if isinstance(e, ast.Attribute) and e.attr == "shape" and isinstance(e.value, ast.Name):
                return arrays.get(e.value.id)
            return None

        def at_index(given: list[Json], i: ast.expr) -> Json:
            i = i.operand if (minus := isinstance(i, ast.UnaryOp)) else i
            if not isinstance(i, ast.Constant) or type(i.value) is not int:
                raise Unstated
            k = -i.value if minus else i.value
            before = given[: k + 1] if k >= 0 else given[k:]
            if not -len(given) <= k < len(given) or not all(x[0] in SINGLE for x in before):
                raise Unstated
            return given[k]

        def arith(e: ast.expr) -> Json:
            if isinstance(e, ast.Name):
                if e.id not in ints:
                    raise Unstated
                return ints[e.id]
            if isinstance(e, ast.Subscript) and (given := dims(e.value)) is not None:
                return at_index(given, e.slice)
            if isinstance(e, ast.Subscript) and isinstance(e.value, ast.Name):
                if e.value.id in sizes:
                    return at_index(sizes[e.value.id], e.slice)
            if isinstance(e, ast.Call) and len(e.args) == 1 and not e.keywords:
                if isinstance(e.func, ast.Attribute) and e.func.attr == "size":
                    if (given := dims(ast.Call(e.func, [], []))) is not None:
                        return at_index(given, e.args[0])
            if isinstance(e, (ast.Attribute, ast.Subscript)):
                root = e
                while isinstance(root, (ast.Attribute, ast.Subscript)):
                    root = root.value
                if isinstance(root, ast.Name) and root.id in own - rebound:
                    return self.entry(self.term(e), e)
            if isinstance(e, ast.BinOp) and type(e.op) in ARITH:
                return ir.binop(ARITH[type(e.op)], arith(e.left), arith(e.right))
            if isinstance(e, ast.Constant) and type(e.value) is int:
                return ir.Int(e.value)
            raise Unstated

        def attempt(e: ast.expr) -> Json | None:
            try:
                return arith(e)
            except (Unstated, FrontendError, BindError, NeedFlag):
                return None

        out: list[Json] = []
        rebound: set[str] = set()
        for s in stmts:
            if any(isinstance(n, ast.Return) for n in ast.walk(s)):
                break  # what follows may not run
            if isinstance(s, ast.Assert):
                both = isinstance(s.test, ast.BoolOp) and isinstance(s.test.op, ast.And)
                for test in s.test.values if both else [s.test]:
                    try:
                        cs = self.comparison(test, arith)
                    except (Unstated, FrontendError, BindError, NeedFlag):
                        continue
                    out += [c for c in cs if about_ints(c, names) and c not in out]
                continue
            new: dict[str, Json | None] = {}
            if isinstance(s, ast.Assign) and len(s.targets) == 1:
                target, value = s.targets[0], s.value
                if isinstance(target, ast.Name):
                    new[target.id] = attempt(value)
                elif isinstance(target, ast.Tuple) and all(
                    isinstance(x, ast.Name) for x in target.elts
                ):
                    values = dims(value) or []
                    if isinstance(value, ast.Name):
                        values = sizes.get(value.id, [])
                    if isinstance(value, ast.Tuple):
                        values = [attempt(x) for x in value.elts]
                    elif isinstance(value, ast.Attribute) and not values:
                        items = [ast.Constant(i) for i in range(len(target.elts))]
                        values = [attempt(ast.Subscript(value, i, ast.Load())) for i in items]
                    elif not all(x[0] in SINGLE for x in values):
                        values = []
                    if len(values) == len(target.elts):
                        new = {x.id: v for x, v in zip(target.elts, values)}
            for n in assigned_names([s]):
                rebound.add(n)
                ints.pop(n, None)
                arrays.pop(n, None)
                sizes.pop(n, None)
            ints.update({n: v for n, v in new.items() if v is not None and ids([v]) <= names})
        return out

    def comparison(self, test: ast.expr, arith: Callable[[ast.expr], Json]) -> list[Json]:
        if isinstance(test, ast.UnaryOp) and isinstance(test.op, ast.Not):
            test = negated(test.operand)
        if not isinstance(test, ast.Compare):
            raise Unstated
        a, b = test.left, test.comparators[0]
        for x in [test.left, *test.comparators]:
            if isinstance(x, (ast.Tuple, ast.List)) or last(x) == "shape":
                raise Unstated  # a shape, not an int
        if len(test.ops) == 1 and isinstance(test.ops[0], ast.Eq):
            # a % b == 0: b divides a
            mod = a if is_zero(b) else b if is_zero(a) else None
            if isinstance(mod, ast.BinOp) and isinstance(mod.op, ast.Mod):
                x = arith(mod.left)
                y = arith(mod.right)
                return [["Eq", ir.binop("Mul", y, ir.binop("Div", x, y)), x]]
        out = []
        left = arith(a)
        for op, right_e in zip(test.ops, test.comparators):
            right = arith(right_e)
            if isinstance(op, ast.Eq):
                out.append(["Eq", left, right])
            elif isinstance(op, ast.LtE):
                out.append(["Le", left, right])
            elif isinstance(op, ast.Lt):
                out.append(["Lt", left, right])
            elif isinstance(op, ast.GtE):
                out.append(["Le", right, left])
            elif isinstance(op, ast.Gt):
                out.append(["Lt", right, left])
            else:
                raise Unstated
            left = right
        return out

    def assert_arith(self, e: ast.expr, lets: list[tuple[str, Json]]) -> Json:
        """An int expression in an assert, over the body's int locals."""
        if isinstance(e, ast.BinOp) and type(e.op) in ARITH:
            return ir.binop(
                ARITH[type(e.op)], self.assert_arith(e.left, lets), self.assert_arith(e.right, lets)
            )
        if isinstance(e, ast.Constant) and isinstance(e.value, (bool, int)):
            return ir.Int(int(e.value))
        if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.USub):
            return ir.binop("Sub", ir.Int(0), self.assert_arith(e.operand, lets))
        if isinstance(e, ast.Name) and e.id in self.locals:
            return ir.Id(self.locals[e.id])
        if isinstance(e, ast.Call) and len(e.args) == 2 and not e.keywords:
            for name, op in (("min", "Min"), ("max", "Max")):
                if self.is_builtin(e.func, name):
                    return ir.binop(op, *(self.assert_arith(x, lets) for x in e.args))
        if isinstance(e, ast.Attribute):
            # config.n_head is an int parameter, and self.n_head may be one's
            # value, so the fact is about it
            t = self.term(e)
            try:
                return self.entry(t, e)
            except FrontendError:
                pass  # not arithmetic on ints
        if isinstance(e, (ast.Call, ast.Attribute, ast.Subscript)):
            # evaluated first, into a local that no Python name can clash with
            name = f"({ast.unparse(e)})"
            lets.append((name, self.term(e)))
            return ir.Id(name)
        raise Unstated

    def stmt(self, s: ast.stmt) -> Json | None:
        if isinstance(s, ast.Assign):
            target = s.targets[0] if len(s.targets) == 1 else None
            if isinstance(target, ast.Tuple) and all(isinstance(x, ast.Name) for x in target.elts):
                loaded = self.next_batch(s.value)
                if loaded is not None:
                    self.before += self.batch(loaded, [target], s.value)
                    return None
                split = self.random_split(s.value, len(target.elts))
                if split is not None:
                    for x, data in zip(target.elts, split):
                        self.assign(x.id)
                        del self.locals[x.id]
                        self.data[x.id] = data
                    return None
                t = self.term(s.value)
                p = self.permutation(s.value)
                k = self.dtype(s.value)
                largest = [self.largest(x) for x in items_of(s.value, len(target.elts))]
                names = [self.assign(x.id) for x in target.elts]
                for x, b in zip(target.elts, largest):
                    self.note_values(x.id, b, s)
                if self.gives_optional(t):
                    self.optional_locals |= set(names)
                if isinstance(k, Every):
                    self.dtypes.update((x.id, k[0]) for x in target.elts)
                elif isinstance(k, tuple) and len(k) == len(target.elts):
                    self.dtypes.update((x.id, i) for x, i in zip(target.elts, k))
                if p is not None:
                    self.permuted.update((x.id, p) for x in target.elts)
                return ir.Unpack(names, t)
            if isinstance(target, ast.Attribute) and self.instance(target.value) is not None:
                return self.set_attribute(target, s.value)
            if isinstance(target, ast.Subscript):
                return self.set_slice(target, s.value, s)
            if not isinstance(target, ast.Name):
                raise FrontendError(
                    "only assignments to a name, or unpacking into names, are supported", s
                )
            if self.is_new_config(s.value) and not self.in_init:
                cfg = self.config_made(s.value, target.id)
            else:
                cfg = None if self.in_init else self.config_value(s.value)
            if cfg is not None:
                self.assign(target.id)
                del self.locals[target.id]
                self.config_locals[target.id] = cfg
                return None
            data = None if self.is_made_dataset(s.value) else self.dataset(s.value)
            if data is not None:
                self.assign(target.id)
                del self.locals[target.id]
                self.data[target.id] = data
                return None
            inst = self.module_value(s.value, target.id)
            if inst is not None:
                self.assign(target.id)
                del self.locals[target.id]
                self.module_locals[target.id] = inst
                return None
            kind = self.value_kind(s.value)
            if kind is not None:
                # device = idx.device: not a shape, so it's only bound
                if kind == training.PARAMETERS:
                    self.parameters("a list", s.value)
                elif kind == training.STRING and isinstance(s.value, ast.Call):
                    for x in self.formatted(s.value) or ():
                        self.option(x)
                elif isinstance(s.value, ast.Call):
                    self.training_made(s.value)
                elif isinstance(s.value, ast.JoinedStr):
                    self.option(s.value)
                self.assign(target.id)
                del self.locals[target.id]
                self.value_locals[target.id] = kind
                return None
            if target.id in self.growing and isinstance(s.value, ast.List):
                t = ir.List([self.term(x) for x in s.value.elts])
                name = self.assign(target.id)
                self.lists.add(target.id)
                return ir.Let(name, t)
            t = self.term(s.value)
            k = self.dtype(s.value)
            p = self.permutation(s.value)
            drawn = self.draws(target.id, s.value)
            largest = self.largest(s.value)
            name = self.assign(target.id)
            self.note_values(target.id, largest, s)
            if self.may_be_none(t):
                self.optional_locals.add(name)
            if p is not None:
                self.permuted[target.id] = p
            if drawn is not None:
                self.drawn[target.id] = drawn
            self.dtypes[target.id] = k
            return ir.Let(name, t)
        if isinstance(s, ast.AnnAssign):
            if (
                isinstance(s.target, ast.Attribute)
                and self.instance(s.target.value) is not None
                and s.value is not None
            ):
                return self.set_attribute(s.target, s.value)
            if not isinstance(s.target, ast.Name) or s.value is None:
                raise FrontendError("only annotated assignments `x: T = ...` are supported", s)
            inner = optional_inner(s.annotation)
            if self.stubs.kind(inner or s.annotation) is not None:
                return self.stmt(ast.copy_location(ast.Assign([s.target], s.value), s))
            typ, _ = typ_of(inner or s.annotation, self.scope, True, s.target.id)
            t = self.term(s.value)
            p = self.permutation(s.value)
            k, declared = self.dtype(s.value), of_annotation(s.annotation)
            if clash(k, declared):
                raise FrontendError(
                    f"`{ast.unparse(s.value)}` is an array of {k}, not of {declared}", s
                )
            if inner is not None and self.may_be_none(t):
                raise FrontendError(
                    f"`{s.target.id}` may be None here, which can't be annotated: `{self.text(s)}`",
                    s,
                )
            largest = self.largest(s.value)
            name = self.assign(s.target.id)
            self.note_values(s.target.id, largest, s)
            self.dtypes[s.target.id] = declared or k
            if p is not None:
                self.permuted[s.target.id] = p
            return ir.LetAnnot(name, typ, t)
        if isinstance(s, ast.Expr) and self.in_init and self.self_name is not None:
            appended = append_to(s.value, self.self_name)
            if appended is not None and appended[0] in self.cls.appended:
                name, call = appended
                if not (isinstance(call, ast.Call) and self.class_named(call.func) is not None):
                    raise FrontendError("only a new module, `Module(...)`, can be appended", s)
                return ir.Let(f"({self.self_name}.{name})", self.built(call, module=True))
        if isinstance(s, ast.Expr) and self.cls is not None and self.self_name is not None:
            buffer = buffer_of(s.value, self.self_name)
            if buffer is not None and not self.is_local(self.self_name):
                # like self.name = value
                name, value = buffer
                target = ast.Attribute(ast.Name(self.self_name, ast.Load()), name, ast.Store())
                return self.set_attribute(ast.copy_location(target, s), value)
        grown = appended_to(s)
        if grown is not None and self.is_local(grown[0].id):
            xs, items = grown
            if xs.id not in self.lists:
                raise FrontendError(
                    f"only a list that this function makes can be appended to, e.g. `{xs.id} = []`",
                    s,
                )
            t = ir.Var(self.locals[xs.id])
            for x in items:
                item = self.term(x)
                if xs.id in self.gathered:
                    self.gathered_lines.add(s.lineno)
                    size = self.gathered[xs.id].size
                    item = self.helper("gathered", self.text(s.value.func), [item, size], s)
                t = ir.Append(t, item)
            self.appended(xs, items)
            return ir.Let(self.locals[xs.id], t)
        if isinstance(s, ast.AugAssign):
            return self.augmented(s)
        if isinstance(s, ast.Expr) and (self.training_step(s.value) or self.saves(s.value)):
            return None
        if isinstance(s, ast.Expr) and isinstance(s.value, ast.Call):
            # called for what it does. nothing a call can do changes the shape
            # of an array that the caller has: see in_place
            return ir.Let(f"({self.text(s)})", self.term(s.value))
        operators = (ast.Subscript, ast.BinOp, ast.UnaryOp, ast.Attribute)
        if isinstance(s, ast.Expr) and isinstance(s.value, operators):
            return ir.Let(f"({self.text(s)})", self.term(s.value))  # it may still fail
        if isinstance(s, ast.Return) and self.making is not None:
            value = s.value
            made = self.made(value) if isinstance(value, ast.Call) else None
            if made is None or self.class_named(made.func) is not self.making:
                name = self.making.name.rpartition(".")[2]
                raise FrontendError(f"this must return a new module, `{name}(...)`", s)
            t = self.built(value, module=True)
            if self.making.name == SEQUENTIAL:
                # its modules are each made, and the caller keeps track of it
                assert self.before is not None
                self.before.append(ir.At(s.lineno, self.text(s), ir.Let("(returned)", t)))
                t = ir.Tuple([])
            return ir.Return(t)
        if isinstance(s, ast.Return):
            ret = self.sig["ret"]
            if (
                s.value is None
                or is_none(s.value)
                or (ret[0] == "Optional" and self.static_none(s.value))
            ):
                # None, which an Optional return type allows too
                if not (self.returns_none or ret[0] == "Optional"):
                    raise FrontendError("a checked function must return a value", s)
                return self.gives(ir.Tuple([]))
            if (
                isinstance(s.value, ast.Tuple)
                and ret[0] == "Tuple"
                and len(ret[1]) == len(s.value.elts)
                and not any(isinstance(x, ast.Starred) for x in s.value.elts)
            ):
                # an item that's None where the return type is Optional, like
                # the loss without targets
                items = [
                    ir.Tuple([]) if t[0] == "Optional" and self.static_none(x) else self.term(x)
                    for x, t in zip(s.value.elts, ret[1])
                ]
                return self.gives(ir.Tuple(items))
            return self.gives(self.term(s.value))
        kind = {
            ast.If: "`if`", ast.For: "`for`", ast.While: "`while`", ast.With: "`with`",
            ast.Try: "`try`", ast.FunctionDef: "a nested function",
            ast.Expr: "an expression statement", ast.Break: "`break`",
            ast.Continue: "`continue`",
        }.get(type(s), "this statement")  # fmt: skip
        why = f": {s.why} isn't supported yet" if hasattr(s, "why") else " isn't supported yet"
        raise FrontendError(f"{kind}{why}: `{self.text(s)}`", s)

    def augmented(self, s: ast.AugAssign) -> Json | None:
        """x += v. An int is reassigned, but an array is written in place, so
        x + v must have its shape."""
        x = copy.copy(s.target)
        x.ctx = ast.Load()
        value = ast.copy_location(ast.BinOp(x, s.op, s.value), s)
        if isinstance(s.target, ast.Subscript):
            return self.set_slice(s.target, value, s)
        if isinstance(s.target, ast.Attribute):
            if self.in_init or self.instance(s.target.value) is None:
                raise FrontendError(
                    f"`{ast.unparse(s.target)}` must be assigned once in `__init__`", s
                )
            return self.set_attribute(s.target, value)
        old = self.term(x)
        self.check_writable(x, s)
        t = self.in_place(old, value, s)
        k = self.dtype(value)
        # an array keeps its layout, and an int has none
        p = self.permuted.get(s.target.id)
        name = self.assign(s.target.id)
        if p is not None:
            self.permuted[s.target.id] = p
        self.dtypes[s.target.id] = k
        return ir.Let(name, t)

    def list_local(self, e: ast.AST) -> Json | None:
        """The arrays of a local that's a list, stacked, or None if e isn't
        one. A list has no other use: a second name for it, like a call's
        parameter, would miss what's appended later."""
        if isinstance(e, ast.Name) and e.id in self.lists and e.id in self.locals:
            return ir.Stacked(ir.Var(self.locals[e.id]))
        return None

    def permutation(self, e: ast.AST) -> Permuted | None:
        """Why e may not be contiguous, if what the body does says so. An
        array from elsewhere, like a parameter, is taken to be contiguous, and
        a slice too: x[:, :n].view(b, n, h, d) is fine."""
        if isinstance(e, ast.Name):
            return self.permuted.get(e.id) if e.id in self.locals else None
        if isinstance(e, ast.Subscript):
            return self.permutation(e.value)
        if isinstance(e, ast.UnaryOp):
            return self.new_layout([e.operand])
        if isinstance(e, ast.IfExp):
            return self.permutation(e.body) or self.permutation(e.orelse)
        if isinstance(e, ast.BinOp) and not isinstance(e.op, ast.MatMult):
            return self.new_layout([e.left, e.right])
        if isinstance(e, ast.Compare):
            return self.new_layout([e.left, *e.comparators])
        if isinstance(e, ast.Attribute):
            if e.attr in PERMUTES and self.instance(e.value) is None:
                return Permuted(self.text(e), False)
            if e.attr == "data" and self.instance(e.value) is None:
                return self.permutation(e.value)
            return None
        if not isinstance(e, ast.Call):
            return None
        f, args = e.func, [*e.args, *(k.value for k in e.keywords)]
        inst = self.instance(f)
        if inst is not None:
            # self.dropout(x)
            alike = inst.keeps_layout()
            return self.new_layout(args) if alike else None
        q = self.qualname(f)
        if q is None:
            if not isinstance(f, ast.Attribute) or self.instance(f.value) is not None:
                return None
            args = [f.value, *args]
        elif q in patterns.FUNCTIONS:
            pattern = next((a.value for a in args if isinstance(a, ast.Constant)), None)
            if q.endswith(".rearrange") and patterns.only_permutes(pattern):
                return Permuted(self.text(e), False)
            return None
        elif not q.startswith("torch."):
            return None
        name = f.attr if isinstance(f, ast.Attribute) else q.split(".")[-1]
        if name.endswith("_"):
            return self.permutation(args[0]) if args else None
        if name in PERMUTES:
            return Permuted(self.text(e), name == "expand")
        if name in SAME_MEMORY:
            return self.permutation(args[0]) if args else None
        return self.new_layout(args) if name in SAME_LAYOUT else None

    def new_layout(self, args: list[ast.expr]) -> Permuted | None:
        """The layout of a new array computed from args entry by entry: that
        of one that's permuted. An expanded one gets memory of its own."""
        ps = [self.permutation(a) for a in args]
        return next((p for p in ps if p is not None and not p.expanded), None)

    def check_writable(self, x: ast.expr, e: ast.AST) -> None:
        p = self.permutation(x)
        if p is not None and p.expanded:
            raise FrontendError(
                f"`{ast.unparse(x)}` can't be written in place: `{p.why}` repeats the same "
                "memory. Use `.clone()` first",
                e,
            )

    def in_place(self, old: Json, new: Arg, e: ast.AST) -> Json:
        """An operation that writes new into old, whose shape can't change."""
        callee = self.stubs.functions["operator.inplace"]
        return self.stub_call(callee, [("old", old), new], {}, e)

    def assign(self, name: str) -> str:
        self.nones.discard(name)
        self.dtypes.pop(name, None)
        self.lists.discard(name)
        self.gathered.pop(name, None)
        self.lose({name})
        self.permuted.pop(name, None)
        self.drawn.pop(name, None)
        self.data.pop(name, None)
        self.largest_of.pop(name, None)
        self.value_locals.pop(name, None)
        self.after_loop.discard(name)
        self.one_branch.discard(name)
        self.module_locals.pop(name, None)
        self.config_locals.pop(name, None)
        if self.in_init and self.cls is not None and name in self.locals:
            if name in self.cls.flags and self.locals[name] == name:
                raise FrontendError(
                    f"`__init__` can't reassign `{name}`: it's a flag, which its attributes "
                    "may depend on"
                )
        # the IR name of an instance dim or a config's field is taken
        ir_name = name
        while ir_name in self.reserved:
            ir_name += "'"
        self.locals[name] = ir_name
        return ir_name

    def set_attribute(self, target: ast.Attribute, value: ast.expr) -> Json | None:
        """self.f = value, in __init__. A module attribute is built by
        calling its constructor, and later uses of self.f resolve through
        this assignment (see field_instance)."""
        inst = self.instance(target.value)
        assert inst is not None
        if not self.in_init:
            return self.update_attribute(inst, target, value)
        if target.attr in inst.cls.attrs:
            # checked against the declaration, which is what reads of it give
            t = self.attribute_call(inst, target.attr, self.term(value))
            return ir.Let(ast.unparse(target), t)
        if not isinstance(target.value, ast.Name):
            raise FrontendError(
                f"assigning to an attribute of a module (`{ast.unparse(target)}`) is only "
                f"supported when `{inst.cls.name}` declares it, e.g. "
                f'`{target.attr}: Float[Tensor, "..."]`',
                target,
            )
        name = f"{target.value.id}.{target.attr}"
        if self.is_flag_expression(value):
            # a flag: its value is the case's wherever it's tested
            return None
        if self.is_test(value):
            self.condition(value)  # like a flag, but it may be an error
            return None
        if self.static_none(value):
            return ir.Let(name, ir.Tuple([]))
        if isinstance(value, ast.Name) and value.id in inst.cls.functions:
            return None  # what it takes and returns is checked where it's given
        cfg = self.config_value(value)
        if cfg is not None:
            # self.config = config: later reads go through the field
            t = ir.Tuple([self.config_field(cfg, n, value) for n in cfg.cls.passed])
            return ir.Let(name, t)
        if is_empty_list(value) and target.attr in inst.cls.appended:
            return None  # each append is checked where it is
        # later statements read self.f from the class's fields, not this name
        element = self.list_element(value)
        if element is not None and element.index is not None:
            # one constructor call checks them all, for any index
            bounds = self.range_bounds(element.over)
            before = self.state()
            self.locals[element.index] = INDEX
            call = self.built(element.call, module=True)
            self.restore(before)
            every = ir.For(INDEX, *bounds, [], [ir.Let(name, call)])
            if self.before is None or not self.asserts(element.call):
                return every
            # and the first one again, if there's one, so that what the
            # constructor asserts of it is known to hold afterwards
            self.before.append(ir.At(value.lineno, self.text(value), every))
            first = f"{name}[0]"
            one = [ir.Let(first, bounds[0]), ir.Let(name, renamed(call, INDEX, first))]
            return ir.Cond(ir.Compare("Lt", *bounds), one, [], [])
        return ir.Let(name, self.built(value, module=False))

    def update_attribute(self, inst: Instance, target: ast.Attribute, value: ast.expr) -> Json:
        """self.f = value, in a method. Every method reads the shape __init__
        gave self.f, so the new value must have it too."""
        name = ast.unparse(target)
        if not inst.own or not isinstance(target.value, ast.Name):
            raise FrontendError(
                f"`{name}` can only be assigned by the module it belongs to", target
            )
        if target.attr not in inst.cls.attrs and target.attr not in inst.cls.fields:
            raise FrontendError(
                f"`{name}` must be assigned in `__init__` too, for the other methods to know "
                "its shape",
                target,
            )
        read = ast.copy_location(ast.Attribute(target.value, target.attr, ast.Load()), target)
        if self.static_none(read):
            raise FrontendError(
                f"`{name}` is None in `__init__`, and an attribute can't change to an array yet",
                target,
            )
        if self.flag_value(read) is not None:
            raise FrontendError(f"`{name}` is a flag, which only `__init__` can assign", target)
        if self.static_none(value):
            raise FrontendError(
                f"`{name}` can't be None, since `__init__` assigns an array", target
            )
        # an error if it's a module or a config, like any other read
        old = self.term(read)
        callee = self.stubs.functions["operator.setattr"]
        t = self.stub_call(callee, [("old", old), value], {}, target)
        return ir.Let(f"({name})", t)

    def asserts(self, call: ast.Call, seen: frozenset[str] = frozenset()) -> bool:
        """Whether the constructor called, or one that it calls, has an assert."""
        cls = self.class_named(call.func)
        f = None if cls is None else self.functions.get(cls.init)
        if f is None or cls.name in seen:
            return False
        for n in ast.walk(f.node):
            if isinstance(n, (ast.Assert, ast.Raise)):
                return True
            if isinstance(n, ast.Call) and self.asserts(n, seen | {cls.name}):
                return True
        return False

    def maybe_built(self, call: ast.Call) -> Json:
        """built, for a module that may not be."""
        outer, self.before = self.before, None
        try:
            return self.built(call, module=True)
        finally:
            self.before = outer

    def built(self, value: ast.expr, module: bool) -> Json:
        """The value of an attribute __init__ assigns: a module's constructor
        call, or any other term unless it must be a module (an entry of an
        nn.ModuleDict)."""
        element = self.list_element(value)
        if element is not None:
            # the modules are all built alike, so checking one constructor
            # call checks them all, where there's one
            if element.index is not None:
                raise FrontendError(
                    "the loop variable can only be used in an nn.ModuleList that's an attribute "
                    "of its own",
                    value,
                )
            low, high = self.range_bounds(element.over)
            some = ir.Compare("Lt", low, high)
            call = self.maybe_built(element.call)
            if self.before is None:
                return ir.If(some, call, ir.Tuple([]))
            # as a statement, so that what the constructor asserts is known to
            # hold afterwards, if there's one
            built = ir.Cond(some, [ir.Let("(module)", call)], [], [])
            self.before.append(ir.At(value.lineno, self.text(value), built))
            return ir.Tuple([])
        entries = self.dict_entries(value) if isinstance(value, ast.Call) else None
        if entries is not None:
            # each entry is built, like an attribute of its own
            return ir.Tuple([self.built(v, module=True) for v in entries.values()])
        f = self.makes_module(value)
        if f is not None:
            self.made(value)  # an error if what it makes isn't known
            args, keywords = list(value.args), keywords_of(value)
            return self.user_call(f.node.name, f, [], args, keywords, value)
        cls = self.class_named(value.func) if isinstance(value, ast.Call) else None
        if cls is not None:
            return self.construct(cls, value)
        if module:
            raise FrontendError(
                f"an nn.ModuleDict's entries must be modules, e.g. `nn.Linear(...)`: "
                f"`{ast.unparse(value)}`",
                value,
            )
        return self.term(value)

    def text(self, node: ast.AST) -> str:
        if hasattr(node, "shown"):
            return node.shown  # it isn't where it says: see configs.moved
        src = ast.get_source_segment(self.source, node) or ast.unparse(node)
        lines = src.splitlines()
        first = " ".join(lines[0].split()) + (" ..." if len(lines) > 1 else "")
        # a statement of a loop that was unrolled, and which iteration it's in
        return f"{first} ({node.iteration})" if hasattr(node, "iteration") else first

    # ---- expressions ----

    def term(self, e: ast.expr) -> Json:
        # binding tries each overload, so an argument is translated once
        if id(e) not in self.terms:
            # e is kept too, so that no other node can get its id
            self.terms[id(e)] = (e, self.term_of(e))
        return self.terms[id(e)][1]

    def maybe_term(self, e: ast.expr) -> Json:
        """term, for an expression that may not be evaluated."""
        outer, self.before = self.before, None
        try:
            return self.term(e)
        finally:
            self.before = outer

    def term_of(self, e: ast.expr) -> Json:
        if hasattr(e, "missing"):
            raise Mistake(e.missing, e)
        if isinstance(e, ast.Name):
            if self.is_none_setting(e):
                raise FrontendError(f"`{e.id}` is None here", e)
            if self.list_local(e) is not None:
                raise FrontendError(
                    f"`{e.id}` is a list, which can only be appended to, indexed (`{e.id}[i]`), "
                    "looped over, stacked or concatenated, or passed to `len`",
                    e,
                )
            if e.id in self.locals:
                return ir.Var(self.locals[e.id])
            if e.id in self.nones:
                raise FrontendError(f"`{e.id}` is None here", e)
            if e.id in self.value_locals:
                raise FrontendError(self.value_error(e, self.value_locals[e.id]), e)
            if e.id in self.config_locals:
                raise FrontendError(
                    f"`{e.id}` is a config: only its fields can be used, or it can be passed on",
                    e,
                )
            if self.instance(e) is not None:
                raise FrontendError(
                    f"`{e.id}` can only be used for its attributes and methods here", e
                )
            if self.in_instance and e.id in self.cls.floats:
                return ir.Scalar()
            if self.in_instance:
                raise FrontendError(f"`{e.id}` isn't an int or float parameter of `__init__`", e)
            if e.id in self.one_branch:
                raise FrontendError(
                    f"`{e.id}` may not be known here: the branches of an `if` before it don't "
                    "both assign it a value, or assign it different kinds of value",
                    e,
                )
            if e.id in self.after_loop:
                raise FrontendError(
                    f"`{e.id}` is assigned in a loop's body, which may not run, so it isn't "
                    "known after the loop",
                    e,
                )
            self.lost_none(e)
            if e.id in self.functions or e.id in self.aliases or e.id in self.classes:
                raise FrontendError(f"`{e.id}` is used as a value; only calls are supported", e)
            if self.skipped is not None and e.id in self.unknown:
                raise FrontendError(f"`{e.id}` isn't known, from line {self.unknown[e.id]}", e)
            if self.undefined(e.id):
                raise Mistake(f"`{e.id}` isn't defined", e)
            raise FrontendError(
                f"`{e.id}` isn't a local variable (module-level values aren't supported)", e
            )
        if isinstance(e, ast.Constant):
            if isinstance(e.value, (bool, int)):
                return whole(e)
            if isinstance(e.value, float):
                return ir.Scalar()
            if e.value is None:
                raise FrontendError("`None` isn't supported here", e)
            raise FrontendError(f"unsupported constant `{ast.unparse(e)}`", e)
        if isinstance(e, ast.UnaryOp):
            if isinstance(e.op, ast.UAdd):
                return self.term(e.operand)
            if isinstance(e.op, ast.USub):
                if isinstance(e.operand, ast.Constant) and type(e.operand.value) is int:
                    return ir.Lit(-whole(e.operand)[1])
                if isinstance(e.operand, ast.Constant) and isinstance(e.operand.value, float):
                    return ir.Scalar()
                return self.operator("neg", [e.operand], e)
            if isinstance(e.op, ast.Invert):
                return self.operator("invert", [e.operand], e)
        if self.is_truth(e):
            test = self.condition(e)
            if isinstance(test, bool):
                return ir.Lit(int(test))
            return ir.If(test, ir.Lit(1), ir.Lit(0))
        if isinstance(e, ast.BinOp) and isinstance(e.op, ast.Add):
            parts = self.joined_shapes(e)
            if parts is not None:
                return self.shape_items(parts)
        if isinstance(e, ast.BinOp) and type(e.op) in OPERATORS:
            return self.operator(OPERATORS[type(e.op)], [e.left, e.right], e)
        if isinstance(e, ast.Compare) and len(e.ops) == 1 and type(e.ops[0]) in COMPARISONS:
            return self.operator(COMPARISONS[type(e.ops[0])], [e.left, e.comparators[0]], e)
        if isinstance(e, ast.Call):
            return self.call(e)
        if isinstance(e, ast.Attribute):
            part = self.part(e)
            return self.attribute(e) if part is None else self.term(part)
        if isinstance(e, ast.BoolOp) and isinstance(e.op, ast.Or) and len(e.values) == 2:
            # n or m, for a setting or a local that may be None
            a, b = e.values
            if self.static_none(a):
                return self.term(b)
            t = self.term(a)
            given = isinstance(a, ast.Name) and self.cls and a.id in self.cls.floats
            value = ir.Scalar() if given else t
            return ir.If(ir.Compare("Eq", t, ir.Lit(0)), self.maybe_term(b), value)
        if isinstance(e, ast.IfExp):
            test = self.condition(e.test)
            if isinstance(test, bool):
                return self.term(e.body if test else e.orelse)
            return ir.If(test, self.maybe_term(e.body), self.maybe_term(e.orelse))
        if isinstance(e, (ast.Tuple, ast.List)):
            if any(isinstance(x, ast.Starred) for x in e.elts):
                return self.shape_items(e.elts)  # (*x.shape[:-1], n) is a shape
            return ir.Tuple([self.term(x) for x in e.elts])
        if isinstance(e, ast.Subscript):
            item = self.dataset_item(e)
            if item is not None:
                return item
            return self.subscript(e)
        if isinstance(e, (ast.ListComp, ast.GeneratorExp)):
            return self.comprehension(e)
        raise FrontendError(f"unsupported expression `{ast.unparse(e)}`", e)

    def is_truth(self, e: ast.expr) -> bool:
        """Whether e is written to be True or False: `not x`, or and/or of some."""
        if isinstance(e, ast.UnaryOp):
            return isinstance(e.op, ast.Not)
        if isinstance(e, ast.BoolOp):
            return all(
                self.is_truth(v)
                or (isinstance(v, ast.Constant) and isinstance(v.value, bool))
                or self.is_available(v)
                for v in e.values
            )
        return False

    def is_available(self, e: ast.expr) -> bool:
        """torch.cuda.is_available() and the like."""
        q = self.qualname(e.func) if isinstance(e, ast.Call) else None
        return q is not None and q.startswith("torch.") and q.endswith(".is_available")

    def joined_shapes(self, e: ast.expr) -> list[ast.expr] | None:
        """The items of x.shape[:-1] + (n, d), if it's one. Each part must be known to
        be a shape, or a tuple that's written out."""
        if isinstance(e, ast.BinOp) and isinstance(e.op, ast.Add):
            a, b = self.joined_shapes(e.left), self.joined_shapes(e.right)
            return None if a is None or b is None else a + b
        if isinstance(e, ast.Tuple):
            return e.elts
        k = self.dtype(e)
        if not isinstance(k, tuple) or any(x != NUMBER for x in k):
            return None
        return [ast.copy_location(ast.Starred(e, ast.Load()), e)]

    def shape_items(self, items: list[ast.expr]) -> Json:
        """Ints used as a shape, e.g. (n, d) or (*x.shape[:-1], d)."""
        return ir.Shape(
            [
                ir.Splat(self.term(x.value)) if isinstance(x, ast.Starred) else self.term(x)
                for x in items
            ]
        )

    def comprehension(self, e: ast.ListComp | ast.GeneratorExp) -> Json:
        """[f(i, d) for i, d in enumerate(x.shape)], or [f(d) for d in
        x.shape], whose items the checker evaluates one at a time."""
        gen = e.generators[0]
        if len(e.generators) != 1 or gen.ifs or gen.is_async:
            raise FrontendError(
                f"only a comprehension with one `for` and no `if` is supported: `{self.text(e)}`", e
            )
        targets, source = [gen.target], gen.iter
        if isinstance(source, ast.Call) and self.is_builtin(source.func, "enumerate"):
            if not (isinstance(gen.target, ast.Tuple) and len(gen.target.elts) == 2):
                raise FrontendError("`enumerate` gives pairs, e.g. `for i, d in enumerate(s)`", gen)
            if len(source.args) != 1 or source.keywords:
                raise FrontendError("`enumerate` with a start isn't supported", source)
            targets, source = gen.target.elts, source.args[0]
        if not all(isinstance(t, ast.Name) for t in targets):
            raise FrontendError("a comprehension's variables must be names", gen.target)
        over = self.term(source)
        saved = (dict(self.locals), set(self.nones), dict(self.dtypes))
        masks, statement = self.masks, self.statement
        self.lose({t.id for t in targets})
        self.statement = None  # a mask that's made for each item isn't one
        names = [f"{t.id} (item)" for t in targets]
        for t, name in zip(targets, names):
            self.nones.discard(t.id)
            self.dtypes.pop(t.id, None)
            self.locals[t.id] = name
        try:
            item = self.term(e.elt)
        finally:
            self.locals, self.nones, self.dtypes = saved
            self.masks, self.statement = masks, statement
        return ir.Each(names[0] if len(names) == 2 else None, names[-1], over, item)

    def subscript(self, e: ast.Subscript) -> Json:
        """x[a:b:c, i, [j], ...]: each item indexes one of x's leading dims. A
        slice has Python's rules for negative and out-of-range bounds (see
        slice_dim in the checker), an int drops the dim, and a list of ints
        keeps it with as many entries. An int or a list must be in range. An
        array of ints or bools has its own rules (see place_indexed there),
        and which it is must be known (see dtypes.py). None
        is a new dim, and ... is the dims that no item takes. x may also be a
        shape, as in x.shape[:-1]."""
        rate = training.learning_rate(e)
        if rate is not None and self.value_kind(rate[0]) == rate[1]:
            return ir.Scalar()
        items = e.slice.elts if isinstance(e.slice, ast.Tuple) else [e.slice]
        out = []
        for item in items:
            if isinstance(item, ast.Call) and self.is_builtin(item.func, "slice"):
                # x[slice(a, b)] is x[a:b]
                if item.keywords or not 1 <= len(item.args) <= 3:
                    raise FrontendError("`slice` takes one to three ints", item)
                parts = [None, *item.args] if len(item.args) == 1 else item.args
                item = ast.copy_location(ast.Slice(*parts), item)
            if isinstance(item, ast.Slice):
                parts = (item.lower, item.upper, item.step)
                out.append([None if p is None or is_none(p) else self.term(p) for p in parts])
            elif isinstance(item, ast.List):
                out.append(ir.ListItem([self.term(x) for x in item.elts]))
            elif is_none(item):
                out.append(ir.NewAxis())
            elif isinstance(item, ast.Constant) and item.value is Ellipsis:
                out.append(ir.Rest())
            elif isinstance(item, (ast.Starred, ast.Tuple)):
                raise FrontendError(
                    "only slices, ints, lists of ints, None and ... are supported in indexing "
                    f"yet: `{self.text(e)}`",
                    e,
                )
            elif isinstance(item, ast.Constant) and isinstance(item.value, bool):
                raise FrontendError(
                    f"a bool as an index adds a dim, and isn't supported: `{self.text(e)}`", e
                )
            else:
                k = self.dtype(item)
                if k == INTS:
                    out.append(ir.IntsItem(self.term(item)))
                elif k == BOOLS:
                    out.append(ir.MaskItem(self.term(item)))
                else:
                    # an int; the checker rejects anything else
                    out.append(ir.IndexItem(self.term(item)))
        xs = self.list_local(e.value)
        rows = None if xs is not None else self.masked(e, items, out)
        if rows is not None:
            return rows
        if xs is not None and [x[0] for x in out] != ["Index"]:
            raise FrontendError(f"a list only takes an int as its index: `{self.text(e)}`", e)
        return ir.Slice(xs or self.term(e.value), out)

    def set_slice(self, target: ast.Subscript, value: ast.expr, s: ast.stmt) -> Json:
        """x[a:b] = value, which assigns into x in place: the value must
        broadcast to the slice, and x keeps its shape. x[mask] = value sets
        x where a boolean array is true, which must have x's leading dims."""
        x = target.value
        local = isinstance(x, ast.Name) and x.id in self.locals
        if not local and not (isinstance(x, ast.Attribute) and self.field_of(x) is not None):
            raise FrontendError(
                "only slices of local variables and of `self`'s attributes can be assigned", target
            )
        if self.dtype(target.slice) == BOOLS:
            t = self.set_masked(target, value)
            if t is not None:
                return ir.Let(f"({self.text(target)})", t)
            callee = self.stubs.functions.get("operator.setmask")
            if callee is None:
                raise FrontendError("no stub for mask assignment (operator.setmask)", s)
            t = self.stub_call(callee, [target.slice, target.value, value], {}, s)
            return ir.Let(f"({self.text(target)})", t)
        callee = self.stubs.functions.get("operator.setitem")
        if callee is None:
            raise FrontendError("no stub for slice assignment (operator.setitem)", s)
        t = self.stub_call(callee, [("target", self.subscript(target)), value], {}, s)
        return ir.Let(f"({self.text(target)})", t)

    def qualname(self, e: ast.expr) -> str | None:
        """The qualified name an expression like F.relu or torch.nn.functional
        refers to, if it's rooted at an import."""
        if isinstance(e, ast.Name):
            if self.is_local(e.id):
                return None
            return self.aliases.get(e.id)
        if isinstance(e, ast.Attribute):
            base = self.qualname(e.value)
            return None if base is None else f"{base}.{e.attr}"
        return None

    def call(self, e: ast.Call) -> Json:
        f = e.func
        to_int = "int" if self.is_builtin(f, "int") else TO_INT.get(self.qualname(f) or "")
        if to_int is not None:
            return self.to_int(to_int, e)
        several = self.over_dims(e) or self.rolled(e)
        if several is not None:
            return self.term(several)
        if any(k.arg is None for k in e.keywords):
            raise FrontendError("**kwargs in calls aren't supported", e)
        keywords = keywords_of(e)
        args: list[Arg] = list(e.args)
        cls = self.class_named(f)
        if cls is not None and not self.in_init:
            raise FrontendError(
                "a module that's made in a function must be given a name, or called: "
                f"`net = {ast.unparse(e)}`",
                e,
            )
        if cls is not None:
            raise FrontendError(
                "a module can only be created in `__init__`, as "
                f"`self.name = {ast.unparse(f)}(...)`",
                e,
            )
        if self.is_builtin(f, "len") and len(args) == 1 and isinstance(args[0], ast.expr):
            data = self.dataset(args[0])
            if data is not None:
                return self.data_length(data, e)
            written = isinstance(args[0], (ast.Tuple, ast.List, ast.Starred))
            if not written and self.list_local(args[0]) is None:
                # the checker knows whether it's an array or a shape
                args = [(self.text(args[0]), self.term(args[0]))]
        given = self.given_function(f)
        if given is not None:
            return self.call_function(*given, args, keywords, e)
        inst = self.instance(f)
        if inst is None and isinstance(f, ast.Call):
            inst = self.module_value(f, ast.unparse(f.func))  # nn.Linear(3, 4)(x)
        likely = (e.lineno, e.col_offset) in self.probabilities and self.of_probabilities(
            inst, args, keywords, e
        )
        if likely:
            return likely
        if inst is not None:
            return self.method_call(inst, "forward", args, keywords, e)
        inst = self.instance(f.value) if isinstance(f, ast.Attribute) else None
        if inst is not None:
            return self.method_call(inst, f.attr, args, keywords, e)
        if isinstance(f, ast.Name) and not self.is_local(f.id) and f.id in self.configs:
            if self.in_init:
                raise FrontendError(
                    f"building a config (`{f.id}(...)`) isn't supported in `__init__` yet", e
                )
            raise FrontendError(
                f"a config can only be given a name, or passed on: `config = {ast.unparse(e)}`",
                e,
            )
        if isinstance(f, ast.Name) and not self.is_local(f.id) and f.id in self.functions:
            return self.user_call(f.id, self.functions[f.id], [], args, keywords, e)
        q = self.qualname(f)
        if q in training.OVER_PARAMETERS:
            given = args.pop(0) if args else keywords.pop("parameters", None)
            if given is None:
                raise FrontendError(f"`{q}` doesn't take these arguments: missing `parameters`", e)
            self.parameters(q, given)
        scaler = f.value if isinstance(f, ast.Attribute) and f.attr == "scale" else None
        if scaler is not None and self.value_kind(scaler) == training.SCALER:
            if len(args) != 1 or keywords:
                raise FrontendError(f"`{ast.unparse(f)}` takes one array", e)
            return self.term(args[0])
        counted = training.counts_parameters(e) if self.is_builtin(f, "sum") else None
        if counted is not None:
            self.parameters("sum", counted)
            return ir.Opaque(self.text(e), None, ir.Scalar())
        if q in FROM_DATA and args and isinstance(args[0], (ast.List, ast.BinOp, ast.ListComp)):
            t = self.from_data(args, keywords, e)
            if t is not None:
                return t
        if q == "torch.nn.functional.pad" and len(args) == 2 and not keywords.keys() - {"value"}:
            sides = args[1].elts if isinstance(args[1], (ast.Tuple, ast.List)) else []
            if any(isinstance(x, ast.UnaryOp) for x in sides) and len(sides) in (2, 4, 6):
                if "value" in keywords:
                    self.term(keywords["value"])
                return self.helper("pad_or_crop", q, [self.term(x) for x in [args[0], *sides]], e)
        if q == "torch.arange" and len(args) == 3 and any(self.is_float(x) for x in args):
            return self.helper("arange_floats", q, [self.term(x) for x in args], e)
        if q in patterns.FUNCTIONS:
            return self.pattern_call(q, e)
        grid = self.grid(e)
        if grid is not None:
            args = [ast.copy_location(ast.List(list(grid), ast.Load()), e)]
        if (
            q in LIST_FUNCTIONS
            and args
            and isinstance(args[0], ast.Name)
            and (args[0].id in self.empty or getattr(args[0], "empty", False))
        ):
            raise Mistake(f"`{q}` needs an array, and nothing is added to `{args[0].id}`", e)
        xs = self.list_local(args[0]) if args else None
        if xs is not None and self.is_builtin(f, "len"):
            args[0] = ("x", xs)
        if xs is not None and q in CATS and args[0].id in self.gathered:
            total = self.gathered[args[0].id].total
            name = "gathered_some" if total is None else "gathered_all"
            return self.helper(name, q, [xs, *([] if total is None else [total])], e)
        if xs is not None and q in LIST_FUNCTIONS:
            callee = self.stubs.functions[LIST_FUNCTIONS[q]]
            named = Callee(f"{q} of a list", callee.overloads)
            return self.stub_call(named, [("tensors", xs), *args[1:]], keywords, e)
        if q == "torch.split" and args:
            # x.split(...), whose second parameter has another name
            sizes = keywords.pop("split_size_or_sections", None)
            keywords = keywords if sizes is None else {"split_size": sizes, **keywords}
            return self.split_call(args[0], args[1:], keywords, e)
        if q is not None:
            callee = self.stubs.functions.get(q)
            if callee is None:
                raise FrontendError(f"no stub for `{q}`", e)
            if q.endswith(".scaled_dot_product_attention"):
                mask = args[3] if len(args) > 3 else keywords.get("attn_mask")
                causal = args[5] if len(args) > 5 else keywords.get("is_causal")
                off = causal is None or (isinstance(causal, ast.Constant) and not causal.value)
                if mask is not None and not off and not self.static_none(mask):
                    raise FrontendError("`attn_mask` can't be given if `is_causal` is true", e)
            return self.stub_call(callee, args, keywords, e)
        if isinstance(f, ast.Name) and self.is_builtin(f, f.id):
            callee = self.stubs.functions.get(f"builtins.{f.id}")
            if f.id in ("min", "max") and callee is not None and self.is_float(e):
                # max(k / q, 1.0), which isn't an int that could be a size
                callee = Callee(f"{callee.name}_float", callee.overloads[-1:])
            if callee is not None:
                return self.stub_call(callee, args, keywords, e)
        if self.is_builtin(f, "float"):
            # float("-inf"), float(1): a float, which broadcasts like a 0-d array
            x = e.args[0] if len(e.args) == 1 and not e.keywords else None
            if isinstance(x, ast.UnaryOp) and isinstance(x.op, ast.USub):
                x = x.operand  # float(-100)
            if not isinstance(x, ast.Constant):
                raise FrontendError(
                    "only `float` of a constant is supported, e.g. `float('-inf')`", e
                )
            return ir.Scalar()
        if isinstance(f, ast.Name):
            if f.id in self.after_loop:
                self.term(f)  # the error for a name bound only in a loop
            if f.id in self.unannotated and self.within:
                return self.follow_method(f.id, None, args, keywords, e)  # in a method
            if f.id in self.unannotated:
                why = self.followed.refused.get(f.id)
                raise FrontendError(
                    f"`{f.id}` has no annotations, so calls to it can't be checked"
                    + (f" ({why})" if why else ""),
                    e,
                )
            raise FrontendError(f"unknown function `{f.id}`", e)
        if isinstance(f, ast.Attribute) and f.attr == "split":
            return self.split_call(f.value, args, keywords, e)
        if isinstance(f, ast.Attribute):
            base = f.attr[:-1]
            if (
                f.attr.endswith("_")
                and f.attr not in self.stubs.methods
                and base in (self.stubs.methods)
            ):
                # x.div_(y) writes x.div(y) into x
                x = self.term(f.value)
                self.check_writable(f.value, e)
                g = ast.copy_location(ast.Attribute(f.value, base, ast.Load()), f)
                callee = self.member(self.stubs.methods, g, "method")
                t = self.stub_call(callee, [("receiver", x)] + args, keywords, e)
                return self.in_place(x, ("new", t), e)
            callee = self.member(self.stubs.methods, f, "method")
            x = self.term(f.value)
            p = self.permutation(f.value) if f.attr in ("view", "view_as") else None
            if p is not None:
                raise FrontendError(
                    f"`view` needs an array that's contiguous in memory, which `{p.why}` may not "
                    "be: use `.reshape(...)`, or `.contiguous()` first",
                    e,
                )
            t = self.stub_call(callee, [("receiver", x)] + args, keywords, e)
            if f.attr == "item" and self.dtype(f.value) == INTS:
                return ir.Opaque(self.text(e), None, t)  # an int, which isn't known
            return t
        raise FrontendError(f"unsupported call `{ast.unparse(e)}`", e)

    def of_probabilities(
        self, inst: Instance | None, args: list[Arg], keywords: dict[str, ast.expr], e: ast.Call
    ) -> Json | None:
        """cross_entropy whose target has the probability of each class, so it has
        the input's shape."""
        given = {**dict(zip(("input", "target"), args)), **keywords}
        reduction = given.pop("reduction", None)
        each = isinstance(reduction, ast.Constant) and reduction.value == "none"
        smooth = given.pop("label_smoothing", None)
        if smooth is not None:
            self.term(smooth)
        if given.keys() != {"input", "target"} or len(args) > 2:
            return None  # the classes have weights
        shown = "torch.nn.functional.cross_entropy" if inst is None else ast.unparse(e.func)
        name = "cross_entropy_each" if each else "cross_entropy_floats"
        return self.helper(name, shown, [self.term(given["input"]), self.term(given["target"])], e)

    def is_float(self, e: ast.expr) -> bool:
        """Whether arithmetic on numbers is written so that it's a float."""
        if isinstance(e, ast.Constant):
            return type(e.value) is float
        if isinstance(e, ast.BinOp):
            return isinstance(e.op, ast.Div) or self.is_float(e.left) or self.is_float(e.right)
        if isinstance(e, ast.UnaryOp):
            return self.is_float(e.operand)
        if isinstance(e, ast.Call) and isinstance(e.func, ast.Name):
            if e.func.id in ("min", "max") and self.is_builtin(e.func, e.func.id):
                return any(self.is_float(x) for x in e.args)
            return self.is_builtin(e.func, "float")
        return False

    def over_dims(self, e: ast.Call) -> ast.expr | None:
        """x.mean((2, 3)) as x.mean(3).mean(2), which has its shape, for
        whichever of OVER_DIMS e calls. None if it's over one dim."""
        f, q = e.func, self.qualname(e.func)
        name = f.attr if isinstance(f, ast.Attribute) else None
        if q in ("torch.linalg.norm", "torch.linalg.vector_norm"):
            # a matrix's norm, without ord, is that of all of its entries
            if q.endswith(".norm") and (len(e.args) > 1 or keywords_of(e).keys() & {"ord"}):
                return None
        elif name not in OVER_DIMS or q not in (None, f"torch.{name}"):
            return None
        if q is None and self.instance(f.value) is not None:
            return None
        args = list(e.args)
        first = [] if q is None else args[:1]
        args = args[len(first) :]
        names = ("dims",) if name == "flip" else ("dim", "axis")
        kind_of = args[:1] if name in ("norm", "vector_norm") else []  # which norm
        args = args[len(kind_of) :]
        given = [k for k in e.keywords if k.arg in names]
        dims = args[0] if args else given[0].value if given else None
        if not isinstance(dims, (ast.Tuple, ast.List)):
            return None
        try:
            values = [ast.literal_eval(d) for d in dims.elts]
        except ValueError:
            values = []
        if not values or not all(type(v) is int for v in values):
            raise FrontendError(f"`{name}` over dims that aren't written out isn't supported", e)
        if len({v < 0 for v in values}) > 1:
            # -1 and 3 may be the same dim, which torch rejects
            raise FrontendError(
                f"`{name}` over dims counted both from the first and from the last isn't "
                f"supported: `{self.text(dims)}`",
                e,
            )
        if len(set(values)) < len(values):
            raise FrontendError(f"`{name}` is over the same dim twice: `{self.text(dims)}`", e)
        if name == "norm" and len(values) > 2:
            # a matrix's norm, unless it's told which one of all the entries
            p = next((k.value for k in e.keywords if k.arg == "p"), *kind_of or [None])
            if (
                q == "torch.linalg.norm"
                or p is None
                or isinstance(p, ast.Constant)
                and p.value in ("fro", None)
            ):
                raise Mistake(
                    f"`norm` is over one or two dims, unless it's given a number `p`: "
                    f"`{self.text(dims)}`",
                    e,
                )
        rest = [k for k in e.keywords if k not in given]
        out = first[0] if first else f.value if q is None else None
        if out is None:
            return None
        # removing a dim renumbers those after it, or before it if they're
        # counted from the last
        for v in sorted(values, reverse=values[0] >= 0):
            d = ast.copy_location(ast.Constant(v), dims)
            if name in ("norm", "vector_norm"):
                over = [ast.keyword("dim", d), *(ast.keyword("keepdim", x) for x in args[1:])]
                method = ast.copy_location(ast.Attribute(out, "norm", ast.Load()), f)
                others = [k for k in rest if k.arg != "ord"]
                out = ast.copy_location(ast.Call(method, kind_of, [*over, *others]), e)
                continue
            method = ast.copy_location(ast.Attribute(out, name, ast.Load()), f)
            out = ast.copy_location(ast.Call(method, [d, *args[1:]], rest), e)
        return out

    def rolled(self, e: ast.Call) -> ast.expr | None:
        """x.roll((a, b), (1, 2)) as x.roll(a, 1).roll(b, 2)."""
        f, q = e.func, self.qualname(e.func)
        if q not in (None, "torch.roll") or not isinstance(f, ast.Attribute) or f.attr != "roll":
            return None
        if q is None and self.instance(f.value) is not None:
            return None
        names = ["shifts", "dims"] if q is None else ["input", "shifts", "dims"]
        given = {**dict(zip(names, e.args)), **keywords_of(e)}
        shifts, dims = given.get("shifts"), given.get("dims")
        if not isinstance(shifts, (ast.Tuple, ast.List)) or len(e.args) > len(names):
            return None
        if not isinstance(dims, (ast.Tuple, ast.List)) or len(dims.elts) != len(shifts.elts):
            raise FrontendError("`roll` needs a dim for each shift, written out", e)
        out = f.value if q is None else given.get("input")
        if out is None or not shifts.elts:
            return None
        for s, d in zip(shifts.elts, dims.elts):
            method = ast.copy_location(ast.Attribute(out, "roll", ast.Load()), f)
            out = ast.copy_location(ast.Call(method, [s, d], []), e)
        return out

    def grid(self, e: Arg) -> list[ast.expr] | None:
        """The arrays that a call to torch.meshgrid is given, if e is one."""
        if not isinstance(e, ast.Call) or self.qualname(e.func) != "torch.meshgrid":
            return None
        if len(e.args) == 1 and isinstance(e.args[0], (ast.List, ast.Tuple)):
            return e.args[0].elts
        return e.args

    def split_call(
        self, x: ast.expr, args: list[Arg], keywords: dict[str, ast.expr], e: ast.Call
    ) -> Json:
        """x.split(n, dim), or x.split([a, b], dim), which has another stub."""
        name = "split"
        if isinstance(args[0] if args else keywords.get("split_size"), (ast.List, ast.Tuple)):
            name = "split_with_sizes"
            keywords = {"split_sizes" if k == "split_size" else k: v for k, v in keywords.items()}
        callee = self.stubs.functions[f"torch.Tensor.{name}"]
        return self.stub_call(callee, [("receiver", self.term(x)), *args], keywords, e)

    def pattern_call(self, q: str, e: ast.Call) -> Json:
        """A call of einops or einsum, checked against the signature that its
        pattern spells out (see patterns.py)."""
        args, keywords = list(e.args), keywords_of(e)
        f = q.split(".")[-1]
        if f != "einsum":
            # both may be given by name
            named = [keywords.pop(n) for n in ("tensor", "pattern")[len(args) :] if n in keywords]
            args += named
        if len(args) < 2:
            raise FrontendError(f"`{f}` takes a pattern and what it applies to", e)
        pattern = args.pop(patterns.FUNCTIONS[q])
        if not (isinstance(pattern, ast.Constant) and isinstance(pattern.value, str)):
            raise FrontendError(f"the pattern of `{f}` must be a string written out", pattern)
        if f == "reduce":
            how = args.pop() if len(args) == 2 else keywords.pop("reduction", None)
            if not (isinstance(how, ast.Constant) and how.value in patterns.REDUCTIONS):
                raise FrontendError(
                    "`reduce` takes one of " + ", ".join(f"`{r!r}`" for r in patterns.REDUCTIONS), e
                )
        if q == "torch.einsum" and len(args) == 1 and isinstance(args[0], (ast.List, ast.Tuple)):
            args = args[0].elts
        if f == "einsum":
            if keywords:
                raise FrontendError(f"`einsum` has no parameter `{next(iter(keywords))}`", e)
        elif len(args) != 1:
            raise FrontendError(f"`{f}` takes one array", e)
        elif isinstance(args[0], (ast.List, ast.Tuple)):
            raise FrontendError(f"`{f}` of a list of arrays isn't supported yet", e)
        try:
            if q == "torch.einsum":
                ov = patterns.torch_einsum(pattern.value)
            elif f == "einsum":
                ov = patterns.einops_einsum(pattern.value)
            else:
                nonempty = f == "reduce" and how.value in ("min", "max")
                ov = patterns.rearrangement(f, pattern.value, list(keywords), nonempty)
        except patterns.PatternError as err:
            raise FrontendError(f"in the pattern `{pattern.value}`: {err}", pattern) from None
        given = "".join(f", {k}" for k in keywords)
        return self.stub_call(Callee(f"{q}({pattern.value!r}{given})", [ov]), args, keywords, e)

    def from_data(self, args: list[Arg], keywords: dict[str, Arg], e: ast.Call) -> Json | None:
        """torch.tensor([[1, 2], [3, 4]]), or of [0] * n: an array of its
        lists' lengths, as full makes. None if the data isn't lists."""
        numbers: list[ast.expr] = []

        def dims(x: ast.expr) -> list[ast.expr]:
            """x's shape, if x is a list, or else none for a number."""
            if isinstance(x, ast.List) and not any(isinstance(y, ast.Starred) for y in x.elts):
                inner = [dims(y) for y in x.elts]
                if any(list(map(ast.dump, d)) != list(map(ast.dump, inner[0])) for d in inner):
                    raise FrontendError(f"the lists in `{self.text(e)}` have different lengths", x)
                n = ast.copy_location(ast.Constant(len(x.elts)), x)
                return [n, *(inner[0] if inner else [])]
            if isinstance(x, ast.BinOp) and isinstance(x.op, ast.Mult):
                for xs, n in [(x.left, x.right), (x.right, x.left)]:
                    if isinstance(xs, ast.List):
                        k, *inner = dims(xs)
                        if k.value != 1:
                            n = ast.copy_location(ast.BinOp(k, ast.Mult(), n), x)
                        return [n, *inner]
            if isinstance(x, ast.ListComp):
                gen = x.generators[0]
                r = gen.iter
                if (
                    len(x.generators) == 1
                    and not gen.ifs
                    and isinstance(r, ast.Call)
                    and self.is_builtin(r.func, "range")
                    and len(r.args) == 1
                    and isinstance(x.elt, (ast.Constant, ast.List))
                ):
                    return [r.args[0], *dims(x.elt)]
                raise FrontendError(f"unsupported data for an array: `{self.text(x)}`", x)
            numbers.append(x)
            return []

        shape = dims(args[0])
        if not shape:
            return None
        # each must be a number, and then so is their sum
        numbers = [x for x in numbers if not isinstance(x, ast.Constant)]
        fill: ast.expr = ast.copy_location(ast.Constant(0), e)
        for x in numbers:
            fill = ast.copy_location(ast.BinOp(fill, ast.Add(), x), x)
        size = ast.copy_location(ast.Tuple(shape, ast.Load()), e)
        callee = self.stubs.functions["torch.full"]
        return self.stub_call(callee, [size, fill, *args[1:]], keywords, e)

    def to_int(self, how: str, e: ast.Call) -> Json:
        """int(x), math.floor(x) or math.ceil(x). For a quotient of ints it's
        exact. Otherwise it's some int that the checker doesn't know."""
        if len(e.args) != 1 or e.keywords or isinstance(e.args[0], ast.Starred):
            raise FrontendError(f"`{ast.unparse(e.func)}` takes one number", e)
        x = exact_quotient(e.args[0])
        if how == "int" and isinstance(x, ast.Constant) and isinstance(x.value, (int, float)):
            return ir.Lit(int(x.value))
        if isinstance(x, ast.BinOp) and isinstance(x.op, ast.Div):
            callee = self.stubs.functions[f"builtins.{how}_quotient"]
            t = self.stub_call(callee, [x.left, x.right], {}, e)
        else:
            t = self.term(x)
        key = None
        # a specialised __init__ has no local variables, so there too the same
        # expression is the same int
        once = self.in_init and self.cls.name in self.specialised
        if self.in_instance or once:
            # self's attributes all come from one run of __init__, where this
            # expression has one value
            if self.in_instance and not self.own:
                raise FrontendError(
                    f"`{ast.unparse(e)}` is only known to the module whose __init__ computes it", e
                )
            # and its names written out: a function that makes a module may be
            # called twice, with different arguments
            key = f"{self.cls.name}:{e.lineno}:{e.col_offset}:{ast.dump(e)}"
        return ir.Opaque(self.text(e), key, t)

    def attribute(self, e: ast.Attribute) -> Json:
        made = self.qualname(e.value.func) if isinstance(e.value, ast.Call) else None
        if made in ("torch.finfo", "torch.iinfo") and e.attr in LIMITS_OF:
            return ir.Scalar()  # torch.finfo(x.dtype).min
        constant = self.class_constant(e)
        if constant is not None:
            return self.term(constant)
        cfg = self.config_value(e.value)
        if cfg is not None:
            return self.config_field(cfg, e.attr, e)
        base = self.instance(e.value)
        if base is not None:
            if e.attr in base.cls.readable:
                return base.ints[base.cls.ints.index(e.attr)]
            if e.attr in base.cls.attrs:
                return self.attribute_call(base, e.attr)
            if not base.cls.user:
                raise FrontendError(f"no stub declares the attribute `{base.cls.name}.{e.attr}`", e)
            if self.is_training(e):
                return ir.Lit(int(self.flag(TRAINING)))
            key = f"{base.cls.name}.{e.attr}"
            if e.attr not in base.cls.fields and (key in self.functions or key in self.unannotated):
                raise FrontendError(f"`{ast.unparse(e)}` is a method; call it", e)
            inst = self.instance(e)
            if inst is not None and inst.cls.module_dict:
                raise FrontendError(
                    f"`{ast.unparse(e)}` is an nn.ModuleDict; only its entries can be used, "
                    f"e.g. `{ast.unparse(e)}.name`",
                    e,
                )
            if inst is not None:
                raise FrontendError(
                    f"`{ast.unparse(e)}` is a module; only calls to it are supported", e
                )
            if self.config_value(e) is not None:
                raise FrontendError(
                    f"`{ast.unparse(e)}` is a config: only its fields can be used, or it can "
                    "be passed on",
                    e,
                )
            if self.list_instance(e) is not None:
                raise FrontendError(
                    f"`{ast.unparse(e)}` is an nn.ModuleList; only loops over it are "
                    f"supported (`for layer in {ast.unparse(e)}:`)",
                    e,
                )
            if self.static_none(e):
                raise FrontendError(f"`{ast.unparse(e)}` is None here", e)
            return self.value_field(base, e.attr, e)
        kind = self.value_kind(e)
        if kind is not None:
            raise FrontendError(self.value_error(e, kind), e)
        if e.attr in self.stubs.value_attrs and self.instance(e.value) is None:
            raise FrontendError(
                f"`.{e.attr}` is only supported on a local variable, e.g. `x.{e.attr}`", e
            )
        if self.qualname(e) in ("math.pi", "math.e", "math.tau", "math.inf", "torch.pi"):
            return ir.Scalar()
        if self.qualname(e) is not None:
            raise FrontendError(f"module attributes like `{ast.unparse(e)}` aren't supported", e)
        if e.attr not in self.stubs.properties and e.attr in self.stubs.methods:
            raise FrontendError(f"`.{e.attr}` is a method; call it", e)
        callee = self.member(self.stubs.properties, e, "attribute")
        return self.stub_call(callee, [("receiver", self.term(e.value))], {}, e)

    def class_constant(self, e: ast.expr) -> ast.Constant | None:
        """The value of a class attribute, read from the class or from an
        instance: Bottleneck.expansion or self.expansion."""
        if not isinstance(e, ast.Attribute):
            return None
        cls = self.class_named(e.value)
        if cls is None:
            base = self.instance(e.value)
            cls = None if base is None else base.cls
        return None if cls is None else cls.constants.get(e.attr)

    def value_kind(self, e: ast.expr) -> str | None:
        """The kind of a value that isn't a shape, if e is one: a stub's
        constant (torch.long is a torch.dtype), an attribute of a local array
        that the stubs declare (x.device), or a local holding one."""
        if isinstance(e, ast.Name):
            return self.value_locals.get(e.id)
        if isinstance(e, ast.JoinedStr) or (
            isinstance(e, ast.Constant) and isinstance(e.value, str)
        ):
            return training.STRING
        if self.lists_parameters(e):
            return training.PARAMETERS
        if isinstance(e, ast.IfExp) and (
            self.is_available(e.test) or isinstance(e.test, ast.Name) or self.is_truth(e.test)
        ):
            # "cuda" if torch.cuda.is_available() else "cpu"
            kinds = {self.value_kind(e.body), self.value_kind(e.orelse)}
            return kinds.pop() if len(kinds) == 1 else None
        if self.formatted(e) is not None:
            return training.STRING
        if isinstance(e, ast.Call):
            return training.CONSTRUCTORS.get(self.qualname(e.func) or "", (None, []))[0]
        if not isinstance(e, ast.Attribute):
            return None
        q = self.qualname(e)
        if q is not None:
            return self.stubs.values.get(q)
        if isinstance(e.value, ast.Name) and e.value.id in self.locals:
            return self.stubs.value_attrs.get(e.attr)
        return None

    # ---- training (see training.py) ----

    def draws(self, name: str, e: ast.expr) -> tuple[str, str] | None:
        """The names of the low and high of ix = torch.randint(low, high, (k,)),
        which each index i of ix is between: data[i : i + n] has n entries, if
        high is len(data) - n. Only if nothing else in the function could
        write into ix, or know it by another name."""
        if not (isinstance(e, ast.Call) and self.qualname(e.func) == "torch.randint"):
            return None
        bounds = training.randint_bounds(e)
        if bounds is None or name not in self.gone_over or self.before is None:
            return None
        names = []
        for what, x in zip(("low", "high"), bounds):
            n = f"({name}'s {what})"
            while n in self.taken:
                n += "'"
            self.taken.add(n)
            t = ir.Lit(0) if x is None else self.term(x)
            self.before.append(ir.At(e.lineno, self.text(e), ir.Let(n, t)))
            self.locals[n] = n
            names.append(n)
        return names[0], names[1]

    def drawn_from(self, e: ast.expr) -> Json | None:
        """One of the ints of a local that draws made, if e is one, or is
        ix.tolist()."""
        if (
            isinstance(e, ast.Call)
            and isinstance(e.func, ast.Attribute)
            and e.func.attr == "tolist"
            and not e.args
        ):
            e = e.func.value
        if not (isinstance(e, ast.Name) and e.id in self.drawn and e.id in self.locals):
            return None
        some = "one of the ints of torch.randint"
        within = [["Le", ir.Id("low"), ir.Id("i")], ["Lt", ir.Id("i"), ir.Id("high")]]
        ints = [["low", ir.IntType()], ["high", ir.IntType()]]
        self.env[some] = [ir.signature(ints, ["IntExpr", ir.Id("i")], [], ["i"], within)]
        return ir.Call(some, [ir.Var(n) for n in self.drawn[e.id]])

    def training_made(self, e: ast.Call) -> None:
        """Check a call that makes an optimizer, a scheduler or a scaler."""
        q = self.qualname(e.func)
        _, names = training.CONSTRUCTORS[q]
        self.training_arguments(q, names, e)

    def training_step(self, e: ast.expr) -> bool:
        """Whether e is like optimizer.step(), which is then checked."""
        if not (isinstance(e, ast.Call) and isinstance(e.func, ast.Attribute)):
            return False
        kind = self.value_kind(e.func.value)
        methods = training.METHODS.get(kind)
        if methods is None:
            return False
        names = methods.get(e.func.attr)
        if names is None:
            raise FrontendError(
                f"`{ast.unparse(e.func)}` isn't supported: of a `{kind}`'s methods, only "
                + ", ".join(f"`{m}`" for m in methods),
                e,
            )
        self.training_arguments(ast.unparse(e.func), names, e)
        return True

    def training_arguments(self, what: str, names: list[str], e: ast.Call) -> None:
        given, problem = training.arguments(names, e)
        if problem:
            raise Mistake(f"`{what}` doesn't take these arguments: {problem}", e)
        for n, x in given.items():
            if n == "params":
                self.parameters(what, x)
            elif n == "optimizer":
                if self.value_kind(x) != training.OPTIMIZER:
                    raise FrontendError(
                        f"`{what}` takes an optimizer, and `{ast.unparse(x)}` isn't one", x
                    )
                if isinstance(x, ast.Call):
                    self.training_made(x)
            elif n == "schedulers" and isinstance(x, ast.List):
                for y in x.elts:
                    if self.value_kind(y) != training.SCHEDULER:
                        raise FrontendError(
                            f"`{what}` takes schedulers, and `{ast.unparse(y)}` isn't one", y
                        )
                    if isinstance(y, ast.Call):
                        self.training_made(y)
            elif n not in ("lr_lambda", "scale_fn", "device"):
                self.option(x)

    def lists_parameters(self, e: ast.expr) -> bool:
        """Whether e is a list of parameters, like [p for p in net.parameters()
        if p.dim() >= 2], or of groups of them."""
        if isinstance(e, ast.ListComp):
            gen = e.generators[0]
            return (
                len(e.generators) == 1
                and isinstance(gen.target, ast.Name)
                and isinstance(e.elt, ast.Name)
                and e.elt.id == gen.target.id
                and all(training.tests_parameter(x, e.elt.id) for x in gen.ifs)
                and self.lists_parameters(gen.iter)
            )
        if isinstance(e, ast.Name):
            return self.value_locals.get(e.id) == training.PARAMETERS
        if isinstance(e, ast.List):
            return bool(e.elts) and all(
                isinstance(x, ast.Dict)
                and any(isinstance(k, ast.Constant) and k.value == "params" for k in x.keys)
                for x in e.elts
            )
        if not isinstance(e, ast.Call):
            return False
        if self.is_builtin(e.func, "list") and len(e.args) == 1:
            return self.lists_parameters(e.args[0])
        return (
            isinstance(e.func, ast.Attribute)
            and e.func.attr == "parameters"
            and not e.args
            and self.instance(e.func.value) is not None
        )

    def saves(self, e: ast.expr) -> bool:
        """Whether e is torch.save(...) or net.load_state_dict(...), which
        change no shape. What's saved is checked, and what's loaded isn't
        known."""
        if not isinstance(e, ast.Call):
            return False
        if self.qualname(e.func) == "torch.save":
            for x in [*e.args, *(k.value for k in e.keywords)]:
                self.saved(x)
            return True
        return (
            isinstance(e.func, ast.Attribute)
            and e.func.attr == "load_state_dict"
            and (
                self.instance(e.func.value) is not None
                or self.value_kind(e.func.value) in training.METHODS
            )
        )

    def saved(self, x: ast.expr) -> None:
        if isinstance(x, ast.Dict):
            for v in x.values:
                self.saved(v)
        elif (
            isinstance(x, ast.Call)
            and isinstance(x.func, ast.Attribute)
            and x.func.attr == "state_dict"
            and not x.args
            and (
                self.instance(x.func.value) is not None
                or self.value_kind(x.func.value) in training.METHODS
            )
        ):
            pass
        elif self.config_value(x) is None and self.value_kind(x) != training.STRING:
            self.option(x)

    def option(self, x: ast.expr) -> None:
        """Check a number, or a tuple of them, that's given as an option."""
        if isinstance(x, (ast.Tuple, ast.List)):
            for y in x.elts:
                self.option(y)
        elif isinstance(x, ast.JoinedStr):
            for y in x.values:
                if isinstance(y, ast.FormattedValue):
                    self.option(y.value)
        elif self.value_kind(x) == training.STRING:
            pass
        elif not isinstance(x, ast.Constant):
            assert self.before is not None
            t = ir.Let("(option)", self.term(x))
            self.before.append(ir.At(x.lineno, self.text(x), t))

    def parameters(self, what: str, x: ast.expr) -> None:
        """Check that x is some parameters to train: net.parameters(), a list
        of arrays, or of groups like {"params": net.parameters(), "lr": 0.1}."""
        if isinstance(x, ast.BinOp) and isinstance(x.op, ast.Add):
            self.parameters(what, x.left)
            self.parameters(what, x.right)
        elif isinstance(x, (ast.List, ast.Tuple)):
            for y in x.elts:
                if not isinstance(y, ast.Dict):
                    self.option(y)
                    continue
                keys = [k.value if isinstance(k, ast.Constant) else None for k in y.keys]
                if "params" not in keys:
                    raise FrontendError(f"`{ast.unparse(y)}` must have `params`", y)
                for k, v in zip(keys, y.values):
                    self.parameters(what, v) if k == "params" else self.option(v)
        elif isinstance(x, ast.Call) and self.is_builtin(x.func, "list") and len(x.args) == 1:
            self.parameters(what, x.args[0])
        elif isinstance(x, ast.ListComp) and self.lists_parameters(x):
            self.parameters(what, x.generators[0].iter)
        elif isinstance(x, ast.Name) and self.value_locals.get(x.id) == training.PARAMETERS:
            pass  # checked where it's assigned
        elif not (
            isinstance(x, ast.Call)
            and isinstance(x.func, ast.Attribute)
            and x.func.attr == "parameters"
            and not x.args
            and not x.keywords
            and self.instance(x.func.value) is not None
        ):
            raise FrontendError(
                f"`{what}` takes a module's parameters, e.g. `net.parameters()`, a list of "
                f"arrays, or one of groups, and not `{ast.unparse(x)}`",
                x,
            )

    def value_error(self, e: ast.expr, kind: str) -> str:
        return (
            f"`{ast.unparse(e)}` is a `{kind}`, which isn't a shape: it can only be passed "
            "where one is expected, or assigned to a name"
        )

    def member(self, table: dict[str, list[str]], e: ast.Attribute, what: str) -> Callee:
        names = table.get(e.attr, [])
        if not names:
            raise FrontendError(f"no stub for the {what} `.{e.attr}`", e)
        if len(names) > 1:
            raise FrontendError(f"the {what} `.{e.attr}` is ambiguous: " + ", ".join(names), e)
        return self.stubs.functions[names[0]]

    def operator(self, name: str, args: list[ast.expr], e: ast.AST) -> Json:
        callee = self.stubs.functions.get(f"operator.{name}")
        if callee is None:
            raise FrontendError(f"no stub for `{SYMBOLS[name]}` (operator.{name})", e)
        return self.stub_call(callee, list(args), {}, e)

    def stub_call(
        self,
        callee: Callee,
        args: list[Arg],
        keywords: dict[str, ast.expr],
        e: ast.AST,
        prefix: list[Json] = (),
    ) -> Json:
        """A call to the overloads whose parameters accept the arguments. The
        checker then picks among them by type. prefix is a method's instance
        dims, which come before the arguments."""
        if callee.name.startswith("torch.") and callee.name not in PYTHON_FUNCTIONS:
            if not callee.name.startswith("torch.nn."):
                keywords = {NUMPY_NAMES.get(k, k): v for k, v in keywords.items()}
        bound: list[tuple[int, list[Json]]] = []
        reasons = []
        for i, ov in enumerate(callee.overloads):
            try:
                bound.append((i, self.bind(ov.params, args, keywords)))
            except BindError as err:
                reasons.append((i, str(err)))
        if not bound:
            detail = (
                reasons[0][1]
                if len(reasons) == 1
                else "; ".join(f"overload {i + 1}: {r}" for i, r in reasons)
            )
            raise FrontendError(f"`{callee.name}` doesn't take these arguments: {detail}", e)
        if len({repr(b) for _, b in bound}) > 1:
            raise FrontendError(
                f"the arguments to `{callee.name}` bind differently to its overloads "
                + ", ".join(str(i + 1) for i, _ in bound),
                e,
            )
        indices = [i for i, _ in bound]

        def nones_of(i: int, terms: list[Json]) -> list[str]:
            return [p.name for p, t in zip(callee.overloads[i].params, terms) if t is NONE]

        # the Optional parameters given None select a variant of each overload
        nones = nones_of(*bound[0])
        key = callee.name
        if nones:
            key += "[" + ",".join(f"{n}=None" for n in nones) + "]"
        if len(indices) < len(callee.overloads):
            key += " (overload{} {})".format(
                "s" if len(indices) > 1 else "", ", ".join(str(i + 1) for i in indices)
            )
        sigs = []
        for i, terms in bound:
            ov, own = callee.overloads[i], nones_of(i, terms)
            sigs.append(ov.variants[frozenset(own)] if own else ov.sig)
        self.env[key] = sigs
        i, terms = bound[0]
        passed: list[Json] = []
        for p, t in zip(callee.overloads[i].params, terms):
            if (p.items is not None or p.pair) and t is not NONE:
                passed += t  # one argument for each array, or int
            elif t is not NONE and t is not OPAQUE:
                passed.append(t)
        used = [(callee.overloads[i], sig) for (i, _), sig in zip(bound, sigs)]
        if any(ov.values for ov, _ in used):
            given = by_name(used[0][0].params, args, keywords)
            self.check_values(callee.name, used, list(prefix) + passed, given, e)
        return ir.Call(key, list(prefix) + passed)

    def bind(
        self, params: list[Param], args: list[Arg], keywords: dict[str, ast.expr]
    ) -> list[Json]:
        """Python's argument binding, giving one term per parameter."""
        return [thunk() for thunk in self.bind_thunks(params, args, keywords)]

    def bind_thunks(
        self, params: list[Param], args: list[Arg], keywords: dict[str, ast.expr]
    ) -> list[Callable[[], Json]]:
        """bind, with each term translated only when asked for: a module
        attribute's instance dims come from some of its constructor's
        arguments (see field_instance)."""
        bound: dict[int, Callable[[], Json]] = {}
        i = 0
        for k, p in enumerate(params):
            if p.kind == "keyword":
                break
            if p.kind == "varargs":
                rest, i = args[i:], len(args)
                if not rest:
                    raise BindError(f"`{p.name}` needs a size, or `()` for none")
                if len(rest) == 1 and isinstance(rest[0], (ast.Tuple, ast.List)):
                    rest = list(rest[0].elts)  # reshape((n, d)) as well as reshape(n, d)
                if any(isinstance(a, (ast.Tuple, ast.List)) for a in rest):
                    raise BindError("a tuple isn't expected here")
                # an only item may be a shape: zeros(x.shape)
                bound[k] = lambda rest=rest: self.shape_items(rest)
                continue
            if i < len(args):
                if isinstance(args[i], ast.Starred):
                    raise BindError("* is only supported for a shape's sizes")
                bound[k] = self.arg_thunk(args[i], p)
                i += 1
        if i < len(args):
            raise BindError("too many positional arguments")
        for name, value in keywords.items():
            matches = [
                k for k, p in enumerate(params)
                if p.name == name and p.kind in ("normal", "keyword")
            ]  # fmt: skip
            if not matches:
                raise BindError(f"unexpected keyword argument `{name}`")
            if matches[0] in bound:
                raise BindError(f"`{name}` is given twice")
            bound[matches[0]] = self.arg_thunk(value, params[matches[0]])
        for k, p in enumerate(params):
            if k not in bound and p.same_as is not None:
                bound[k] = bound[next(i for i, q in enumerate(params) if q.name == p.same_as)]
            if k not in bound:
                if p.default is None:
                    raise BindError(f"missing argument `{p.name}`")
                bound[k] = lambda d=p.default: d
        return [bound[k] for k in range(len(params))]

    def arg_thunk(self, a: Arg, p: Param) -> Callable[[], Json]:
        # an int for a shape is a binding error, found eagerly
        if p.shape and isinstance(a, ast.Constant):
            raise BindError(f"`{p.name}` takes a tuple of ints")
        if p.items is not None:
            if p.optional and self.none_value(a):
                return lambda: NONE
            if p.fixed and not isinstance(a, (ast.Tuple, ast.List)):
                return lambda: self.sized(a, p, p.items)
            # overloads differ in how many arrays they take
            grid = self.grid(a)
            if grid is not None:
                # stack(meshgrid(x, y)): meshgrid returns as many as it takes
                if len(grid) != p.items:
                    raise BindError(f"`{p.name}` takes {p.items}, and {len(grid)} are given")
                items = [ir.IndexItem(ir.Lit(i)) for i in range(p.items)]
                return lambda: [ir.Slice(self.term(a), [i]) for i in items]
            if isinstance(a, tuple) or not isinstance(a, (ast.Tuple, ast.List)):
                raise BindError(f"`{p.name}` takes a tuple or list of arrays, written out")
            if len(a.elts) != p.items or any(isinstance(x, ast.Starred) for x in a.elts):
                raise BindError(f"`{p.name}` takes {p.items}, and {len(a.elts)} are given")
            return lambda: [self.term(x) for x in a.elts]
        if p.pair:
            if not isinstance(a, (ast.Tuple, ast.List)):
                return lambda: [self.arg_term(a, p)] * 2
            if len(a.elts) != 2 or any(isinstance(x, ast.Starred) for x in a.elts):
                raise BindError(f"`{p.name}` takes an int or a tuple of two")
            return lambda: [self.arg_term(x, p) for x in a.elts]
        if p.size is not None and not self.none_value(a):
            return lambda: self.sized(a, p, p.size)
        if isinstance(a, ast.Tuple) and not p.shape:
            raise BindError("a tuple isn't expected here")
        return lambda: self.arg_term(a, p)

    def sized(self, a: Arg, p: Param, n: int) -> list[Json]:
        """What's in an argument for a parameter that's a tuple, like Tuple[int, int]."""
        what = f"a tuple of {n} {'arrays' if p.items is not None or p.arrays else 'ints'}"
        if isinstance(a, ast.Tuple) and not any(isinstance(x, ast.Starred) for x in a.elts):
            if len(a.elts) != n:
                raise BindError(f"`{p.name}` takes {what}, not of {len(a.elts)}")
            return [self.arg_term(x, None) for x in a.elts]
        if isinstance(a, (ast.Constant, ast.List)):
            raise BindError(f"`{p.name}` takes {what}")
        if self.before is None:
            raise FrontendError(
                f"`{p.name}` takes {what}: write it out, or name it before this",
                None if isinstance(a, tuple) else a,
            )
        # unpacking it checks that there are n. no local can have these names
        text = a[0] if isinstance(a, tuple) else self.text(a)
        names = [f"({text})[{i}]" for i in range(n)]
        line = 0 if isinstance(a, tuple) else a.lineno
        unpack = ir.At(line, text, ir.Unpack(names, self.arg_term(a, None)))
        if unpack not in self.before[-1:]:  # each overload asks
            self.before.append(unpack)
        return [ir.Var(x) for x in names]

    def none_value(self, a: Arg) -> bool:
        """Whether an argument is None (see static_none)."""
        if isinstance(a, tuple):
            return False
        return self.static_none(a)

    def arg_term(self, a: Arg, p: Param | None) -> Json:
        """The term for an argument. For an Optional parameter it may be NONE,
        and for a module parameter it's the instance's dims."""
        if isinstance(a, tuple):
            return a[1]
        if p is not None and p.whole and isinstance(a, ast.Constant) and type(a.value) is float:
            if not a.value.is_integer():
                raise BindError(f"`{p.name}` must be a whole number, not {a.value}")
            return whole(a)
        if p is not None and p.strings is not None:
            if isinstance(a, ast.Constant) and a.value in p.strings:
                return OPAQUE
            raise BindError(f"`{p.name}` takes " + " or ".join(f'"{s}"' for s in p.strings))
        if p is not None and p.value is not None:
            if is_none(a) or self.value_kind(a) == p.value:
                return OPAQUE
            if p.value.endswith(".device") and self.value_kind(a) == training.STRING:
                return OPAQUE  # "cuda"
            raise BindError(f"`{p.name}` takes a `{p.value}`")
        if p is not None and p.witness is not None:
            s = self.setting(a)
            if s is not None:
                return s[1]  # passed on, whether it's None or not
            return p.witness if self.none_value(a) else self.term(a)
        if p is not None and self.none_value(a):
            if p.optional:
                return NONE
            if not is_none(a):
                # a local, an attribute or a conditional expression
                raise FrontendError(f"`{ast.unparse(a)}` is None here", a)
            raise BindError(f"`{p.name}` can't be None")
        if p is not None and p.config is not None:
            cfg = self.config_value(a)
            if cfg is None or cfg.cls.name != p.config.name:
                raise BindError(f"`{p.name}` takes a `{p.config.name}`")
            return cfg  # flattened into its fields at the call
        if p is not None and p.module is not None:
            inst = self.instance(a)
            if inst is None or inst.cls is not p.module:
                raise BindError(f"`{p.name}` takes a `{p.module.name}` module")
            return inst.ints
        if p is not None and p.shape:
            if isinstance(a, (ast.Tuple, ast.List)):
                return self.shape_items(a.elts)
            return ir.Shape([ir.Splat(self.term(a))])
        if self.value_kind(a) is not None:
            raise BindError(self.value_error(a, self.value_kind(a)))
        if isinstance(a, ast.Tuple):
            raise BindError("a tuple isn't expected here")
        if p is not None and p.annotation is not None:
            k, wanted = self.dtype(a), of_annotation(p.annotation)
            if clash(k, wanted):
                raise FrontendError(
                    f"`{p.name}` takes an array of {wanted}, and `{ast.unparse(a)}` is one of {k}",
                    a,
                )
        return self.term(a)


def keywords_of(e: ast.Call) -> dict[str, ast.expr]:
    return {k.arg: k.value for k in e.keywords if k.arg is not None}


def substitute(t: Json, inst: Instance) -> Json:
    """A term over inst's class's instance dims, over inst's terms instead."""
    mapping = dict(zip(inst.cls.ints, inst.ints))

    def go(t: Json) -> Json:
        if isinstance(t, list) and len(t) == 2 and t[0] == "Var" and isinstance(t[1], str):
            return mapping.get(t[1], t)
        if isinstance(t, list):
            return [go(x) for x in t]
        return t

    return go(t)


def exact_quotient(e: ast.expr) -> ast.expr:
    """p * (n / 64.0) as (p * n) / 64, which is the same number: a float is
    divided by a power of 2 exactly, for any n below 2 ** 53, and no size
    comes near that."""
    if not (isinstance(e, ast.BinOp) and isinstance(e.op, ast.Mult)):
        return e
    for p, q in [(e.left, e.right), (e.right, e.left)]:
        by = q.value if isinstance(q, ast.Constant) and type(q.value) is float else 0
        if 0 < by < 1024 and by.as_integer_ratio()[1] <= 1024:  # n * 0.75, as n * 3 / 4
            if any(isinstance(n, ast.Constant) and type(n.value) is float for n in ast.walk(p)):
                continue
            a, b = (ast.copy_location(ast.Constant(x), q) for x in by.as_integer_ratio())
            n = ast.copy_location(ast.BinOp(p, ast.Mult(), a), e)
            return ast.copy_location(ast.BinOp(n, ast.Div(), b), e)
        if not (isinstance(q, ast.BinOp) and isinstance(q.op, ast.Div)):
            continue
        k = q.right.value if isinstance(q.right, ast.Constant) else None
        if type(k) in (int, float) and k >= 1 and k == int(k) and int(k) & (int(k) - 1) == 0:
            if any(isinstance(n, ast.Constant) and type(n.value) is float for n in ast.walk(p)):
                continue
            n = ast.copy_location(ast.BinOp(p, ast.Mult(), q.left), e)
            d = ast.copy_location(ast.Constant(int(k)), q.right)
            return ast.copy_location(ast.BinOp(n, ast.Div(), d), e)
    return e


def dim_names(e: Json) -> set[str]:
    """The names in a dim entry, and `?` for anything but arithmetic on them."""
    if e[0] == "Id":
        return {e[1]}
    if e[0] == "Int":
        return set()
    if e[0] in ("Add", "Sub", "Mul", "Div", "Min", "Max"):
        return dim_names(e[1]) | dim_names(e[2])
    return {"?"}


def flag_label(key: str, value: bool) -> str:
    name = conditions.label(key, value)
    if name is not None:
        return name
    if key.endswith(IS_NONE):
        return key if value else key.replace(IS_NONE, "!=None")
    return f"{key}={value}"


Env = dict[str, ast.expr]  # the values of __init__'s locals, over its parameters


def inlined(e: ast.expr, env: Env) -> ast.expr:
    """e with the locals in env written out, so it's over __init__'s
    parameters. Nodes keep their places in the source."""

    def go(node, env: Env):
        if isinstance(node, list):
            return [go(x, env) for x in node]
        if not isinstance(node, ast.AST):
            return node
        if isinstance(node, ast.Name):
            return env.get(node.id, node) if isinstance(node.ctx, ast.Load) else node
        if isinstance(node, (ast.ListComp, ast.GeneratorExp, ast.SetComp, ast.DictComp)):
            bound = {n for g in node.generators for n in names_in_target(g.target)}
            env = {n: v for n, v in env.items() if n not in bound}
        if isinstance(node, ast.Lambda):
            env = {n: v for n, v in env.items() if n not in {a.arg for a in all_args(node)}}
        fields = {name: go(value, env) for name, value in ast.iter_fields(node)}
        if all(same(value, getattr(node, name)) for name, value in fields.items()):
            return node
        return ast.copy_location(type(node)(**fields), node)

    def same(a, b) -> bool:
        if isinstance(a, list):
            return len(a) == len(b) and all(x is y for x, y in zip(a, b))
        return a is b

    return go(e, env)


def names_in_target(target: ast.expr) -> set[str]:
    return {n.id for n in ast.walk(target) if isinstance(n, ast.Name)}


def unknown(name: str, node: ast.AST) -> ast.expr:
    """The value of a local of __init__ that isn't an expression over the
    parameters: a name that nothing has, for the error."""
    return ast.copy_location(ast.Name(f"{name} (reassigned)", ast.Load()), node)


def appended_to(s: ast.stmt) -> tuple[ast.Name, list[ast.expr]] | None:
    """The name and items of xs.append(x), or of xs += [x, y]."""
    if isinstance(s, ast.AugAssign) and isinstance(s.op, ast.Add) and isinstance(s.value, ast.List):
        return (s.target, s.value.elts) if isinstance(s.target, ast.Name) else None
    if (
        isinstance(s, ast.Expr)
        and isinstance(s.value, ast.Call)
        and isinstance(s.value.func, ast.Attribute)
        and s.value.func.attr == "append"
        and isinstance(s.value.func.value, ast.Name)
        and len(s.value.args) == 1
        and not s.value.keywords
    ):
        return s.value.func.value, s.value.args
    return None


def appended_names(stmts: Sequence[ast.stmt]) -> set[str]:
    """The names that statements append to, at any depth."""
    nodes = (n for s in stmts for n in ast.walk(s) if isinstance(n, ast.stmt))
    return {grown[0].id for grown in map(appended_to, nodes) if grown is not None}


MAX_INLINED = 1000  # nodes in a local's value


def append_to(e: ast.expr, self_name: str) -> tuple[str, ast.expr] | None:
    """self.name.append(value): the name and the value."""
    if (
        isinstance(e, ast.Call)
        and isinstance(e.func, ast.Attribute)
        and e.func.attr == "append"
        and isinstance(e.func.value, ast.Attribute)
        and isinstance(e.func.value.value, ast.Name)
        and e.func.value.value.id == self_name
        and len(e.args) == 1
        and not e.keywords
    ):
        return e.func.value.attr, e.args[0]
    return None


def is_empty_list(e: ast.expr | None) -> bool:
    """Whether e is written nn.ModuleList()."""
    return (
        isinstance(e, ast.Call) and last(e.func) == "ModuleList" and not e.args and not e.keywords
    )


def with_primes(t: Json, names: set[str]) -> Json:
    """A term or an entry with x' for each x in names."""
    if isinstance(t, list) and len(t) == 2 and t[0] in ("Var", "Id"):
        return [t[0], f"{t[1]}'"] if t[1] in names else t
    return [with_primes(x, names) for x in t] if isinstance(t, list) else t


def substituted(t: Json, values: dict[str, Json]) -> Json:
    """A type with an entry for each of some of its names."""
    if isinstance(t, list) and len(t) == 2 and t[0] == "Id":
        return values.get(t[1], t)
    return [substituted(x, values) for x in t] if isinstance(t, list) else t


def renamed(t: Json, old: str, new: str) -> Json:
    """The term t with the variable old called new."""
    if t == ["Var", old]:
        return ["Var", new]
    return [renamed(x, old, new) for x in t] if isinstance(t, list) else t


def size_of(ann: ast.expr | None) -> int | None:
    """How many ints a parameter's Tuple[int, int] or Optional[...] of one has."""
    return None if ann is None else ints_in(optional_inner(ann) or ann)


def named_items(
    e: ast.expr, cls: ModuleClass | None, sizes: dict[str, int | None] | None = None
) -> ast.expr:
    """e, where an item of a tuple of ints, like self.size[1], is the attribute
    of that name that a specialised class has instead of the tuple, and one of a
    parameter whose size is in sizes is the int that it's passed as."""

    class Items(ast.NodeTransformer):
        def visit_Subscript(self, n: ast.Subscript) -> ast.AST:
            i = literal_int(n.slice)
            size = (sizes or {}).get(n.value.id) if isinstance(n.value, ast.Name) else None
            if size is not None and i is not None and -size <= i < size:
                return ast.copy_location(ast.Name(f"{n.value.id}[{i % size}]", ast.Load()), n)
            if isinstance(n.value, ast.Attribute) and isinstance(n.slice, ast.Constant):
                name = f"{n.value.attr}[{n.slice.value}]"
                if cls is not None and name in cls.fields:
                    x = ast.Attribute(n.value.value, name, ast.Load())
                    return ast.copy_location(x, n)
            return self.generic_visit(n)

    return Items().visit(copy.deepcopy(e))


def fields_of(
    init: ast.FunctionDef, self_name: str
) -> tuple[dict[str, ast.expr | Guarded | None], set[str]]:
    """The attributes __init__ assigns: self.f = value at its top level, or
    inside `if`s, where it's Guarded by their tests. An attribute assigned
    more than once at the top level, or anywhere else, maps to None. A value
    is over __init__'s parameters, with the locals it uses written out.

    Also the attributes that are nn.ModuleList(), filled by a loop."""

    def attribute(t: ast.expr) -> str | None:
        if (
            isinstance(t, ast.Attribute)
            and isinstance(t.value, ast.Name)
            and t.value.id == self_name
        ):
            return t.attr
        return None

    assigned: dict[str, list[tuple[list[tuple[ast.expr, bool]], ast.expr]]] = {}
    appended: set[str] = set()
    top: set[int] = set()

    def bind(env: Env, target: ast.expr, value: ast.expr) -> None:
        """target = value, where value is over the parameters."""
        if isinstance(target, ast.Name):
            small = sum(1 for _ in ast.walk(value)) <= MAX_INLINED
            env[target.id] = value if small else unknown(target.id, target)
        elif isinstance(target, (ast.Tuple, ast.List)):
            exact = isinstance(value, (ast.Tuple, ast.List)) and len(value.elts) == len(target.elts)
            starred = any(isinstance(x, ast.Starred) for x in target.elts)
            for i, x in enumerate(target.elts):
                if starred:
                    for n in names_in_target(x):
                        env[n] = unknown(n, x)
                elif exact:
                    bind(env, x, value.elts[i])
                else:
                    item = ast.Subscript(value, ast.Constant(i), ast.Load())
                    ast.copy_location(item.slice, x)
                    bind(env, x, ast.copy_location(item, x))

    def filled(s: ast.For, env: Env) -> None:
        """for i in range(n): self.f.append(C(...)), where self.f is still
        empty: self.f is nn.ModuleList([C(...) for i in range(n)])."""
        if not isinstance(s.target, ast.Name):
            return
        over = inlined(s.iter, env)
        env = dict(env)
        for n in assigned_names(s.body):
            env[n] = unknown(n, s)  # from an earlier iteration
        if s.target.id not in assigned_names(s.body):
            env.pop(s.target.id, None)
        for x in s.body:
            if isinstance(x, ast.Assign) and len(x.targets) == 1:
                bind(env, x.targets[0], inlined(x.value, env))
                continue
            item = append_to(x.value, self_name) if isinstance(x, ast.Expr) else None
            if item is None:
                for n in assigned_names([x]):
                    env[n] = unknown(n, x)
                continue
            name, value = item
            before = assigned.get(name, [])
            if len(before) == 1 and not before[0][0] and is_empty_list(before[0][1]):
                gen = ast.comprehension(s.target, over, [], 0)
                comp = ast.copy_location(ast.ListComp(inlined(value, env), [gen]), value)
                call = ast.Call(before[0][1].func, [comp], [])
                assigned[name] = [([], ast.copy_location(call, value))]
                top.add(id(x.value))
                appended.add(name)
            else:
                assigned.setdefault(name, []).append(([], value))  # more than one kind

    def visit(stmts: list[ast.stmt], guards: list[tuple[ast.expr, bool]], env: Env) -> bool:
        """Records the attributes, and updates env. Gives whether the
        statements return or raise."""
        for s in stmts:
            if isinstance(s, (ast.Return, ast.Raise)):
                return True
            if isinstance(s, ast.If):
                test = inlined(s.test, env)
                body, orelse = dict(env), dict(env)
                body_ends = visit(s.body, guards + [(test, True)], body)
                orelse_ends = visit(s.orelse, guards + [(test, False)], orelse)
                if body_ends and orelse_ends:
                    return True
                for n in assigned_names([s]):
                    # a name that only one branch binds may be a parameter
                    a = body.get(n) or ast.copy_location(ast.Name(n, ast.Load()), s)
                    b = orelse.get(n) or ast.copy_location(ast.Name(n, ast.Load()), s)
                    env[n] = (
                        b if body_ends else a if orelse_ends
                        else ast.copy_location(ast.IfExp(test, a, b), s)
                    )  # fmt: skip
                continue
            target = value = None
            name = None
            if isinstance(s, ast.For) and not guards:
                filled(s, env)
            if isinstance(s, ast.Assign) and len(s.targets) == 1:
                target, value = s.targets[0], inlined(s.value, env)
            elif isinstance(s, ast.AnnAssign) and s.value is not None:
                target, value = s.target, inlined(s.value, env)
            elif isinstance(s, ast.AugAssign) and isinstance(s.target, ast.Name):
                x = ast.copy_location(ast.Name(s.target.id, ast.Load()), s)
                target = s.target
                value = inlined(ast.copy_location(ast.BinOp(x, s.op, s.value), s), env)
            elif isinstance(s, ast.Expr) and buffer_of(s.value, self_name) is not None:
                target = s.value
                name, value = buffer_of(s.value, self_name)
                value = inlined(value, env)
            name = name or (None if target is None else attribute(target))
            if name is not None and value is not None:
                top.add(id(target))
                assigned.setdefault(name, []).append((guards, value))
            elif value is not None and isinstance(target, (ast.Name, ast.Tuple, ast.List)):
                bind(env, target, value)
            else:
                for n in assigned_names([s]):
                    env[n] = unknown(n, s)
        return False

    visit(init.body, [], {})
    fields: dict[str, ast.expr | Guarded | None] = {}
    for name, xs in assigned.items():
        if any(guards for guards, _ in xs):
            fields[name] = Guarded(xs)
        else:
            fields[name] = xs[0][1] if len(xs) == 1 else None
    for node in ast.walk(init):
        name = None
        if isinstance(node, ast.Attribute) and isinstance(node.ctx, (ast.Store, ast.Del)):
            name = attribute(node)
        elif isinstance(node, ast.Call) and buffer_of(node, self_name) is not None:
            name = buffer_of(node, self_name)[0]
        elif isinstance(node, ast.Call) and append_to(node, self_name) is not None:
            name = append_to(node, self_name)[0]
        if name is not None and id(node) not in top:
            fields[name] = None
    return fields, {n for n in appended if fields[n] is not None}


def buffer_of(e: ast.expr, self_name: str) -> tuple[str, ast.expr] | None:
    """self.register_buffer("name", value), which is like self.name = value:
    the name and the value."""
    if (
        isinstance(e, ast.Call)
        and isinstance(e.func, ast.Attribute)
        and e.func.attr == "register_buffer"
        and isinstance(e.func.value, ast.Name)
        and e.func.value.id == self_name
        and len(e.args) == 2
        and isinstance(e.args[0], ast.Constant)
        and isinstance(e.args[0].value, str)
        and all(k.arg == "persistent" for k in e.keywords)
    ):
        return e.args[0].value, e.args[1]
    return None


def whole(e: ast.Constant) -> Json:
    """A number that's written out, which the checker reads as 63 bits."""
    if abs(int(e.value)) >= 2**62:
        raise FrontendError(f"`{e.value}` is too large", e)
    return ir.Lit(int(e.value))


def breaks_loop(s: ast.AST) -> bool:
    """Whether s may break out of a loop around it."""
    if isinstance(s, (ast.For, ast.While)):
        return any(map(breaks_loop, s.orelse))
    return isinstance(s, ast.Break) or any(map(breaks_loop, ast.iter_child_nodes(s)))


def without_jumps(stmts: list[ast.stmt]) -> list[ast.stmt] | None:
    """What an iteration of a loop runs, if it's the last: `if c: break`, and then
    more, is `if not c: more`. None if that takes too many copies."""
    copied = 0

    def visit(stmts: list[ast.stmt]) -> list[ast.stmt]:
        nonlocal copied
        out: list[ast.stmt] = []
        for i, s in enumerate(stmts):
            if isinstance(s, (ast.Break, ast.Continue)):
                return out or [ast.copy_location(ast.Pass(), s)]
            if not toplevel.leaves_loop(s):
                out.append(s)
                continue
            copied += len(stmts)
            if not isinstance(s, ast.If) or copied > MAX_COPIED:
                raise FrontendError("a jump that can't be left out", s)
            rest = stmts[i + 1 :]
            s = copy.copy(s)
            s.body, s.orelse = visit([*s.body, *rest]), visit([*s.orelse, *rest])
            return [*out, s]
        return out

    try:
        return visit(stmts)
    except FrontendError:
        return None


def assigned_names(stmts: Sequence[ast.stmt]) -> set[str]:
    """The names that statements assign or append to, at any depth."""
    return appended_names(stmts) | {
        n.id
        for s in stmts
        for n in ast.walk(s)
        if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store)
    }


def read_first(stmts: Sequence[ast.stmt], name: str) -> bool:
    """Whether running statements may read a local before they assign it."""
    return first_use(stmts, name) is True


def always_assigned(stmts: Sequence[ast.stmt], name: str) -> bool:
    """Whether statements assign a local each time they run, before they read it,
    if each loop in them runs."""
    return first_use(stmts, name, loops_run=True) is False


def first_use(stmts: Sequence[ast.stmt], name: str, loops_run: bool = False) -> bool | None:
    """Whether statements may read a local before they assign it. None if they
    may do neither."""

    def first(node: ast.AST) -> bool | None:
        """Whether it's read first, or assigned, or neither for sure."""
        if isinstance(node, ast.Name):
            return isinstance(node.ctx, ast.Load) if node.id == name else None
        if isinstance(node, (ast.ListComp, ast.SetComp, ast.GeneratorExp, ast.DictComp)):
            # its own variables aren't the local
            if name in assigned_names([ast.Expr(g.target) for g in node.generators]):
                return first(node.generators[0].iter)
        if isinstance(node, ast.Lambda):
            if name in {a.arg for a in ast.walk(node.args) if isinstance(a, ast.arg)}:
                return in_order([*node.args.defaults, *filter(None, node.args.kw_defaults)])
        if isinstance(node, (ast.Assign, ast.AnnAssign, ast.AugAssign)):
            targets = node.targets if isinstance(node, ast.Assign) else [node.target]
            if isinstance(node, ast.AugAssign) and first(node.target) is not None:
                return True
            return in_order([node.value, *targets])
        if isinstance(node, ast.If):
            test, ways = first(node.test), [in_order(node.body), in_order(node.orelse)]
            if test is not None or True in ways:
                return test or True
            return False if ways == [False, False] else None
        if isinstance(node, (ast.For, ast.While)):
            head = [node.iter, node.target] if isinstance(node, ast.For) else [node.test]
            used = in_order([*head, *node.body, *node.orelse])
            if used is False and loops_run and isinstance(node, ast.For):
                body = without_jumps(node.body)
                return None if body is None else in_order([node.target, *body])
            return used or None  # the body may not run
        return in_order(ast.iter_child_nodes(node))

    def in_order(nodes) -> bool | None:
        return next((f for f in map(first, nodes) if f is not None), None)

    return in_order(stmts)


def described(inst: Instance) -> str:
    """The same for two modules only if they're of the same class and sizes."""
    parts = [(described(p.inst), p.bounds) for p in inst.parts or []]
    return f"{inst.cls.name} {inst.ints} {parts}"


def kind(s: State, name: str) -> str | None:
    """What kind of value a local holds in a state, or None if it's not
    known: locals of the same kind can be joined after an `if`."""
    if name in s.locals:
        return "a list" if name in s.lists else "a shape"
    if name in s.nones:
        return "None"
    if name in s.module_locals:
        return f"a module, {described(s.module_locals[name])}"
    if name in s.config_locals:
        cfg = s.config_locals[name]
        return f"a config, {cfg.cls.name} {cfg.cls.kinds} {cfg.terms}"
    return s.value_locals.get(name)


NEGATIONS = {
    ast.Eq: ast.NotEq, ast.NotEq: ast.Eq, ast.Lt: ast.GtE, ast.GtE: ast.Lt,
    ast.Gt: ast.LtE, ast.LtE: ast.Gt, ast.Is: ast.IsNot, ast.IsNot: ast.Is,
}  # fmt: skip


def negated(test: ast.expr) -> ast.expr:
    """not test, as a test that states as much as it can."""
    if isinstance(test, ast.UnaryOp) and isinstance(test.op, ast.Not):
        return test.operand
    if isinstance(test, ast.BoolOp):
        op = ast.And() if isinstance(test.op, ast.Or) else ast.Or()
        return ast.copy_location(ast.BoolOp(op, [negated(v) for v in test.values]), test)
    if isinstance(test, ast.Compare) and len(test.ops) == 1 and type(test.ops[0]) in NEGATIONS:
        op = NEGATIONS[type(test.ops[0])]()
        return ast.copy_location(ast.Compare(test.left, [op], test.comparators), test)
    return ast.copy_location(ast.UnaryOp(ast.Not(), test), test)


def is_zero(e: ast.expr) -> bool:
    return isinstance(e, ast.Constant) and type(e.value) is int and e.value == 0


def ids(entries: list[Json]) -> set[str]:
    """The names in entries of a shape that are single dims."""
    out: set[str] = set()
    for e in entries:
        if e[0] == "Id":
            out.add(e[1])
        elif e[0] in (*ARITH.values(), "Min", "Max"):
            out |= ids(e[1:])
    return out


def about_ints(c: Json, ints: list[str]) -> bool:
    """Whether a constraint is only about the instance dims ints, with
    divisors that are instance dims (which the constructor infers positive)
    or positive numbers: so it can be stated wherever the invariant is."""

    def ok(e: Json) -> bool:
        if e[0] == "Id":
            return e[1] in ints
        if e[0] == "Int":
            return True
        if e[0] == "Div":
            divisor = e[2]
            positive = divisor[0] == "Int" and divisor[1] > 0
            return ok(e[1]) and (positive or (divisor[0] == "Id" and divisor[1] in ints))
        return e[0] in ("Add", "Sub", "Mul", "Min", "Max") and ok(e[1]) and ok(e[2])

    return ok(c[1]) and ok(c[2])


def is_super_init(s: ast.stmt) -> bool:
    """super().__init__(), with no arguments."""
    return (
        isinstance(s, ast.Expr)
        and isinstance(s.value, ast.Call)
        and not s.value.args
        and not s.value.keywords
        and isinstance(s.value.func, ast.Attribute)
        and s.value.func.attr == "__init__"
        and isinstance(s.value.func.value, ast.Call)
        and isinstance(s.value.func.value.func, ast.Name)
        and s.value.func.value.func.id == "super"
        and not s.value.func.value.args
    )


def all_args(fn: ast.FunctionDef) -> list[ast.arg]:
    a = fn.args
    args = a.posonlyargs + a.args + a.kwonlyargs + [a.vararg, a.kwarg]
    return [x for x in args if x is not None]


def returning_call(fn: ast.FunctionDef) -> ast.FunctionDef:
    """fn, where `net = Net(...)`, perhaps `net.eval()`, and then `return net` is
    `return Net(...)`."""
    *before, r = fn.body
    if isinstance(r, ast.Return) and moved_module(r.value) is not r.value:
        # return Net(...).to(device)
        fn = copy.copy(fn)
        fn.body = [*before, ast.copy_location(ast.Return(moved_module(r.value)), r)]
        return returning_call(fn)
    if not (isinstance(r, ast.Return) and isinstance(r.value, ast.Name)):
        return fn
    name = r.value.id
    while before and same_module(before[-1], name):
        before.pop()
    a = before.pop() if before else None
    if (
        isinstance(a, ast.Assign)
        and len(a.targets) == 1
        and isinstance(a.targets[0], ast.Name)
        and a.targets[0].id == name
        and isinstance(a.value, ast.Call)
    ):
        fn = copy.copy(fn)
        fn.body = [*before, ast.copy_location(ast.Return(moved_module(a.value)), a)]
    return fn


def moved_module(e: ast.expr | None) -> ast.expr | None:
    """net, for net.to(device) or net.eval()."""
    while (
        isinstance(e, ast.Call)
        and isinstance(e.func, ast.Attribute)
        and e.func.attr in SAME_MODULE
        and isinstance(e.func.value, (ast.Name, ast.Call))
    ):
        e = e.func.value
    return e


def same_module(s: ast.stmt, name: str) -> bool:
    """Whether s is like net.eval(), where net is called name."""
    e = s.value if isinstance(s, ast.Expr) else None
    return (
        isinstance(e, ast.Call)
        and isinstance(e.func, ast.Attribute)
        and e.func.attr in SAME_MODULE
        and isinstance(e.func.value, ast.Name)
        and e.func.value.id == name
    )


def returned_module(fn: ast.FunctionDef) -> ast.expr:
    """What a function that makes a module returns, over its parameters."""
    env: Env = {}
    for s in fn.body:
        if is_docstring(s) or isinstance(s, (ast.Assert, ast.Pass)):
            continue
        if isinstance(s, ast.If) and not s.orelse and all(isinstance(x, ast.Raise) for x in s.body):
            continue
        if isinstance(s, ast.Assign) and len(s.targets) == 1 and isinstance(s.targets[0], ast.Name):
            env[s.targets[0].id] = inlined(s.value, env)
            continue
        if isinstance(s, ast.Return) and isinstance(s.value, ast.Call):
            value = inlined(s.value, env)
            if sum(1 for _ in ast.walk(value)) <= MAX_INLINED:
                return value
        break
    raise FrontendError(
        f"`{fn.name}` makes a module, so it can only assign to variables, and then "
        "`return Module(...)`",
        fn,
    )


def bound_arguments(fn: ast.FunctionDef, call: ast.Call) -> Env:
    """The expression that each of fn's parameters is given in a call."""

    def error(message: str) -> FrontendError:
        return FrontendError(f"`{fn.name}` doesn't take these arguments: {message}", call)

    a = fn.args
    positional = a.posonlyargs + a.args
    if a.vararg is not None or a.kwarg is not None:
        raise error("`*args` and `**kwargs` aren't supported")
    if any(isinstance(x, ast.Starred) for x in call.args) or any(
        k.arg is None for k in call.keywords
    ):
        raise error("`*` and `**` aren't supported")
    if len(call.args) > len(positional):
        raise error("too many positional arguments")
    env: Env = {p.arg: x for p, x in zip(positional, call.args)}
    named = {p.arg for p in a.args + a.kwonlyargs}
    for k in call.keywords:
        if k.arg not in named:
            raise error(f"unexpected keyword argument `{k.arg}`")
        if k.arg in env:
            raise error(f"`{k.arg}` is given twice")
        env[k.arg] = k.value
    defaults = dict(
        zip([p.arg for p in positional[len(positional) - len(a.defaults) :]], a.defaults)
    )
    defaults |= {p.arg: d for p, d in zip(a.kwonlyargs, a.kw_defaults) if d is not None}
    for p in positional + a.kwonlyargs:
        if p.arg not in env:
            if p.arg not in defaults:
                raise error(f"missing argument `{p.arg}`")
            env[p.arg] = defaults[p.arg]
    return env


def annotated(fn: ast.FunctionDef) -> bool:
    return fn.returns is not None or any(x.annotation is not None for x in all_args(fn))


def is_docstring(s: ast.stmt) -> bool:
    return (
        isinstance(s, ast.Expr)
        and isinstance(s.value, ast.Constant)
        and isinstance(s.value.value, str)
    )


def translate(
    source: str,
    stubs: Stubs,
    filename: str = "<string>",
    without: dict[int, str | None] | None = None,
    tries: unrun.Tries | None = None,
) -> tuple[Json, Translator]:
    """The program for a module, and the translator with its errors. without has
    the lines of the top level's statements to skip, with why, or None for those
    with an error that's reported. If there are tries, it's the program for those
    (see unrun.py)."""
    t = Translator(stubs, source)
    t.tries = tries
    t.without = without or {}
    try:
        tree = ast.parse(source, filename)
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            compile(source, filename, "exec")  # finds a `break` outside a loop, and the like
    except SyntaxError as e:
        t.errors.append(Error(e.lineno or 1, None, f"syntax error: {e.msg}"))
        return {"env": [], "functions": []}, t
    without_type_names(tree)
    t.shapeless = plain.is_shapeless(tree)
    for e, wrong in vision.with_datasets(tree):
        t.errors.append(Error(e.lineno, toplevel.NAME, wrong))
    misuses, t.probabilities = kinds.find(tree, stubs)  # translating changes the tree
    t.misuses = {m.line: m for m in misuses}
    without_aliases(tree)
    without_nested(tree)
    without_tries(tree)
    if t.shapeless:
        plain.without_hints(tree)
        t.hinted = hints.infer(tree)
    return t.translate(tree), t
