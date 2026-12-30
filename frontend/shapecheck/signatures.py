"""Signatures of Python functions, from their annotations.

User functions follow jaxtyping: shape names and Python parameter names are
separate namespaces, a name that appears only in the return type is
existential, and asserts in the body are ignored (dropping them is sound).
The exception is an int parameter: a dim with its name is its value, so
subsequent_mask(size: int) -> Bool[Tensor, "1 size size"] says what it means.

A method's signature starts with its instance's dims: the int parameters of
its class's __init__, so forward(x: "b n d_model") refers to the d_model the
module was built with. `self` itself isn't a parameter. A parameter annotated
with a module class (dropout: nn.Dropout) is likewise its instance's dims.

A class-level annotation declares an attribute's type over the instance dims
(attribute_type), and reading or assigning it is a call to a getter or a
setter of that type (attribute_signatures).

An Optional[T] parameter is either None or a T at each call, so a function
has a signature for each choice of which Optional parameters are None. A
None parameter isn't in that signature at all. Stubs may have them too.

Stubs follow the checker's own conventions: a shape may name an int
parameter (sum's `dim`), Dim["..."] is an int equal to a dim expression,
Shape["*S"] is a tuple of ints used as a shape, and asserts in the body are
preconditions, or postconditions when they mention an existential. A tuple
parameter takes a tuple or list of as many arrays, as cat's does.
"""

from __future__ import annotations

import ast
import re
from collections.abc import Callable, Iterable
from dataclasses import dataclass, field
from typing import Any

from . import ir
from .ir import Json
from .shapes import Scope, ShapeError, arith, is_int, parse_shape

# jaxtyping's dtype annotations, e.g. Float[Tensor, "b n"]
DTYPES = {
    "Shaped", "Num", "Real", "Inexact", "Integer", "Key",
    "Float", "Float16", "Float32", "Float64", "BFloat16",
    "Int", "Int8", "Int16", "Int32", "Int64",
    "UInt", "UInt8", "UInt16", "UInt32", "UInt64",
    "Complex", "Complex64", "Complex128", "Bool",
}  # fmt: skip
# array types with no shape annotation
ARRAY_TYPES = {"Tensor", "ndarray", "Array", "ArrayLike"}


class FrontendError(Exception):
    def __init__(self, message: str, node: ast.AST | None = None):
        super().__init__(message)
        self.message = message
        self.node = node
        self.line = getattr(node, "lineno", None)


class Mistake(FrontendError):
    """An error in the program, and not just something that isn't supported. At
    the top level of a file, where the rest is skipped, only these are errors."""


# a None argument, or an Optional parameter's None default. it selects a
# signature rather than being passed, so it's never in the IR
NONE: Json = ["None"]
# an argument that isn't a shape, like a torch.device, for a parameter that
# takes one: it's bound but not passed, so it's never in the IR either
OPAQUE: Json = ["Opaque"]


@dataclass
class Param:
    name: str  # the Python name, for keyword arguments
    ir_name: str
    kind: str  # "positional" (before /), "normal", "keyword" (after *), "varargs"
    default: Json | None  # a term, NONE, or None if the argument is required
    shape: bool  # Shape[...]: takes a tuple of ints, or collects *args
    optional: bool = False  # Optional[T]: None or a T
    module: Any = None  # a module class: an instance is passed as its dims
    ints: list[str] = field(default_factory=list)  # a module parameter's IR ints
    config: Any = None  # a config class: passed as its ints and flags, named by field
    # a kind of value that isn't a shape, e.g. torch.device: bound, not passed
    value: str | None = None
    # stubs: a parameter that takes a tuple or list of this many arrays, like
    # cat's, passed as that many arguments
    items: int | None = None
    fixed: bool = False  # every overload takes that many, so a tuple that's named will do
    # an Optional[int] or Optional[float] of __init__: a setting. It's always
    # passed, and this is what None is passed as (see Translator.setting)
    witness: Json | None = None
    # stubs: an int, or a tuple of two, like a size: passed as two ints, named
    # by pair_names
    pair: bool = False
    # Tuple[int, int] in a user's function, or a tuple of arrays: passed as this many
    # ints or arrays, named by item_names
    size: int | None = None
    arrays: bool = False  # whether that's what they are
    same_as: str | None = None  # stubs: the parameter whose value is the default
    strings: list[str] | None = None  # stubs: it takes one of these, and isn't passed
    whole: bool = False  # stubs: int | float, for a number that has to be whole here
    annotation: Any = None  # what it's annotated, if it's passed as it is


@dataclass
class Overload:
    sig: Json
    params: list[Param]
    # stubs: the signature for each choice of which Optional parameters are
    # None, other than none of them
    variants: dict[frozenset[str], Json] = field(default_factory=dict)
    # stubs: what's said of the values in a parameter, input.max() < n (see values.py)
    values: list[tuple[str, Json]] = field(default_factory=list)


def is_pair(ann: ast.expr | None) -> bool:
    """Whether a stub's annotation is `int | tuple[int, int]`."""
    return ann is not None and ast.unparse(ann) == "int | tuple[int, int]"


def pair_names(name: str) -> list[str]:
    """The two ints a size is passed as: its height and its width."""
    return [f"{name}_h", f"{name}_w"]


def item_names(name: str, n: int) -> list[str]:
    """The ints that a Tuple[int, int] parameter is passed as."""
    return [f"{name}[{i}]" for i in range(n)]


def ints_in(ann: ast.expr | None) -> int | None:
    """How many ints a Tuple[int, int] has, if the annotation is one."""
    if isinstance(ann, ast.Constant) and isinstance(ann.value, str):
        try:
            ann = ast.parse(ann.value, mode="eval").body
        except SyntaxError:
            return None
    elts = tuple_elements(ann)
    return len(elts) if elts and all(last_name(x) == "int" for x in elts) else None


def arrays_in(ann: ast.expr | None) -> list[ast.expr] | None:
    """The annotations in a tuple[Float[Tensor, "n"], ...] of arrays, if it's one."""
    if isinstance(ann, ast.Constant) and isinstance(ann.value, str):
        try:
            ann = ast.parse(ann.value, mode="eval").body
        except SyntaxError:
            return None
    elts = tuple_elements(ann)
    arrays = elts and all(
        isinstance(x, ast.Subscript) and last_name(x.value) in DTYPES for x in elts
    )
    return elts if arrays else None


def last_name(node: ast.expr) -> str | None:
    if isinstance(node, ast.Name):
        return node.id
    if isinstance(node, ast.Attribute):
        return node.attr
    return None


def shape_strings(fn: ast.FunctionDef) -> Iterable[str]:
    """Every string inside the function's annotations, including those of
    annotated assignments in its body."""
    anns: list[ast.expr] = []
    a = fn.args
    for arg in a.posonlyargs + a.args + a.kwonlyargs + [a.vararg, a.kwarg]:
        if arg is not None and arg.annotation is not None:
            anns.append(arg.annotation)
    if fn.returns is not None:
        anns.append(fn.returns)
    anns += [s.annotation for s in ast.walk(fn) if isinstance(s, ast.AnnAssign)]
    for ann in anns:
        for node in ast.walk(ann):
            if isinstance(node, ast.Constant) and isinstance(node.value, str):
                yield node.value


def typ_of(ann: ast.expr | None, scope: Scope, binding: bool, what: str) -> tuple[Json, bool]:
    """The IR type of an annotation, and whether it's a Shape[...] (stubs)."""
    if ann is None:
        raise FrontendError(f"{what} needs an annotation")
    if isinstance(ann, ast.Constant) and ann.value is None:
        if binding:
            raise FrontendError(f"`None` is only supported as a return type, on {what}", ann)
        return ir.NoneType(), False
    if isinstance(ann, ast.Constant) and isinstance(ann.value, str):
        # a forward reference, e.g. x: "Float[Tensor, 'n']"
        try:
            inner = ast.parse(ann.value, mode="eval").body
        except SyntaxError:
            raise FrontendError(f"can't parse the annotation of {what}", ann) from None
        return typ_of(ast.copy_location(inner, ann), scope, binding, what)
    try:
        return typ_of_ast(ann, scope, binding, what)
    except ShapeError as e:
        raise FrontendError(f"in the annotation of {what}: {e}", ann) from None


def typ_of_ast(ann: ast.expr, scope: Scope, binding: bool, what: str) -> tuple[Json, bool]:
    # a parameter's Optional is a variant per choice (see build_signature),
    # but a return type's is one type: None or a T
    inner = None if binding else optional_inner(ann)
    if inner is not None:
        if optional_inner(inner) is not None:
            raise FrontendError(f"`Optional` of an `Optional` isn't supported, on {what}", ann)
        return ir.Optional(typ_of(inner, scope, binding, what)[0]), False
    base = ann.value if isinstance(ann, ast.Subscript) else ann
    name = last_name(base)
    if not isinstance(ann, ast.Subscript):
        if name in ("int", "bool"):
            return ir.IntType(), False
        if name == "float":
            # a float broadcasts like a 0-d array
            return ir.Array([]), False
        if name in ARRAY_TYPES:
            if not binding:
                raise FrontendError(f'{what} needs a shape, e.g. Float[{name}, "n d"]', ann)
            # any shape at all
            return ir.Array([ir.Spread(scope.fresh_name())]), False
        raise FrontendError(f"unsupported annotation `{ast.unparse(ann)}` on {what}", ann)

    arg = ann.slice
    if name in ("tuple", "Tuple"):
        if binding:
            raise FrontendError(
                f"a parameter's tuple can only be of ints, like `Tuple[int, int]`, on {what}",
                ann,
            )
        elts = arg.elts if isinstance(arg, ast.Tuple) else [arg]
        if any(isinstance(e, ast.Constant) and e.value is Ellipsis for e in elts):
            raise FrontendError(f"only fixed-length tuples are supported, on {what}", ann)
        return ir.TupleType([typ_of_ast(e, scope, binding, what)[0] for e in elts]), False
    if name == "Literal":
        value = literal_int(arg)
        if value is None:
            raise FrontendError(f"only int and bool Literals are supported, on {what}", ann)
        return ir.Literal(value), False
    if name in DTYPES:
        if not (
            isinstance(arg, ast.Tuple)
            and len(arg.elts) == 2
            and isinstance(arg.elts[1], ast.Constant)
            and isinstance(arg.elts[1].value, str)
        ):
            raise FrontendError(f'expected {name}[ArrayType, "shape"] on {what}', ann)
        return ir.Array(parse_shape(arg.elts[1].value, scope, binding)), False
    if scope.stub and name in ("Dim", "Shape"):
        if not (isinstance(arg, ast.Constant) and isinstance(arg.value, str)):
            raise FrontendError(f'expected {name}["..."] on {what}', ann)
        if name == "Shape":
            return ir.ShapeType(parse_shape(arg.value, scope, binding)), True
        try:
            node = ast.parse(arg.value, mode="eval").body
        except SyntaxError:
            raise FrontendError(f"can't parse Dim[{arg.value!r}] on {what}", ann) from None
        return ir.IntExpr(arith(node, scope)), False
    raise FrontendError(f"unsupported annotation `{ast.unparse(ann)}` on {what}", ann)


def tuple_elements(ann: ast.expr | None) -> list[ast.expr] | None:
    """The types in tuple[T, U, ...], if the annotation is one."""
    if isinstance(ann, ast.Subscript) and last_name(ann.value) in ("tuple", "Tuple"):
        return list(ann.slice.elts) if isinstance(ann.slice, ast.Tuple) else [ann.slice]
    return None


def is_none(node: ast.expr) -> bool:
    return isinstance(node, ast.Constant) and node.value is None


def optional_inner(ann: ast.expr) -> ast.expr | None:
    """T, if the annotation is Optional[T], Union[T, None] or T | None."""
    if isinstance(ann, ast.Constant) and isinstance(ann.value, str):
        try:
            ann = ast.copy_location(ast.parse(ann.value, mode="eval").body, ann)
        except SyntaxError:
            return None
    if isinstance(ann, ast.Subscript) and last_name(ann.value) == "Optional":
        return ann.slice
    if isinstance(ann, ast.Subscript) and last_name(ann.value) == "Union":
        elts = ann.slice.elts if isinstance(ann.slice, ast.Tuple) else [ann.slice]
        rest = [e for e in elts if not is_none(e)]
        return rest[0] if len(elts) == 2 and len(rest) == 1 else None
    if isinstance(ann, ast.BinOp) and isinstance(ann.op, ast.BitOr):
        if is_none(ann.right):
            return ann.left
        if is_none(ann.left):
            return ann.right
    return None


def literal_strings(ann: ast.expr) -> list[str] | None:
    """The strings of Literal["a", "b"], if the annotation is one."""
    if not (isinstance(ann, ast.Subscript) and last_name(ann.value) == "Literal"):
        return None
    elts = ann.slice.elts if isinstance(ann.slice, ast.Tuple) else [ann.slice]
    if all(isinstance(e, ast.Constant) and isinstance(e.value, str) for e in elts):
        return [e.value for e in elts]
    return None


def literal_int(node: ast.expr) -> int | None:
    """The value of an int or bool literal (bools are 0 and 1), if node is one."""
    if isinstance(node, ast.Constant) and isinstance(node.value, (int, bool)):
        return int(node.value)
    if isinstance(node, ast.UnaryOp) and isinstance(node.op, ast.USub) and is_int(node.operand):
        return -node.operand.value
    return None


def default_term(node: ast.expr) -> Json | None:
    """The term a default value stands for, or None for a None default (the
    argument must then be given)."""
    if isinstance(node, ast.Constant) and node.value is None:
        return None
    value = literal_int(node)
    if value is not None:
        return ir.Lit(value)
    if isinstance(node, ast.Constant) and isinstance(node.value, float):
        return ir.Scalar()
    raise FrontendError(f"unsupported default value `{ast.unparse(node)}`", node)


def entry_names(e: Json) -> Iterable[str]:
    """The dim names an entry or constraint mentions."""
    if isinstance(e, list) and e:
        if e[0] == "Id":
            yield e[1]
        elif e[0] == "BroadcastsTo":
            return
        else:
            for x in e[1:]:
                yield from entry_names(x)


def constraints(test: ast.expr, scope: Scope) -> list[Json]:
    """The constraints an assert states, e.g. assert prod(A) == prod(B)."""
    if isinstance(test, ast.BoolOp) and isinstance(test.op, ast.And):
        return [c for v in test.values for c in constraints(v, scope)]
    if (
        isinstance(test, ast.Call)
        and last_name(test.func) == "broadcasts"
        and len(test.args) == 2
        and all(isinstance(a, ast.Name) for a in test.args)
    ):
        return [["BroadcastsTo", test.args[0].id, test.args[1].id]]
    if not isinstance(test, ast.Compare):
        raise FrontendError(f"unsupported assert `{ast.unparse(test)}`", test)
    out = []
    left = test.left
    for op, right in zip(test.ops, test.comparators):
        a, b = arith(left, scope), arith(right, scope)
        if isinstance(op, ast.Eq):
            out.append(["Eq", a, b])
        elif isinstance(op, ast.LtE):
            out.append(["Le", a, b])
        elif isinstance(op, ast.Lt):
            out.append(["Lt", a, b])
        elif isinstance(op, ast.GtE):
            out.append(["Le", b, a])
        elif isinstance(op, ast.Gt):
            out.append(["Lt", b, a])
        else:
            raise FrontendError(f"unsupported comparison in `{ast.unparse(test)}`", test)
        left = right
    return out


def ghost(name: str, part: bool = False) -> str:
    """The parameter with the largest value in the parameter name, or in parts of it
    (see values.py)."""
    return f"{name}[...].max()" if part else f"{name}.max()"


def value_constraint(test: ast.expr) -> tuple[str, ast.expr] | None:
    """The parameter that a stub's `assert x.max() < n` is about, and the test with the
    name of the largest value in it."""
    left = test.left if isinstance(test, ast.Compare) else None
    if (
        isinstance(left, ast.Call)
        and isinstance(left.func, ast.Attribute)
        and left.func.attr == "max"
        and isinstance(left.func.value, ast.Name)
        and not left.args
    ):
        name = left.func.value.id
        named = ast.copy_location(ast.Name(ghost(name), ast.Load()), left)
        return name, ast.copy_location(ast.Compare(named, test.ops, test.comparators), test)
    return None


def instance_ints(init: ast.FunctionDef | None) -> list[str]:
    """A class's instance dims: the parameters of its __init__ annotated
    `int` or `Optional[int]` (bools are flags, not dims)."""
    if init is None:
        return []
    a = init.args
    out = []
    for arg in (a.posonlyargs + a.args)[1:] + a.kwonlyargs:
        if is_pair(arg.annotation):
            out += pair_names(arg.arg)
        elif setting_type(arg.annotation) in ("int", "int?"):
            out.append(arg.arg)
    return out


def setting_type(ann: ast.expr | None) -> str | None:
    """ "int", "bool" or "float", with a "?" if the annotation is Optional,
    or None if it's something else."""
    if ann is None:
        return None
    if isinstance(ann, ast.Name):
        return ann.id if ann.id in ("int", "bool", "float") else None
    inner = optional_inner(ann)
    if isinstance(inner, ast.Name) and inner.id in ("int", "float"):
        return inner.id + "?"
    return None


# what None is passed as, for a setting: no case that tests it uses the value,
# so any will do, and 1 satisfies the usual requires (n >= 1, m % n == 0)
WITNESSES = {"int?": ir.Lit(1), "float?": ir.Scalar()}


def attribute_type(ann: ast.expr, ints: list[str], stub: bool, what: str) -> Json:
    """The type a class-level annotation declares for an attribute, e.g.
    pe: Float[Tensor, "1 max_len d_model"]. Every instance has it, so it may
    only name the instance's dims."""
    scope = Scope(stub, set(ints))
    typ, _ = typ_of(ann, scope, False, what)
    if typ[0] == "Optional":
        raise FrontendError(f"the annotation of {what} can't be `Optional`", ann)
    for a in arrays(typ):
        for name in entry_names(a[1]):
            if name not in ints:
                shown = "`_`" if name.startswith("_") else f"`{name}`"
                raise FrontendError(
                    f"the annotation of {what} can only name the instance's dims (the int "
                    f"parameters of __init__), and {shown} isn't one",
                    ann,
                )
    return typ


def build_signature(
    fn: ast.FunctionDef,
    stub: bool,
    instance: list[str] | None = None,
    init: bool = False,
    module_class: Callable[[ast.expr], Any] | None = None,
    config_class: Callable[[ast.expr], Any] | None = None,
    nones: frozenset[str] = frozenset(),
    value_kind: Callable[[ast.expr], str | None] | None = None,
    resolve: Callable[[ast.expr], Json] | None = None,
) -> tuple[Overload, Scope]:
    """The signature of fn, and the scope its body's annotations share. A
    method has an instance: its class's instance dims, which come first as
    int parameters. A method or an __init__ doesn't list `self`. An __init__
    returns None.

    module_class gives the module class an annotation names, if any, and
    config_class the config class. A config parameter is its int and bool
    fields, as int parameters named by field. nones are the Optional
    parameters that are None in this signature. value_kind gives the kind of
    value an annotation names that isn't a shape (e.g. torch.device): such a
    parameter isn't in the IR, and it may be None without being Optional.
    resolve gives the value of a {expression} in a shape, as a dim entry.
    Params lists every parameter, for binding calls."""
    a = fn.args
    if a.kwarg is not None:
        raise FrontendError("**kwargs isn't supported", fn)
    method = instance is not None or init
    if method and not (a.posonlyargs + a.args):
        raise FrontendError("a method needs a `self` parameter", fn)
    instance = instance or []
    int_params: set[str] = set(instance)
    scope = Scope(stub, resolve=resolve)
    taken = (set() if stub else names_in(shape_strings(fn))) | set(instance)

    def ir_name(name: str, typ: Json) -> str:
        # user functions keep shape names and parameter names apart, except
        # that a dim named after an int parameter is its value
        if typ[0] in ("Int", "Literal"):
            return name
        while name in taken:
            name += "'"
        return name

    positional = a.posonlyargs + a.args
    defaults: list[ast.expr | None] = [None] * (len(positional) - len(a.defaults)) + list(
        a.defaults
    )
    specs = [
        (arg, "positional" if i < len(a.posonlyargs) else "normal", d)
        for i, (arg, d) in enumerate(zip(positional, defaults))
    ][1 if method else 0 :]
    if a.vararg is not None:
        specs.append((a.vararg, "varargs", None))
    specs += [(arg, "keyword", d) for arg, d in zip(a.kwonlyargs, a.kw_defaults)]

    params: list[Param] = []
    ir_params: list[Json] = [[name, ir.IntType()] for name in instance]
    instances: list[Json] = []
    for arg, kind, default in specs:
        what = f"parameter {arg.arg}"
        if arg.arg in instance:
            raise FrontendError(
                f"parameter {arg.arg} has the name of one of the instance's dims "
                "(an int parameter of __init__)",
                arg,
            )
        ann = arg.annotation
        inner = None if ann is None else optional_inner(ann)
        same_as = default.id if stub and isinstance(default, ast.Name) else None
        if same_as is not None:
            # stride: int = kernel_size: the default is another parameter's value
            if same_as not in {p.name for p in params}:
                raise FrontendError(f"{what}'s default must be a parameter before it", arg)
            default = None
        if stub and is_pair(ann):
            lit = None if default is None else default_term(default)
            pair_default = None if lit is None else [lit, lit]
            names = pair_names(arg.arg)
            params.append(
                Param(arg.arg, arg.arg, kind, pair_default, False, pair=True, same_as=same_as)
            )
            ir_params += [[n, ir.IntType()] for n in names]
            int_params.update(names)
            continue
        strings = literal_strings(ann) if stub and ann is not None else None
        if strings is not None:
            if default is not None and default.value not in strings:
                raise FrontendError(f"{what}'s default isn't one of its strings", arg)
            chosen = None if default is None else OPAQUE
            params.append(Param(arg.arg, arg.arg, kind, chosen, False, strings=strings))
            continue
        value = None if ann is None or value_kind is None else value_kind(inner or ann)
        if value is not None:
            text = isinstance(default, ast.Constant) and isinstance(default.value, str)
            if default is not None and not is_none(default) and not (text and value == "str"):
                raise FrontendError(
                    f"{what} takes a `{value}`, so its default can only be None", arg
                )
            value_default = None if default is None else OPAQUE
            params.append(Param(arg.arg, arg.arg, kind, value_default, False, value=value))
            continue
        optional = inner is not None
        witness = None
        if optional:
            if init:
                witness = WITNESSES.get(setting_type(ann))
                if witness is None:
                    raise FrontendError(
                        "on `__init__`, only `Optional[int]` and `Optional[float]` "
                        "are supported yet",
                        arg,
                    )
                optional = False
            ann = inner
        cfg = None if ann is None or config_class is None else config_class(ann)
        if cfg is not None:
            if optional or default is not None:
                raise FrontendError(
                    f"{what} is a config, so it can't be Optional or have a default", arg
                )
            names = {x.arg for x, _, _ in specs}
            for n in cfg.passed:
                if n in int_params or n in names:
                    raise FrontendError(
                        f"{what} is a `{cfg.name}`, whose field `{n}` is a parameter already: "
                        "its fields are parameters named by field",
                        arg,
                    )
            params.append(Param(arg.arg, arg.arg, kind, None, False, config=cfg))
            ir_params += [[n, ir.IntType()] for n in cfg.passed]
            int_params.update(cfg.passed)
            continue
        if witness is not None and default is not None and is_none(default):
            default_value = witness
        elif optional and default is not None and is_none(default):
            default_value = NONE
        else:
            sized = not stub and ints_in(ann) is not None
            default_value = None if default is None or sized else default_term(default)
        cls = None if ann is None or module_class is None else module_class(ann)
        if cls is not None:
            # an instance, passed as its dims: dropout.p for Dropout's p
            if default_value is not None and default_value is not NONE:
                raise FrontendError(f"{what} is a module; its default can only be None", arg)
            ints = [f"{arg.arg}.{n}" for n in cls.ints]
            params.append(Param(arg.arg, arg.arg, kind, default_value, False, optional, cls, ints))
            if arg.arg not in nones:
                ir_params += [[n, ir.IntType()] for n in ints]
                int_params.update(ints)
                if ints:
                    instances.append(
                        {"init": cls.init, "ints": [list(p) for p in zip(cls.ints, ints)]}
                    )
            continue
        if arg.arg in nones:
            # None here: not a parameter of this signature, so its shape binds nothing
            params.append(Param(arg.arg, arg.arg, kind, default_value, False, optional))
            continue
        size = None if stub else ints_in(ann)
        if size is not None:
            names = item_names(arg.arg, size)
            if default is not None and default_value is not NONE:
                if not isinstance(default, ast.Tuple) or len(default.elts) != size:
                    raise FrontendError(f"{what}'s default must be a tuple of {size} ints", arg)
                default_value = [default_term(x) for x in default.elts]
            name = ir_name(arg.arg, ir.TupleType([]))
            params.append(
                Param(arg.arg, name, kind, default_value, False, optional=optional, size=size)
            )
            ir_params += [[n, ir.IntType()] for n in names]
            int_params.update(names)
            continue
        elts = None if stub else arrays_in(ann)
        if elts is not None:
            if default is not None and default_value is not NONE:
                raise FrontendError(
                    f"{what} is a tuple of arrays; its default can only be None", arg
                )
            name = ir_name(arg.arg, ir.TupleType([]))
            size = len(elts)
            params.append(
                Param(arg.arg, name, kind, default_value, False, optional, size=size, arrays=True)
            )
            for n, elt in zip(item_names(arg.arg, size), elts):
                ir_params.append([n, typ_of(elt, scope, True, what)[0]])
            continue
        whole = stub and ann is not None and ast.unparse(ann) == "int | float"
        if whole:
            ann = ann.left
        elts = tuple_elements(ann) if stub else None
        if elts is not None:
            # tensors: tuple[T, U] is an array parameter for each
            params.append(
                Param(arg.arg, arg.arg, kind, default_value, False, optional, items=len(elts))
            )
            for i, elt in enumerate(elts):
                typ, _ = typ_of(elt, scope, True, what)
                ir_params.append([f"{arg.arg}[{i}]", typ])
            continue
        try:
            typ, shape = typ_of(ann, scope, True, what)
        except FrontendError as e:
            e.line = e.line or arg.lineno
            raise
        if kind == "varargs" and not shape:
            raise FrontendError("*args is only supported in stubs, as *shape: Shape[...]", arg)
        name = ir_name(arg.arg, typ)
        if typ[0] in ("Int", "Literal", "IntExpr"):
            int_params.add(name)
        params.append(
            Param(
                name=arg.arg,
                ir_name=name,
                kind=kind,
                default=default_value,
                shape=shape,
                optional=optional,
                witness=witness,
                same_as=same_as,
                whole=whole,
                annotation=ann,
            )
        )
        ir_params.append([name, typ])
    scope.int_params = int_params

    if init and fn.returns is None:
        ret = ir.NoneType()
    elif not stub and module_class is not None and module_class(fn.returns) is not None:
        # the frontend keeps track of the module that a function makes
        ret = ir.NoneType()
    else:
        ret, _ = typ_of(fn.returns, scope, False, "the return type")
    # jaxtyping: a name only the return type mentions is existential
    exists: list[str] = []
    for e in (e for a in arrays(ret) for e in a[1]):
        if (
            e[0] == "Id"
            and e[1] not in scope.dims
            and e[1] not in int_params
            and e[1] not in exists
        ):
            exists.append(e[1])

    requires: list[Json] = []
    ensures: list[Json] = []
    values: list[tuple[str, Json]] = []
    if stub:
        for s in fn.body:
            if isinstance(s, ast.Expr) and isinstance(s.value, ast.Constant):
                continue  # ... or a docstring
            if isinstance(s, ast.Pass):
                continue
            if not isinstance(s, ast.Assert):
                raise FrontendError("a stub's body may only contain asserts", s)
            about = value_constraint(s.test)
            if about is not None:
                scope.int_params = int_params | {ghost(about[0])}
                for c in constraints(about[1], scope):
                    if "ignore_index" in int_params:
                        # one that's a class may be the label that's too large
                        c = ["When", ["Lt", ir.Id("ignore_index"), ["Int", 0]], c]
                    values.append((about[0], c))
                scope.int_params = int_params
                continue
            try:
                cs = constraints(s.test, scope)
            except ShapeError as e:
                raise FrontendError(str(e), s) from None
            for c in cs:
                mentions_exists = any(x in exists for x in entry_names(c))
                (ensures if mentions_exists else requires).append(c)

    sig = ir.signature(ir_params, ret, requires, exists, ensures)
    if instances:
        sig["instances"] = instances
    return Overload(sig=sig, params=params, values=values), scope


def attribute_signatures(ints: list[str], typ: Json) -> tuple[Json, Json]:
    """An attribute of declared type typ, as functions of an instance's dims:
    reading it gives a typ, and assigning it checks the value is one."""
    params = [[n, ir.IntType()] for n in ints]
    getter = ir.signature(params, typ, [], [], [])
    setter = ir.signature(params + [[ATTRIBUTE_VALUE, typ]], ir.NoneType(), [], [], [])
    return getter, setter


# the setter's parameter for the value assigned; not a Python name, so it
# can't clash with an instance dim
ATTRIBUTE_VALUE = "(value)"


def arrays(typ: Json) -> Iterable[Json]:
    """The array types in a type, including a tuple's elements."""
    if typ[0] in ("Array", "ShapeType"):
        yield typ
    elif typ[0] == "Tuple":
        for t in typ[1]:
            yield from arrays(t)


def names_in(strings: Iterable[str]) -> set[str]:
    return {m for s in strings for m in re.findall(r"[A-Za-z_][A-Za-z0-9_]*", s)}
