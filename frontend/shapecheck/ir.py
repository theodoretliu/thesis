"""Constructors for the checker IR, encoded as JSON (see README.md).

Every IR value is a list tagged with the OCaml constructor's name, e.g.
["Id", "n"] or ["Call", "torch.matmul", [["Var", "x"], ["Var", "w"]]].
"""

from __future__ import annotations

import json
from typing import Any, Union

Json = Any
Idx = Union[str, int]  # a list index: an int parameter's name or a literal


# ---- dimension entries ----


def Id(x: str) -> Json:
    return ["Id", x]


def Int(i: int) -> Json:
    return ["Int", i]


def binop(op: str, a: Json, b: Json) -> Json:
    assert op in ("Add", "Sub", "Mul", "Div", "Min", "Max")
    return [op, a, b]


def Spread(a: str) -> Json:
    return ["Spread", a]


def Broadcast(a: str) -> Json:
    return ["Broadcast", a]


def BroadcastDim(x: str) -> Json:
    """jaxtyping's #x: one dim equal to x or 1."""
    return ["BroadcastDim", x]


def Broadcasted(names: list[str]) -> Json:
    return ["Broadcasted", names]


def Prod(a: str) -> Json:
    return ["Prod", a]


def Rank(a: str) -> Json:
    return ["Rank", a]


def Index(a: str, i: Idx) -> Json:
    return ["Index", a, i]


def names(x: Json) -> set[str]:
    """The names in dims, or in types."""
    if not isinstance(x, list):
        return set()
    own = {n for n in x[1:] if isinstance(n, str)} if x and isinstance(x[0], str) else set()
    return own.union(*map(names, x))


# ---- types and constraints ----


def Array(entries: list[Json]) -> Json:
    return ["Array", entries]


def ShapeType(entries: list[Json]) -> Json:
    """A tuple of ints used as a shape, like x.shape."""
    return ["ShapeType", entries]


def IntType() -> Json:
    return ["Int"]


def IntExpr(e: Json) -> Json:
    return ["IntExpr", e]


def Literal(i: int) -> Json:
    return ["Literal", i]


def TupleType(typs: list[Json]) -> Json:
    return ["Tuple", typs]


def Optional(t: Json) -> Json:
    """Optional[T], in a return type: None or a T."""
    return ["Optional", t]


def NoneType() -> Json:
    """None, the empty tuple: what __init__ returns."""
    return ["Tuple", []]


def signature(
    params: list[Json],
    ret: Json,
    requires: list[Json],
    exists: list[str],
    ensures: list[Json],
) -> Json:
    return {
        "params": params,
        "ret": ret,
        "requires": requires,
        "exists": exists,
        "ensures": ensures,
    }


# ---- bodies ----


def Var(x: str) -> Json:
    return ["Var", x]


def Lit(i: int) -> Json:
    return ["Lit", i]


def Call(f: str, args: list[Json]) -> Json:
    return ["Call", f, args]


def Shape(ints: list[Json]) -> Json:
    """Ints used as a shape. A Splat's ints are spliced in, and an only item
    may be a shape itself."""
    return ["Shape", ints]


def Splat(t: Json) -> Json:
    return ["Splat", t]


def Opaque(label: str, key: str | None, t: Json) -> Json:
    """An int computed from t's value in a way the checker doesn't model, like
    int(p * n). Those with the same key are the same int."""
    return ["Opaque", label, key, t]


def Each(i: str | None, x: str, shape: Json, t: Json) -> Json:
    """[t for i, x in enumerate(shape)], or [t for x in shape]."""
    return ["Each", i, x, shape, t]


def Scalar() -> Json:
    return ["Scalar"]


def Tuple(terms: list[Json]) -> Json:
    return ["Tuple", terms]


def List(terms: list[Json]) -> Json:
    """[a, b], a list of arrays of one shape, which can grow."""
    return ["List", terms]


def Append(xs: Json, x: Json) -> Json:
    """The list xs after xs.append(x)."""
    return ["Append", xs, x]


def Stacked(xs: Json) -> Json:
    """A list's arrays as one array, with a new first dim."""
    return ["Stacked", xs]


def Slice(t: Json, items: list[Json]) -> Json:
    """t[start:stop:step, i, [j], ...]: each item is [start, stop, step],
    where None is a bound left out, or one of the items below."""
    return ["Slice", t, items]


def IndexItem(i: Json) -> Json:
    """An int index, x[i], which drops the dim."""
    return ["Index", i]


def ListItem(ints: list[Json]) -> Json:
    """A list index, x[[i, j]], which keeps the dim with as many entries."""
    return ["List", ints]


def IntsItem(i: Json) -> Json:
    """An array of ints as an index, whose dims stand for the one it indexes."""
    return ["Ints", i]


def MaskItem(m: Json) -> Json:
    """An array of bools as an index, which takes as many dims as it has."""
    return ["Mask", m]


def If(cond: Json, a: Json, b: Json) -> Json:
    """a if cond else b, where cond is only known at run time: a Compare, or
    Not, And or Or of conditions, or a Truth."""
    return ["If", cond, a, b]


def Compare(op: str, a: Json, b: Json) -> Json:
    assert op in ("Lt", "Le", "Eq")
    return [op, a, b]


def Not(c: Json) -> Json:
    return ["Not", c]


def And(cs: list[Json]) -> Json:
    return ["And", cs]


def Or(cs: list[Json]) -> Json:
    return ["Or", cs]


def Truth(t: Json) -> Json:
    """Whether a value is true: an int is unless it's 0, and nothing is known of any
    other."""
    return ["Truth", t]


def NewAxis() -> Json:
    """None as an index: a new dim of size 1."""
    return ["NewAxis"]


def Rest() -> Json:
    """... as an index: the dims the other items don't take."""
    return ["Rest"]


def Let(x: str, t: Json) -> Json:
    return ["Let", x, t]


def LetAnnot(x: str, typ: Json, t: Json) -> Json:
    return ["LetAnnot", x, typ, t]


def Return(t: Json) -> Json:
    return ["Return", t]


def Unpack(names: list[str], t: Json) -> Json:
    return ["Unpack", names, t]


def Assume(c: Json) -> Json:
    """An assert: the rest of the body may assume the constraint c, whose
    names are int locals."""
    return ["Assume", c]


def Assert(cond: Json) -> Json:
    """Assume, for a condition over terms, like x.shape == (n, d)."""
    return ["Assert", cond]


def Must(cond: Json, message: str) -> Json:
    """Assert, but an error where the condition can't hold."""
    return ["Must", cond, message]


def Cond(cond: Json, body: list[Json], orelse: list[Json], names: list[str]) -> Json:
    """if cond: ... else: ..., for a test only known at run time. Afterwards
    the names are whichever the branch that ran leaves."""
    return ["Cond", cond, body, orelse, names]


def Break(names: list[str]) -> Json:
    """Leaves the enclosing loop. names is what each local the loop carries is
    called here, in the order of the loop's."""
    return ["Break", names]


def Continue(names: list[str]) -> Json:
    return ["Continue", names]


def Raise() -> Json:
    return ["Raise"]


def Never(message: str) -> Json:
    """An error, unless this point can't be reached."""
    return ["Never", message]


def Loop(carried: list[list[str]], body: list[Json]) -> Json:
    """A body that runs any number of times. carried pairs each local the body
    reassigns, before it and after it: it must keep its shape."""
    return ["Loop", carried, body]


def For(x: str, start: Json, stop: Json, carried: list[list[str]], body: list[Json]) -> Json:
    """for x in range(start, stop). carried is as for Loop, but a local may also
    grow by the same amount in each iteration."""
    return ["For", x, start, stop, carried, body]


def At(line: int, text: str, stmt: Json) -> Json:
    return ["At", line, text, stmt]


# ---- printing ----


def dumps(value: Json, width: int = 88) -> str:
    """JSON with small values kept on one line, for --dump-ir and tests."""

    def go(v: Json, indent: str) -> str:
        flat = json.dumps(v)
        if len(indent) + len(flat) <= width or not isinstance(v, (list, dict)):
            return flat
        inner = indent + "  "
        if isinstance(v, dict):
            items = [f"{inner}{json.dumps(k)}: {go(x, inner)}" for k, x in v.items()]
            return "{\n" + ",\n".join(items) + "\n" + indent + "}"
        items = [inner + go(x, inner) for x in v]
        return "[\n" + ",\n".join(items) + "\n" + indent + "]"

    return go(value, "")
