"""einops patterns and einsum equations, as signatures.

`rearrange(x, "b (h d) -> h b d", h=8)` has a type that its pattern spells
out: x is b by some multiple of 8, and the result is 8 by b by the quotient.
So a call is checked like one to a stub whose signature is made from the
pattern, over int parameters for the axes given lengths:

    b, h, d_in    an axis                    Id
    (h d)         a product of axes          in the result, Mul; in an argument,
                                             a dim that must be that product
    ...           any run of dims            Spread
    1             a dim of size 1            Int
    3             a new dim, or one reduced  Int

At most one axis of a group in an argument can have no length given: it's the
dim over the others' product, which must divide it.
"""

from __future__ import annotations

import math
import re
from dataclasses import dataclass

from . import ir
from .ir import Json
from .signatures import Overload, Param

AXIS = re.compile(r"[A-Za-z][A-Za-z0-9_]*\Z")
REST = "..."

# the functions a call to which is checked against its pattern, with the
# argument the pattern is: einsum(x, y, pattern) has it last
FUNCTIONS = {
    "einops.rearrange": 1,
    "einops.repeat": 1,
    "einops.reduce": 1,
    "einops.einsum": -1,
    "torch.einsum": 0,
}
REDUCTIONS = ("min", "max", "sum", "mean", "prod", "any", "all")


class PatternError(Exception):
    pass


@dataclass
class Group:
    """One dim of a pattern: the product of its axes. `h` is a group of one,
    and `1` or `()` of none. An axis is a name, a number or `...`; the last
    is a run of dims where it's not in parentheses."""

    axes: list[str | int]
    bare: bool  # not in parentheses


def parse(side: str) -> list[Group]:
    """One side of an einops pattern."""
    if re.search(r"\.", side.replace(REST, "")):
        raise PatternError("a `.` is only part of an ellipsis, `...`")
    out: list[Group] = []
    group: Group | None = None  # the parentheses open
    for tok in re.findall(r"\(|\)|\.\.\.|[^\s().]+", side):
        if tok == "(":
            if group is not None:
                raise PatternError("parentheses can't be nested")
            group = Group([], False)
        elif tok == ")":
            if group is None:
                raise PatternError("unbalanced parentheses")
            out.append(group)
            group = None
        else:
            axis: str | int = tok
            if tok.isdecimal():
                axis = int(tok)
                if axis == 0:
                    raise PatternError("an axis can't have length 0")
            elif tok != REST and (not AXIS.match(tok) or tok.endswith("_")):
                raise PatternError(f"`{tok}` isn't an axis name")
            if group is not None:
                group.axes.append(axis)
            else:
                out.append(Group([axis], True))
    if group is not None:
        raise PatternError("unbalanced parentheses")
    return out


def names(side: list[Group]) -> list[str]:
    """The axes named on a side, and `...`, in order."""
    return [a for g in side for a in g.axes if isinstance(a, str)]


def sides(pattern: str) -> tuple[str, str]:
    parts = pattern.split("->")
    if len(parts) != 2:
        raise PatternError("a pattern has one `->`")
    return parts[0], parts[1]


def distinct(axes: list[str]) -> None:
    for a in axes:
        if axes.count(a) > 1:
            raise PatternError(f"`{a}` is there twice on one side")


def product(factors: list[Json]) -> Json:
    out = factors[0] if factors else ir.Int(1)
    for f in factors[1:]:
        out = ir.binop("Mul", out, f)
    return out


def only_permutes(pattern: str) -> bool:
    """Whether a rearrange pattern reorders the axes and merges none, so the
    result is the same memory in another order."""
    left, right = map(parse, sides(pattern))
    return names(left) != names(right) and all(g.bare for g in right)


def rearrangement(f: str, pattern: str, lengths: list[str], nonempty: bool = False) -> Overload:
    """The signature of einops's rearrange, repeat or reduce for a pattern,
    with these axes given as keyword arguments. nonempty is whether what's
    reduced must have an entry, as for a max."""
    left, right = map(parse, sides(pattern))
    before, after = names(left), names(right)
    distinct(before)
    distinct(after)
    if any(REST in g.axes and not g.bare for g in left):
        raise PatternError("`...` can't be in parentheses on the left")
    if REST in after and REST not in before:
        raise PatternError("`...` is only on the right")
    for a in after:
        if a not in before and f != "repeat":
            raise PatternError(f"`{a}` is only on the right")
        if a not in before and a not in lengths:
            raise PatternError(f"the new axis `{a}` needs a length, e.g. `{a}=2`")
    for a in before:
        if a not in after and f != "reduce":
            raise PatternError(f"`{a}` is only on the left")
    for a in lengths:
        if a not in before + after:
            raise PatternError(f"the pattern has no axis `{a}`")
    for side, ok in [(left, f == "reduce"), (right, f == "repeat")]:
        if not ok and any(isinstance(a, int) and a != 1 for g in side for a in g.axes):
            raise PatternError("a number other than 1 is only for an axis repeated or reduced")

    # each axis's length. every axis given one is an int parameter
    size: dict[str, Json] = {a: ir.Id(a) for a in lengths}
    entries: list[Json] = []
    requires: list[Json] = [["Le", ir.Int(1), size[a]] for a in lengths]
    for g in left:
        if g.axes == [REST]:
            entries.append(ir.Spread(REST))
            size[REST] = ir.Prod(REST)
            continue
        if g.bare and isinstance(g.axes[0], str):
            entries.append(size.setdefault(g.axes[0], ir.Id(g.axes[0])))
            continue
        if all(isinstance(a, int) for a in g.axes):
            entries.append(ir.Int(math.prod(g.axes)))
            continue
        dim = ir.Id("(" + " ".join(map(str, g.axes)) + ")")
        entries.append(dim)
        known = [ir.Int(a) for a in g.axes if isinstance(a, int)]
        known += [size[a] for a in g.axes if a in size]
        rest = [a for a in g.axes if isinstance(a, str) and a not in size]
        if len(rest) > 1:
            raise PatternError(
                f"`{dim[1]}` needs the lengths of all its axes but one: "
                + " or ".join(f"`{a}`" for a in rest)
            )
        if rest:
            size[rest[0]] = ir.binop("Div", dim, product(known)) if known else dim
            known.append(size[rest[0]])
        requires.append(["Eq", product(known), dim])

    if nonempty:
        gone = [size[a] for a in before if a not in after]
        requires += [["Le", ir.Int(1), d] for d in gone]

    result: list[Json] = []
    for g in right:
        if g.bare and g.axes == [REST]:
            result.append(ir.Spread(REST))
        else:
            result.append(product([ir.Int(a) if isinstance(a, int) else size[a] for a in g.axes]))
    sig = ir.signature(
        [["x", ir.Array(entries)]] + [[a, ir.IntType()] for a in lengths],
        ir.Array(result),
        requires,
        [],
        [],
    )
    params = [Param(a, a, "keyword", None, False) for a in lengths]
    return Overload(sig, [Param("x", "x", "positional", None, False), *params])


def contraction(operands: list[list[str]], result: list[str]) -> Overload:
    """The signature of an einsum, given each operand's axes. Those runs of
    dims that `...` stands for broadcast."""
    distinct(result)
    for axes in operands:
        if axes.count(REST) > 1:
            raise PatternError("`...` is there twice in one operand")
    params = []
    for i, axes in enumerate(operands):
        entries = [ir.Spread(f"{REST}{i + 1}") if a == REST else ir.Id(a) for a in axes]
        params.append([f"operand {i + 1}", ir.Array(entries)])
    runs = [f"{REST}{i + 1}" for i, axes in enumerate(operands) if REST in axes]
    out: list[Json] = []
    for a in result:
        if not any(a in axes for axes in operands):
            raise PatternError(f"`{a}` is only on the right")
        if a != REST:
            out.append(ir.Id(a))
        else:
            out.append(ir.Spread(runs[0]) if len(runs) == 1 else ir.Broadcasted(runs))
    sig = ir.signature(params, ir.Array(out), [], [], [])
    return Overload(sig, [Param(x, x, "positional", None, False) for x, _ in params])


def einops_einsum(pattern: str) -> Overload:
    def axes(side: str) -> list[str]:
        groups = parse(side)
        if any(not g.bare or isinstance(g.axes[0], int) for g in groups):
            raise PatternError("einsum takes only names and `...`")
        return names(groups)

    left, right = sides(pattern)
    return contraction([axes(s) for s in left.split(",")], axes(right))


def torch_einsum(equation: str) -> Overload:
    """Axes are single letters. With no `->`, the result has those that are
    there once, in alphabetical order, after any `...`."""

    def axes(side: str) -> list[str]:
        out = re.findall(r"\.\.\.|\S", side)
        for a in out:
            if a != REST and not re.fullmatch("[A-Za-z]", a):
                raise PatternError(f"`{a}` isn't a letter")
        return out

    left, *right = equation.split("->")
    if len(right) > 1:
        raise PatternError("an equation has at most one `->`")
    operands = [axes(s) for s in left.split(",")]
    if right:
        return contraction(operands, axes(right[0]))
    every = [a for xs in operands for a in xs]
    once = sorted(a for a in set(every) if a != REST and every.count(a) == 1)
    return contraction(operands, [REST] * (REST in every) + once)
