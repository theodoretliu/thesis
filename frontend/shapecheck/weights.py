"""The dtype of each network's weights, which net.half() and net.to(dtype) change.

    net = Net()       # float32
    net.half()        # and now float16, by whatever name it's called
    net(x)            # so x must be too

Each network that a file makes has an identity: the call that made it, and the calls
that led there. The weights are kept by identity, as the statements are gone through, so
other = net is the same one, and make() twice gives two. Where a conversion may not have
run, as in an `if`, the weights have both dtypes. Where it isn't known what's converted,
nothing is known about any (`converts`)."""

from __future__ import annotations

import ast
from collections.abc import Iterator
from dataclasses import replace
from functools import reduce
from typing import Any

from .elements import DEFAULT, FLOATS, Elements, said
from .signatures import last_name as last

CONVERTS = {"double", "half", "bfloat16", "to", "type"}
# in the names of other libraries' functions that convert the networks they're given
MAY_CONVERT = ("prepare", "convert", "half", "float", "fp16", "bf16", "dtype", "cast", "precision")
MAY_CONVERT += ("quantize", "kbit", "initialize", "wrap", "to_")
SAME = frozenset({"the same"})  # what x.to(device) converts to
PART = "part"


def part_of(net: Any, inner: Any) -> Any:
    """A network that's in another, which is converted along with it."""
    if inner is None or inner.tag != "network":
        return inner
    made = getattr(net, "made", None) if net.tag == "network" else None
    if made is not None and made[0] != PART:
        made = (PART, made)
    return replace(inner, made=made)


def identities(k: Any) -> Iterator[Any]:
    """Those of the networks in a value."""
    if k is None:
        return
    if k.tag == "network" and k.made is not None:
        yield k.made[1] if k.made[0] == PART else k.made
    if k.tag == "tuple":
        for x in k.of or ():
            yield from identities(x)


class Weights:
    """The part of kinds.Flow that's about converted networks."""

    def start_weights(
        self, nodes: list[ast.AST], classes: list[ast.AST], functions: list[ast.AST]
    ) -> None:
        self.converts = False  # whether some network may be converted, and not which
        self.unsure_float = False  # whether one may be converted back
        self.changed: dict[Any, Elements] = {}  # the weights now, if they aren't float32
        self.ever: dict[Any, Elements] = {}  # and all that they have been
        self.by: dict[Any, Elements] = {}  # what each has been converted to
        self.held: set[Any] = (
            set()
        )  # networks that something else may have, or that may have others
        self.uncertain = 0  # whether this may not run
        self.context: Any = None  # the function that's gone through by itself
        self.sites: list[ast.AST] = []  # the calls that led here
        self.creates: list[bool] = []  # whether each of those makes a network
        self.in_classes = {n for c in classes for n in ast.walk(c)}
        self.conversion_calls = [
            n
            for n in nodes
            if isinstance(n, ast.Call)
            and isinstance(n.func, ast.Attribute)
            and n.func.attr in CONVERTS | {"float"}
        ]
        # for each x.double(), whether x is an array, by whether a call is followed
        self.conversions: dict[ast.AST, dict[bool, set[bool]]] = {}
        self.followed: set[ast.AST] = set()  # the functions that some call is followed into
        named = {n.id for n in nodes if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Load)}
        named |= {n.attr for n in nodes if isinstance(n, ast.Attribute)}
        # those that nothing here calls, so they convert none of the file's networks
        self.unused = {f for f in functions if f.name not in named and not f.decorator_list}

    # ---- identities ----

    def identity(self, e: ast.AST) -> Any:
        """That of what a call makes. One in a loop makes more than one."""
        self.creates = [True] * len(self.creates)
        if self.loops:
            return None
        made = (self.context, *self.sites, e)
        self.changed = {k: v for k, v in self.changed.items() if k != made}
        return made

    def hold(self, *kinds: Any) -> None:
        for k in kinds:
            self.held.update(identities(k))

    # ---- conversions ----

    def converted_network(self, e: ast.Call, net: Any, to: Elements) -> None:
        """net.to(dtype), where `to` is None if it isn't known."""
        if to == SAME:
            return
        if to is not None and not to & FLOATS and not any(x.startswith("complex") for x in to):
            what = f"{self.shown(e.func.value)} is {net.said()}, whose weights can't be {said(to)}"
            self.wrong(e, what)
            return
        if net.tag != "network" or net.made is None or e in self.in_classes:
            self.converts = True
            return
        whole = net.made[0] != PART
        self.set_weights(net.made if whole else net.made[1], to, whole)

    def set_weights(self, made: Any, to: Elements, whole: bool) -> None:
        """Notes that the weights have been converted, or some of them."""
        self.by[made] = None if to is None else union(self.by.get(made, frozenset()), to)
        now = made[0] is self.context
        if whole and now and not self.uncertain and self.loops == self.firsts:
            self.changed = {**self.changed, made: to}
        else:
            self.changed = {**self.changed, made: union(self.changed.get(made, DEFAULT), to)}
        self.ever[made] = union(self.ever.get(made, DEFAULT), to)

    def lose(self, *kinds: Any) -> None:
        """Forgets the weights of the networks in some values."""
        for k in kinds:
            for made in identities(k):
                self.set_weights(made, None, True)

    def either(self, *ways: dict[Any, Elements]) -> None:
        """Goes on after code that may have run in one of a few ways."""
        self.changed = {
            made: reduce(union, [way.get(made, DEFAULT) for way in ways])
            for made in {made for way in ways for made in way}
        }

    def weights_of(self, net: Any) -> Elements:
        """The dtypes that a network's weights may have."""
        if self.converts or self.mixed or self.default != DEFAULT:
            return None
        made = net.made if net.tag == "network" else None
        if made is not None and made[0] == PART:
            made = made[1]
        if made is None:
            out = DEFAULT
        elif made[0] is self.context:
            out = self.changed.get(made, DEFAULT)
        else:  # one of the top level's, whenever this function runs
            out = self.ever.get(made, DEFAULT)
        others = [to for other, to in self.by.items() if other != made]
        if others and (made is None or made in self.held):
            for to in others:
                out = union(out, to)
            out = union(out, DEFAULT)
        return union(out, DEFAULT) if self.unsure_float and self.by else out

    def state(self) -> tuple:
        """What the results of a call depend on, besides its arguments."""
        where = (self.context, bool(self.uncertain), bool(self.loops), bool(self.firsts))
        return (*where, frozenset(self.changed.items()))

    # ---- what's converted that isn't known ----

    def conversion(self, e: ast.Call, array: bool) -> None:
        """Notes whether x is an array in x.double(), for each call that's followed."""
        self.conversions.setdefault(e, {}).setdefault(bool(self.called), set()).add(array)

    def settle_conversions(self) -> None:
        """Looks for an x.double() that may be of any network. In a function that's
        called, what it's given says, and there's none if no call gets to it. One that
        wasn't reached at all isn't known."""
        followed = {n for f in self.followed | self.unused for n in ast.walk(f)}
        for e in self.conversion_calls:
            by = self.conversions.get(e)
            if by is None:
                unknown = not only_moves(e)
            else:
                unknown = False in by.get(True, () if e in followed else by.get(False))
            if unknown and e.func.attr == "float":
                self.unsure_float = True
            elif unknown:
                self.converts = True


def union(a: Elements, b: Elements) -> Elements:
    return None if a is None or b is None else a | b


def only_moves(e: ast.Call) -> bool:
    """Whether x.to(...) is to a device, by how it's written."""
    if e.func.attr not in ("to", "type"):
        return False
    given = [*e.args, *(k.value for k in e.keywords if k.arg not in ("non_blocking", "copy"))]
    return all(
        "device" in (last(a) or "")
        or isinstance(a, ast.Constant)
        and isinstance(a.value, str)
        and "Tensor" not in a.value
        for a in given
    )
