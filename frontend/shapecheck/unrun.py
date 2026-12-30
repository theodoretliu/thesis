"""Networks that a file defines and never runs, like the ones in most `model.py` files.

Nothing says what such a network is given. So it's tried on several inputs, chosen from
the layers that it has: a batch of images of any size for one with an nn.Conv2d(3, ...),
of tokens for one with an nn.Embedding, and so on. Each try is a function of its own:

    def ResNet50_try(x: Float[Tensor, "b c h w"]) -> None:
        assert x.shape[1] == 3 and x.shape[2] % 32 == 0 and ...
        net = ResNet50()
        net(x)

If one of them checks, the network is fine. If none does, that may only be because it
takes something else, so it's not an error. It's one if the try that gets the furthest
ends where two layers don't fit each other: where a size that one of them has by itself
is given to another that needs a different one. The checker knows which errors those are
(see `Fixed` in checker/src/typing.ml), and they're there whatever the input is.

A network whose constructor needs arguments, like Net(input_size, hidden_size), is made
in a few ways, with numbers that stand for any (see `Size` in build.py):

    def Net_try(x: Float[Tensor, "b c"], input_size: int, hidden_size: int) -> None:
        assert input_size == 64 and hidden_size == 128 and x.shape[1] == 64
        net = Net(input_size, hidden_size)
        net(x)

What's asserted isn't part of any size, so 2 * hidden_size given to a layer that needs
hidden_size is an error whatever it is, and 128 given to one that needs input_size isn't.
"""

from __future__ import annotations

import ast
import re
from collections.abc import Callable
from dataclasses import dataclass, field, replace
from typing import Any

from . import build, toplevel

MAX_TRIES = 8  # for each network, before trying other sizes
MAX_TRIES_EACH = 4  # for each way to make one that needs arguments
MAX_NETWORKS = 12
IMAGES = {"Conv2d", "ConvTranspose2d", "BatchNorm2d", "InstanceNorm2d"}
SIGNALS = {"Conv1d", "ConvTranspose1d"}
VECTORS = {"Linear", "BatchNorm1d", "LayerNorm", "RNN", "GRU", "LSTM"}
USUAL = 2  # how many of these are tried before the others
SIZES = {"image": (32, 28, 224, 64, 96, 128, 256, 299, 84, 16), "length": (16, 1, 8, 32, 64, 128)}


@dataclass(frozen=True)
class Try:
    """A network, and what it's given: the names of the input's dims, with what's
    assumed of them. any has the ones that are free."""

    network: str
    dims: str
    known: tuple[tuple[int, int], ...]  # the dims that are a number, or stand for one
    free: tuple[int, ...] = ()
    kind: str = "image"  # what the free ones are
    tokens: bool = False
    usual: bool = True  # whether it's one of those to start with
    of: str = ""  # its class, if it's made with arguments that aren't known
    given: tuple[tuple[str, float], ...] = ()  # those, with what's assumed of them
    form: str = ""  # what it's like, for any arguments
    any: bool = False  # nothing is assumed of them, which is for what an error says

    def group(self) -> str:
        """What the tries that it's one of are for."""
        return self.of or self.network

    def name(self) -> str:
        sizes = dict(self.known)
        shape = ", ".join(str(sizes.get(i, d)) for i, d in enumerate(self.dims.split()))
        return f"{self.network}([{shape}]{' of ints' if self.tokens else ''})"

    def sized(self) -> list[Try]:
        """The same, with numbers for the free ones."""
        out = []
        for k, n in enumerate(SIZES.get(self.kind, ())):
            known = (*self.known, *((i, n) for i in self.free))
            out.append(replace(self, known=known, free=(), kind="", usual=k < USUAL))
        return out

    def tests(self) -> list[str]:
        tests = [f"{x} == {v!r}" for x, v in self.given if isinstance(v, int) and not self.any]
        for i, n in self.known:
            of = build.arguments_in(n.expr) if self.any and isinstance(n, build.Size) else {}
            code = ast.unparse(n.expr) if of and of.keys() <= dict(self.given).keys() else n
            tests.append(f"x.shape[{i}] == {code}")
        if self.kind == "image":  # many networks halve them a few times
            for i in self.free:
                tests += [f"x.shape[{i}] % 32 == 0", f"x.shape[{i}] >= 224"]
        return tests

    def function(self, line: int) -> ast.FunctionDef:
        body = "\n    ".join(
            [f"assert {t}" for t in self.tests()]
            + [f"net = NET({', '.join(x for x, _ in self.given)})", "net(x)"]
        )
        annotation = f'{"Int" if self.tokens else "Float"}[Tensor, "{self.dims}"]'
        more = "".join(f", {x}: {'int' if isinstance(v, int) else 'float'}" for x, v in self.given)
        fn = ast.parse(f"def f(x: {annotation}{more}) -> None:\n    {body}\n").body[0]
        fn.name = self.name()
        for n in ast.walk(fn):
            if isinstance(n, ast.Name) and n.id == "NET":
                n.id = self.network
            if hasattr(n, "lineno"):
                n.lineno = n.end_lineno = line
        return fn


@dataclass
class Tries:
    """What a file's second translation is for: which networks have run already, and the
    tries, which it finds if there are none yet."""

    ran: set[str]
    tries: list[Try] = field(default_factory=list)


VARIANTS = 4  # how many ways each network that needs arguments is made
GIVE_UP = 8  # the arguments that it may need
CONFIGS = {"config", "cfg", "conf", "args", "opt", "hparams", "hps", "params"}
# an argument's value by a part of its name, in each of the ways. any other is a size
COUNTS: list[tuple[tuple[str, ...], tuple[Any, Any]]] = [
    (("drop", "prob"), (0.1, 0.1)),
    (("head", "layer", "depth", "block", "group", "expan", "mult", "factor"), (2, 1)),
    (("num_l", "n_l", "patch", "repeat"), (2, 1)),
    (("rate", "ratio", "eps", "alpha", "momentum", "slope", "scale", "theta"), (0.5, 0.25)),
    (("bias", "use_", "is_", "with_", "bidirectional", "downsample"), (False, True)),
    (("kernel",), (3, 1)),
    (("stride", "dilation"), (1, 2)),
    (("pad",), (1, 0)),
]
SIZED = {"block_size", "n_layer_size"}  # these are sizes, for all that


def guess(way: int, count: list[int], name: str) -> Any:
    """What an argument may be. Sizes are all the same, or all different: a network may
    need that some of them are."""
    low = name.lower()
    if low == "p":
        return 0.1
    if low not in SIZED and not low.endswith(("_size", "_dim")) or "kernel" in low:
        for parts_, values in COUNTS:
            if any(x in low for x in parts_):
                return values[way // 2]
    count[0] += 1
    return 64 * (1 if way % 2 == 0 else count[0])


def argument(p: ast.arg, way: int, count: list[int], classes: set[str]) -> Any:
    """What to make a network with for one that it needs, or None."""
    kind = "" if p.annotation is None else ast.unparse(p.annotation).strip("'\"")
    if kind.rpartition(".")[2] in classes or not kind and p.arg in CONFIGS:
        return build.Config(p.arg, lambda name: guess(way, count, name))
    if kind not in ("", "int", "float", "bool"):
        return None
    v = guess(way, count, p.arg)
    if kind == "bool" or not kind and isinstance(v, bool):
        return way >= 2
    if kind == "float":
        v = v if isinstance(v, float) else 0.5
    elif kind == "int" and type(v) is not int:
        v = 2
    return build.unknown(f"{p.arg}_" if p.arg in ("x", "net", "self") else p.arg, v)


def made_with_arguments(tree: ast.Module) -> list[ast.stmt]:
    """Calls of each class whose constructor needs arguments, with some that stand for any."""
    classes = {s.name for s in tree.body if isinstance(s, ast.ClassDef)}
    out: list[ast.stmt] = []
    for s in tree.body:
        init = next(
            (m for m in getattr(s, "body", ()) if getattr(m, "name", None) == "__init__"), None
        )
        if not isinstance(s, ast.ClassDef) or not isinstance(init, ast.FunctionDef):
            continue
        a = init.args
        positional = [*a.posonlyargs, *a.args][1:]
        needed = positional[: len(positional) - len(a.defaults)]
        needed += [p for p, d in zip(a.kwonlyargs, a.kw_defaults) if d is None]
        if not 0 < len(needed) <= GIVE_UP or not takes_one(s):
            continue
        for way in range(VARIANTS):
            count = [0]
            values = [argument(p, way, count, classes) for p in needed]
            if None in values:
                break
            given = [ast.keyword(p.arg, ast.Constant(v)) for p, v in zip(needed, values)]
            call = ast.Call(ast.Name(s.name, ast.Load()), [], given)
            call.asked = True
            out.append(build.at(ast.Expr(call), s))
    return out


def made_by_default(tree: ast.Module) -> list[ast.stmt]:
    """A call of each class that the file never makes, if it takes no arguments."""
    used = {
        n.id
        for s in tree.body
        for n in ast.walk(s)
        if isinstance(n, ast.Name) and n.id != getattr(s, "name", None)
    }
    out = []
    for s in tree.body:
        if isinstance(s, ast.ClassDef) and s.name not in used:
            init = next((m for m in s.body if getattr(m, "name", None) == "__init__"), None)
            a = init.args if isinstance(init, ast.FunctionDef) else None
            if a is not None:
                positional = [*a.posonlyargs, *a.args]
                if len(positional) - len(a.defaults) > 1 or None in a.kw_defaults:
                    continue
            call = ast.Call(ast.Name(s.name, ast.Load()), [], [])
            out.append(build.at(ast.Expr(call), s))
    return out


def layers(
    cls: ast.ClassDef, new: dict[str, ast.ClassDef], qualname: Callable, depth: int = 0
) -> list[tuple[str, int]]:
    """The layers that it makes, in order, each with the size that it takes."""
    init = next((m for m in cls.body if getattr(m, "name", None) == "__init__"), None)
    out: list[tuple[str, int]] = []
    todo: list[ast.AST] = [] if init is None else list(reversed(init.body))
    while todo:
        n = todo.pop()
        if isinstance(n, ast.Call):
            if isinstance(n.func, ast.Name) and n.func.id in new and depth < 8:
                out += layers(new[n.func.id], new, qualname, depth + 1)
                continue
            name = (qualname(n.func) or "").rpartition(".")
            size = n.args[0] if n.args else None
            for k in n.keywords:
                if k.arg in ("in_channels", "in_features", "num_embeddings", "input_size"):
                    size = k.value
            n_ = getattr(size, "number", None)  # what's computed from arguments
            if n_ is None and isinstance(size, ast.Constant) and type(size.value) is int:
                n_ = size.value
            if name[0] == "torch.nn" and isinstance(n_, int):
                out.append((name[2], n_))
        todo += reversed(list(ast.iter_child_nodes(n)))
    return out


def inputs(network: str, found: list[tuple[str, int]]) -> list[Try]:
    out: list[Try] = []
    for kind, n in dict.fromkeys(found):
        if kind in IMAGES:
            out.append(Try(network, "b c h w", ((1, n),), (2, 3)))
        elif kind in SIGNALS:
            out.append(Try(network, "b c t", ((1, n),), (2,)))
        elif kind == "Embedding":
            out.append(Try(network, "b t", (), (1,), "length", True))
        elif kind in VECTORS:
            for c in (1, 3):  # an image that's flattened first
                side = round((n / c) ** 0.5)
                if side >= 8 and c * side * side == n:
                    out.append(Try(network, "b c h w", ((1, c), (2, side), (3, side))))
            out.append(Try(network, "b c", ((1, n),)))
            out.append(Try(network, "b t c", ((2, n),), (1,), "length"))
    return list(dict.fromkeys(out))[:MAX_TRIES]


def takes_one(cls: ast.ClassDef) -> bool:
    """Whether its forward needs just one argument."""
    fn = next((m for m in cls.body if getattr(m, "name", None) == "forward"), None)
    if not isinstance(fn, ast.FunctionDef) or fn.decorator_list or None in fn.args.kw_defaults:
        return False
    positional = [*fn.args.posonlyargs, *fn.args.args]
    return len(positional) > 1 and len(positional) - len(fn.args.defaults) <= 2


def program(
    tree: ast.Module, builder: build.Builder, qualname: Callable, todo: Tries
) -> ast.Module:  # fmt: skip
    """The file's definitions, with a function for each try, and no script."""
    new = builder.new
    within = {
        name: {n.id for n in ast.walk(c) if isinstance(n, ast.Name) and n.id in new}
        for name, c in new.items()
    }

    def parts(name: str) -> set[str]:
        out, more = set(), [name]
        while more:
            x = more.pop()
            if x not in out:
                out.add(x)
                more += within.get(x, ())
        return out

    if not todo.tries:
        inner = set().union(*within.values()) if within else set()
        # the smallest network of each kind: ResNet101 has the layers that ResNet50 has
        known = {builder.origin.get(x, x) for x in todo.ran}
        asked = {x for xs in builder.asked.values() for x in xs}
        tops = [x for x in new if x not in inner | asked | todo.ran and takes_one(new[x])]
        found = {x: layers(new[x], new, qualname) for x in tops}
        count = 0
        for x in sorted(tops, key=lambda x: len(found[x])):
            of = {builder.origin[p] for p in parts(x)}
            if of <= known or count >= MAX_NETWORKS:
                continue
            count += 1
            known |= of
            todo.tries += inputs(x, found[x])
        # those that need arguments: the ones that no other uses first, which have the most
        for cls, xs in sorted(builder.asked.items(), key=lambda c: -len(parts(c[1][0]))):
            if cls in known or count >= MAX_NETWORKS:
                continue
            count += 1
            for x in dict.fromkeys(xs):
                given = tuple(builder.given[x].items())
                for t in inputs(x, layers(new[x], new, qualname))[:MAX_TRIES_EACH]:
                    todo.tries.append(replace(t, of=cls, given=given, form=builder.forms[x]))
                    known |= {builder.origin[p] for p in parts(x)}
    body = [s for s in tree.body if isinstance(s, toplevel.DEFINITIONS)]
    body += [t.function(new[t.network].lineno) for t in todo.tries if t.network in new]
    out = ast.Module(body, [])
    return out


def assertions(body: list[Any]) -> int:
    """How many statements a try starts with that are for what it asserts."""
    n = 0
    for s in body:
        inner = s[3] if s[0] == "At" else s
        if inner[0] != "Assume" and not (inner[0] == "Let" and inner[1].startswith("(x.shape")):
            break
        n += 1
    return n


def outcome(
    functions: list[dict[str, Any]], results: list[dict[str, Any]], tries: list[Try]
) -> tuple[list[Try], dict[str, tuple[Try, str]], list[str]]:
    """What to try next, each network that always fails, with a try and its error, and
    those that work."""
    by = {r["name"]: r for r in results}
    # how far each got is in statements, without those for its own asserts
    asserts = {f["name"]: assertions(f["body"] or []) for f in functions}

    def reached(t: Try) -> int:
        return by[t.name()]["steps"] - asserts[t.name()]

    more: list[Try] = []
    wrong, fine = {}, []
    for group in dict.fromkeys(t.group() for t in tries):
        rs = [(t, by[t.name()]) for t in tries if t.group() == group and t.name() in by]
        if any(r["error"] is None for _, r in rs):
            fine.append(group)
        if not rs or group in fine:
            continue
        # networks of the same form only differ in numbers, so if one of them fails like
        # that, all do. each form must, and in the same line
        always: dict[str, tuple[Try, str]] = {}
        next_: list[Try] = []
        for network in dict.fromkeys(t.network for t, _ in rs):
            mine = [(t, r) for t, r in rs if t.network == network]
            furthest = max(reached(t) for t, _ in mine)
            best = [(t, r) for t, r in mine if reached(t) == furthest]
            for t, r in best:
                if r["always"]:
                    always.setdefault(t.form, (t, r["error"]))
            next_ += best[0][0].sized()
        lines = {line_of(e) for _, e in always.values()}
        if all(t.form in always for t, _ in rs) and len(lines) == 1:
            wrong[group] = next(iter(always.values()))
        else:
            more += next_
    return more, wrong, fine


def line_of(error: str) -> str | None:
    m = re.match(r"in .*?, line (\d+), ", error, re.S)
    return m and m.group(1)
