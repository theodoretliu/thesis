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
"""

from __future__ import annotations

import ast
from collections.abc import Callable
from dataclasses import dataclass, field
from typing import Any

from . import build, toplevel

MAX_TRIES = 8  # for each network, before trying other sizes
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
    known: tuple[tuple[int, int], ...]  # the dims that are a number
    free: tuple[int, ...] = ()
    kind: str = "image"  # what the free ones are
    tokens: bool = False
    usual: bool = True  # whether it's one of those to start with

    def name(self) -> str:
        sizes = dict(self.known)
        shape = ", ".join(str(sizes.get(i, d)) for i, d in enumerate(self.dims.split()))
        return f"{self.network}([{shape}]{' of ints' if self.tokens else ''})"

    def sized(self) -> list[Try]:
        """The same, with numbers for the free ones."""
        out = []
        for k, n in enumerate(SIZES.get(self.kind, ())):
            known = (*self.known, *((i, n) for i in self.free))
            out.append(Try(self.network, self.dims, known, (), "", self.tokens, k < USUAL))
        return out

    def tests(self) -> list[str]:
        tests = [f"x.shape[{i}] == {n}" for i, n in self.known]
        if self.kind == "image":  # many networks halve them a few times
            for i in self.free:
                tests += [f"x.shape[{i}] % 32 == 0", f"x.shape[{i}] >= 224"]
        return tests

    def function(self, line: int) -> ast.FunctionDef:
        body = "\n    ".join([f"assert {t}" for t in self.tests()] + ["net = NET()", "net(x)"])
        annotation = f'{"Int" if self.tokens else "Float"}[Tensor, "{self.dims}"]'
        fn = ast.parse(f"def f(x: {annotation}) -> None:\n    {body}\n").body[0]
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
            if name[0] == "torch.nn" and isinstance(size, ast.Constant) and type(size.value) is int:
                out.append((name[2], size.value))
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
        tops = [x for x in new if x not in inner and x not in todo.ran and takes_one(new[x])]
        found = {x: layers(new[x], new, qualname) for x in tops}
        count = 0
        for x in sorted(tops, key=lambda x: len(found[x])):
            of = {builder.origin[p] for p in parts(x)}
            if of <= known or count >= MAX_NETWORKS:
                continue
            count += 1
            known |= of
            todo.tries += inputs(x, found[x])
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
) -> tuple[list[Try], dict[str, str], list[str]]:
    """What to try next, the error of each network that always fails, and those that work."""
    by = {r["name"]: r for r in results}
    # how far each got is in statements, without those for its own asserts
    asserts = {f["name"]: assertions(f["body"] or []) for f in functions}

    def reached(t: Try) -> int:
        return by[t.name()]["steps"] - asserts[t.name()]

    more: list[Try] = []
    wrong, fine = {}, []
    for network in dict.fromkeys(t.network for t in tries):
        rs = [(t, by[t.name()]) for t in tries if t.network == network and t.name() in by]
        if any(r["error"] is None for _, r in rs):
            fine.append(network)
        if not rs or network in fine:
            continue
        furthest = max(reached(t) for t, _ in rs)
        best = [(t, r) for t, r in rs if reached(t) == furthest]
        always = next((r for _, r in best if r["always"]), None)
        if always is not None:
            wrong[network] = always["error"]
        else:
            more += [s for t, _ in best[:1] for s in t.sized()]
    return more, wrong, fine
