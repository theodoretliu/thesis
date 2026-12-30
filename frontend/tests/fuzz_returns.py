"""Compares the checker with Python on what functions of ints and pairs return.

    python3 -m tests.fuzz_returns SEED COUNT

Each program has functions, and methods of a module with settings, that take ints and
a Tuple[int, int] and return an int or a pair, through branches, loops, early returns
and calls of each other. Each main makes an array of a size that one returned, and says
what that is. Often it's right for the first numbers that are tried, and only for them.
No torch is needed, since only ints matter here.
"""

import itertools
import pathlib
import random
import re
import signal
import sys
import tempfile
from collections import Counter
from concurrent.futures import ProcessPoolExecutor

from shapecheck.cli import DEFAULT_STUBS, check_file, checker_path
from shapecheck.translate import load_stubs

POINTS = list(itertools.product((1, 2, 3, 5), (1, 2, 4), (False, True)))
HEAD = """
from typing import Tuple
import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor
"""


class TooLong(Exception):
    pass


def too_long(*_) -> None:
    raise TooLong


class Range:
    """range, for so many steps in all: a loop in a loop may make its own bound grow."""

    def __init__(self, left: int):
        self.left = left

    def __call__(self, n: int):
        for i in range(n):
            self.left -= 1
            if self.left < 0:
                raise TooLong
            yield i


class Body:
    """A random function body over n, m, p and go, and some locals."""

    def __init__(self, r: random.Random, pair: bool, calls: "list[tuple[str, bool]]", own: bool):
        self.r, self.pair, self.calls = r, pair, calls
        self.ints = ["n", "m", "p[0]", "p[1]", "p[-1]"] + (["self.k", "self.s[1]"] if own else [])
        self.lines: list[str] = []

    def int(self) -> str:
        r, a = self.r, self.r.choice
        x, y = a(self.ints), a(self.ints)
        return a([x, x, f"{x} + {y}", f"2 * {x}", f"{x} + 1", f"{x} * {y}",
                  f"{x} // {r.randint(2, 3)}",
                  f"max({x}, {y})", str(r.randint(0, 4))])  # fmt: skip

    def two(self) -> str:
        pairs = [f"({self.int()}, {self.int()})", "p", "(p[1], p[0])"]
        return self.r.choice(pairs)

    def result(self) -> str:
        return self.two() if self.pair else self.int()

    def block(self, indent: str, depth: int) -> None:
        r, add = self.r, lambda s: self.lines.append(indent + s)
        for _ in range(r.randint(1, 2)):
            what = r.randrange(7)
            if what == 0:
                add(f"n = {self.int()}")
            elif what == 1:
                add(f"p = {self.two()}")
            elif what == 2:
                add("n, m = p")
            elif what == 3 and self.calls:
                f, pair = r.choice(self.calls)
                given = r.choice(["p", self.two()])
                add(f"{'p' if pair else 'm'} = {f}({self.int()}, m, {given}, go)")
            elif what == 4 and depth < 2:
                add(f"for i in range({r.choice(['2', 'n'])}):")
                self.block(indent + "    ", depth + 1)
            elif what >= 5 and depth < 2:
                tests = ["go", "not go", f"{r.choice(self.ints)} > {r.randint(0, 3)}"]
                add(f"if {r.choice(tests)}:")
                self.block(indent + "    ", depth + 1)
                if r.random() < 0.3:
                    self.lines.append(f"{indent}    return {self.result()}")
                elif r.random() < 0.5:
                    add("else:")
                    self.block(indent + "    ", depth + 1)
            else:
                add(f"m = {self.int()}")


def program(r: random.Random) -> "tuple[str, list[tuple[str, bool]]]":
    """The functions, and the name of each and whether it returns a pair."""
    calls: list[tuple[str, bool]] = []
    out = [HEAD]
    for i in range(3):
        pair = r.random() < 0.5
        own = i == 2
        body = Body(r, pair, calls, own)
        body.block(" " * (8 if own else 4), 0)
        kind, indent = ("Tuple[int, int]" if pair else "int"), " " * (8 if own else 4)
        args = f"n: int, m: int, p: Tuple[int, int], go: bool) -> {kind}:"
        if own:
            k = r.choice(["k > 0", "k <= 1"])
            out.append("class A(nn.Module):\n    def __init__(self, k: int, s: Tuple[int, int]):")
            out.append("        super().__init__()\n        self.k = k\n        self.s = s")
            out.append(f"    def forward(self, {args}")
            if r.random() < 0.6:
                out.append(f"        if self.{k}:\n            return {body.result()}")
        else:
            out.append(f"def f{i}({args}")
        out += [*body.lines, f"{indent}return {body.result()}"]
        if not own:
            calls.append((f"f{i}", pair))
    out.append("class B(nn.Module):\n    def __init__(self, k: int, s: Tuple[int, int]):")
    out.append("        super().__init__()\n        self.a = A(k, s)")
    return "\n".join(out), [*calls, ("self.a", pair)]


def holds(fact: str, n: int, m: int, go: bool) -> bool:
    """Whether a requirement does. One about anything else is taken not to help."""
    try:
        return bool(eval(fact, {"n": n, "m": m, "go": go, "min": min, "max": max}))
    except (NameError, SyntaxError):
        return True


def compare(seed: int) -> "Counter[str]":
    r = random.Random(seed)
    src, calls = program(r)
    signal.signal(signal.SIGALRM, too_long)
    try:
        return compare_calls(r, seed, src, calls)
    except TooLong:
        return Counter({"runs too long": 1})
    finally:
        signal.alarm(0)


def compare_calls(
    r: random.Random, seed: int, src: str, calls: "list[tuple[str, bool]]"
) -> "Counter[str]":
    space: dict = {}
    exec(src.replace(HEAD, "from typing import Tuple\nclass nn:\n    class Module: pass\n"), space)
    space["range"] = Range(5000)
    space["A"].__call__ = space["A"].forward
    mains = []
    signal.alarm(2)  # squaring an int in a loop takes long too
    for i in range(6):
        f, pair = calls[i % 3]
        go = r.choice(["go", "True", "False"])
        p = r.choice(["(n, m)", "(m, 2 * n)", "(3, n)"])
        call = f"{f}(n, m, {p}, {go})" + (f"[{r.randint(0, 1)}]" if pair else "")

        def at(e: str, n: int, m: int, go: bool, k: int = 1) -> int:
            space["range"].left = 5000
            made = type("B", (), {"a": space["A"](k, (2, 3))})
            return eval(e, space, dict(n=n, m=m, go=go, self=made))

        first = r.choice(POINTS)
        sizes = [f"{a}*n+{b}*m+{c}" for a in range(3) for b in range(3) for c in range(4)]
        sizes += ["n*m", "n*n", "2*n*m", "n//2", "m//3", "max(n,m)", "n+n*m", "m*m"]
        likely = [e for e in sizes if at(e, *first) == at(call, *first)]
        if r.random() < 0.5:
            likely = [max(sizes, key=lambda e: sum(at(e, *q) == at(call, *q) for q in POINTS))]
        size = r.choice(likely or sizes)
        note = size if "max" not in size else "{" + size + "}"
        args = "n: int, m: int, go: bool"
        own = f.startswith("self")
        name = f"main{i}" if own else f"def main{i}"
        pad = "    " if own else ""
        head = f"def {name}(self, {args})" if own else f"{name}({args})"
        text = [f'{head} -> Float[Tensor, "{note}"]:', "    assert n >= 1 and m >= 1"]
        text.append(f"    return torch.zeros({call})")
        # where it's right: these values of n, m and go
        same = [
            q
            for q in POINTS
            if all(at(call, *q, k) == at(size, *q) for k in ((0, 1, 2) if own else (1,)))
        ]
        mains.append((i, own, "\n".join(pad + t for t in text), same))
    src = "\n".join(
        [src, *(t for _, own, t, _ in mains if own), *(t for _, own, t, _ in mains if not own)]
    )
    signal.alarm(0)
    with tempfile.TemporaryDirectory() as tmp:
        path = pathlib.Path(tmp, "program.py")
        path.write_text(src)
        report = check_file(path, load_stubs([DEFAULT_STUBS]), checker_path())
    errors = [str(e) for e in report.errors]
    n: Counter[str] = Counter()
    unchecked = any(not re.search(r"in (B\.)?main\d", e) for e in errors)
    if unchecked:
        n["a function that isn't checked"] += 1
    for i, own, _, same in mains:
        said = any(f"main{i}" in e for e in errors)
        # it only has to be right where what's inferred for it holds
        needs = report.inferred.get(f"B.main{i}" if own else f"main{i}", [])
        asked = [q for q in POINTS if all(holds(c, *q) for c in needs)]
        right = all(q in same for q in asked)
        what = "right, given what's inferred" if right and len(same) < len(POINTS) else "right"
        n[f"{what if right else 'wrong'}, {'an error' if said else 'accepted'}"] += 1
        if not right and not said and not unchecked:
            print(f"seed {seed}, main{i}: wrongly accepted\n{src}\n")
            n["WRONGLY ACCEPTED"] += 1
    return n


def main() -> None:
    seed, count = int(sys.argv[1]), int(sys.argv[2])
    with ProcessPoolExecutor(6) as pool:
        total = sum(pool.map(compare, range(seed, seed + count), chunksize=4), Counter())
    for k, v in sorted(total.items()):
        print(f"{v:6} {k}")
    sys.exit(total["WRONGLY ACCEPTED"] > 0)


if __name__ == "__main__":
    main()
