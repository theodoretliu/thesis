"""Compares the checker with Python on calls of functions whose calls assert things.

    python3 -m tests.fuzz_asserts SEED COUNT

Each program is a chain of functions that assert facts about their ints, and call
each other in branches, in loops and after a return, and some calls of the last one
with numbers. Then there are modules whose settings decide which of them forward
calls, functions that make them, and functions that make and call several, with names
that change. Python runs the calls, and forward of what's made, and an error in one
that runs for every size is a false alarm. No torch is needed, since only ints matter
here.
"""

import itertools
import pathlib
import random
import re
import sys
import tempfile
from collections import Counter
from concurrent.futures import ProcessPoolExecutor

from shapecheck.cli import DEFAULT_STUBS, check_file, checker_path
from shapecheck.translate import load_stubs

HEAD = 'def {name}(x: Float[Tensor, "b"], n: int, m: int, go: bool) -> Float[Tensor, "b"]:'


FAKE = """
class nn:
    ModuleList = list

    class Module:
        def __call__(self, *args):
            return self.forward(*args)
        def eval(self):
            return self
"""


class Sizes(int):
    """Stands for an array whose first dim is this."""

    @property
    def shape(self) -> "tuple[int]":
        return (int(self),)


def value(r: random.Random) -> str:
    return r.choice(["n", "m", "n", "m", "n + m", "2 * n", "n + 1", "m - 1", "n - m", "3", "6"])


def fact(r: random.Random) -> str:
    a, b = r.choice("nm"), value(r)
    k = r.randint(2, 4)
    return r.choice([f"{a} < {b}", f"{a} != {b}", f"{a} >= {k}", f"{a} % {k} == 0", f"{a} == {b}"])


def body(r: random.Random, callees: list[str]) -> list[str]:
    def call() -> str:
        go = r.choice(["go", "True", "False"])
        return f"x = {r.choice(callees)}(x, {value(r)}, {value(r)}, {go})"

    def one() -> str:
        return call() if callees and r.random() < 0.7 else f"assert {fact(r)}"

    out: list[str] = []
    for _ in range(r.randint(1, 3)):
        kind = r.random()
        if kind < 0.55:
            out.append(one())
        elif kind < 0.7:
            out += [f"if {r.choice([fact(r), 'go'])}:", f"    {one()}"]
            if r.random() < 0.5:
                out += ["else:", f"    {one()}"]
        elif kind < 0.8:
            out += [f"for _ in range({value(r)}):", f"    {one()}"]
        elif kind < 0.9:
            out += [f"if {r.choice([fact(r), 'go'])}:", "    return x"]
        else:
            out.append(r.choice(["n = n + 1", "m = n", "n, m = m, n"]))
    return [*out, "return x"]


def modules(r: random.Random, callees: list[str], makers: int) -> list[str]:
    """A module that has a layer, each with settings, and functions that make one."""

    def cased(calls: list[str]) -> list[str]:
        out = []
        for _ in range(r.randint(1, 3)):
            test = r.choice(["self.k > 2", "self.k > 0", "self.k <= 2", "self.k == self.j"])
            test = r.choice([test, test, "self.j < 1", "self.go"])
            line = r.choice([*calls, *calls, f"assert {fact(r)}"])
            what = r.randrange(4)
            if what == 0:
                out.append(line)
            else:
                out += [f"if {test}:", f"    {line}"]
                if what == 2:
                    out += ["else:", f"    {r.choice(calls)}"]
                elif what == 3:
                    out += ["    return x"]
        return [*out, "return x"]

    def given() -> str:
        return f"{value(r)}, {r.choice([value(r), 'self.k', 'self.j + 1'])}, go"

    lines = []
    for name in "AB":
        lines += [f"class {name}(nn.Module):"]
        lines += ["    def __init__(self, k: int, j: int, go: bool):", "        super().__init__()"]
        lines += ["        self.k = k", "        self.j = j", "        self.go = go"]
        calls = [f"x = {r.choice(callees)}(x, {given()})" for _ in range(3)]
        if name == "B":
            k = r.choice(["k", "j", "k - 1", str(r.randint(0, 4))])
            lines += [f"        self.a = A({k}, {r.choice(['j', 'k', '3'])}, go)"]
            calls = [f"x = self.a(x, {given()})" for _ in range(2)] + calls[:1]
            lines += ["", '    def forward(self, x: Float[Tensor, "b"]) -> Float[Tensor, "b"]:']
            ints = [
                r.choice(["self.k", "self.j", "self.k + self.j", str(r.randint(0, 9))])
                for _ in "nm"
            ]
            lines += [f"        n, m, go = {ints[0]}, {ints[1]}, {r.random() < 0.5}"]
        else:
            lines += ["", "    " + HEAD.format(name="forward").replace("(x", "(self, x")]
        lines += ["        " + s for s in cased(calls)] + [""]
    for i in range(makers):
        lines += [f"def make{i}() -> B:"]
        lines += [f"    return B({r.randint(0, 4)}, {r.randint(0, 4)}, {r.random() < 0.5})", ""]
    return lines


def stacks(r: random.Random) -> list[str]:
    """A module that makes a list of others, whose constructor asserts things."""
    facts = ["k % 2 == 0", "k >= j", "j > 1", "k % 3 != 1", "k < 4", "k - j == 1"]
    lines = ["class E(nn.Module):", "    def __init__(self, k: int, j: int):"]
    lines += ["        super().__init__()", "        self.k = k"]
    lines += [f"        assert {f}" for f in r.sample(facts, r.randint(1, 2))]
    lines += ["", '    def forward(self, x: Float[Tensor, "b"]) -> Float[Tensor, "b"]:']
    lines += [f"        assert self.k {r.choice(['> 0', '!= 2', '< 4'])}", "        return x", ""]
    lines += ["class L(nn.Module):", "    def __init__(self, k: int, j: int, go: bool):"]
    lines += ["        super().__init__()"]
    count = r.choice(["k", "j", "k - 1", "2", "3"])
    made = f"E({r.choice(['k', 'j', 'k + 1'])}, {r.choice(['j', 'k', '1'])})"
    if r.random() < 0.4:
        made = f"E(k + {r.choice(['i', '2 * i'])}, {r.choice(['j', 'i'])})"
    index = r.choice(["i", "_"]) if "i" not in made[1:] else "i"
    lines += [f"        self.layers = nn.ModuleList([{made} for {index} in range({count})])"]
    lines += ["", '    def forward(self, x: Float[Tensor, "b"]) -> Float[Tensor, "b"]:']
    return lines + ["        for e in self.layers:", "            x = e(x)", "        return x", ""]


def users(r: random.Random, count: int) -> list[str]:
    """Functions that make modules and call them, with names that change."""

    def made() -> str:
        k = r.choice(["k", "j", "k - 1", str(r.randint(0, 4))])
        return f"{r.choice('BBL')}({k}, {r.choice(['j', 'k', '3'])}, {r.random() < 0.5})"

    lines = []
    for i in range(count):
        out = [f"k, j = {r.randint(0, 4)}, {r.randint(0, 4)}", f"net = {made()}", "other = net"]
        for _ in range(r.randint(2, 6)):
            kind = r.randrange(9)
            test = r.choice(["k > 2", "k == j", "j < 1", "x.shape[0] > 2", "x.shape[0] > 9"])
            if kind == 0:
                out.append(r.choice(["k = k + 1", "k, j = j, k", "j = j - 1"]))
            elif kind == 1:
                out.append(f"net = {made()}")
            elif kind == 2:
                out.append(r.choice(["other = net", "net = other", "net.eval()"]))
            elif kind == 3:
                out += [f"if {test}:", f"    {r.choice(['net', 'other'])} = {made()}"]
            elif kind == 4:
                out += [f"if {test}:", f"    net = {made()}", "else:"]
                out += [f"    {r.choice(['net = other', f'net = {made()}', 'k = 2'])}"]
            elif kind == 5:
                out += [f"if {test}:", "    return x"]
            elif kind == 6:
                call = r.choice(["x = net(x)", f"net2 = {made()}\n        x = net2(x)"])
                out += [f"for _ in range({r.choice(['k', '2'])}):", f"    {call}"]
            else:
                out.append(r.choice(["x = net(x)", "x = other(x)", f"x = {made()}(x)"]))
        lines += [f'def used{i}(x: Float[Tensor, "b"]) -> Float[Tensor, "b"]:']
        lines += ["    " + s for s in [*out, "return net(x)"]] + [""]
    return lines


def program(seed: int) -> tuple[str, int]:
    r = random.Random(seed)
    lines = ["import torch.nn as nn", "from jaxtyping import Float"]
    lines += ["from torch import Tensor", ""]
    names: list[str] = []
    for i in range(r.randint(2, 4)):
        name = f"f{i}"
        lines += [HEAD.format(name=name), *("    " + s for s in body(r, names[-2:])), ""]
        names.append(name)
    calls = 4
    for i in range(calls):
        n, m, go = r.randint(0, 9), r.randint(0, 9), r.random() < 0.5
        lines += [f'def main{i}(x: Float[Tensor, "b"]) -> Float[Tensor, "b"]:']
        lines += [f"    return {names[-1]}(x, {n}, {m}, {go})", ""]
    return "\n".join(lines + modules(r, names, calls) + stacks(r) + users(r, calls)), calls


def compare(seed: int) -> Counter[str]:
    src, calls = program(seed)
    space: dict = {}
    run = re.sub(r"^(from|import) .*$", "", src, flags=re.M)
    exec("from __future__ import annotations\n" + FAKE + run, space)  # noqa: S102
    with tempfile.TemporaryDirectory() as tmp:
        path = pathlib.Path(tmp, "program.py")
        path.write_text(src)
        errors = "\n".join(
            str(e) for e in check_file(path, load_stubs([DEFAULT_STUBS]), checker_path()).errors
        )
    n: Counter[str] = Counter()
    # a function that's said to always stop at an assert never returns
    for name in set(re.findall(r"in (f\d|[AB]\.forward), .*: this assert always fails", errors)):
        n["always fails"] += 1
        for q in itertools.product(range(-1, 9), range(-1, 9), (True, False)):
            made = [space[name]] if name[0] == "f" else []
            if not made:
                made = [
                    space[name[0]](k, j, go)
                    for k, j, go in itertools.product(range(5), range(5), (True, False))
                ]
            for f in made:
                try:
                    f(0) if name[0] == "B" else f(0, *q)
                except AssertionError:
                    continue
                print(f"seed {seed}, {name}{q}: a false alarm\n{src}\n{errors}\n")
                n["runs, an error"] += 1
                return n
            if name[0] == "B":
                break
    for name in [f"{kind}{i}" for kind in ("main", "make", "used") for i in range(calls)]:
        said = re.search(f"in {name}[,:]", errors) is not None
        try:
            made = space[name]
            for size in (1, 5, 12):  # on each side of the sizes that users() tests
                x = Sizes(size)
                made()(x) if name.startswith("make") else made(x)
            ran = True
        except AssertionError:
            ran = False
        if name.startswith("used") and re.search(f"in {name}: more than", errors):
            n["used, too many branches"] += 1
            continue
        n[f"{name[:4]} {'runs' if ran else 'fails'}, {'an error' if said else 'accepted'}"] += 1
        if ran and said:
            print(f"seed {seed}, {name}: a false alarm\n{src}\n{errors}\n")
    return n


def main() -> None:
    seed, count = int(sys.argv[1]), int(sys.argv[2])
    with ProcessPoolExecutor(6) as pool:
        total = sum(pool.map(compare, range(seed, seed + count), chunksize=4), Counter())
    for k, v in sorted(total.items()):
        print(f"{v:6} {k}")
    sys.exit(any("runs, an error" in k for k in total))


if __name__ == "__main__":
    main()
