"""Compares the checker with Python on calls of functions whose calls assert things.

    python3 -m tests.fuzz_asserts SEED COUNT

Each program is a chain of functions that assert facts about their ints, and call
each other in branches, in loops and after a return, and some calls of the last one
with numbers. Python runs those, and an error in one that runs is a false alarm. No
torch is needed, since only ints matter here.
"""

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


def program(seed: int) -> tuple[str, int]:
    r = random.Random(seed)
    lines = ["from jaxtyping import Float", "from torch import Tensor", ""]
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
    return "\n".join(lines), calls


def compare(seed: int) -> Counter[str]:
    src, calls = program(seed)
    space: dict = {}
    run = re.sub(r"^from .*$", "", src, flags=re.M)
    exec("from __future__ import annotations\n" + run, space)  # noqa: S102
    with tempfile.TemporaryDirectory() as tmp:
        path = pathlib.Path(tmp, "program.py")
        path.write_text(src)
        errors = "\n".join(
            str(e) for e in check_file(path, load_stubs([DEFAULT_STUBS]), checker_path()).errors
        )
    n: Counter[str] = Counter()
    for i in range(calls):
        said = f"in main{i}," in errors
        try:
            space[f"main{i}"](0)
            ran = True
        except AssertionError:
            ran = False
        n[f"{'runs' if ran else 'fails'}, {'an error' if said else 'accepted'}"] += 1
        if ran and said:
            print(f"seed {seed}, main{i}: a false alarm\n{src}\n{errors}\n")
    return n


def main() -> None:
    seed, count = int(sys.argv[1]), int(sys.argv[2])
    with ProcessPoolExecutor(6) as pool:
        total = sum(pool.map(compare, range(seed, seed + count), chunksize=4), Counter())
    for k, v in sorted(total.items()):
        print(f"{v:6} {k}")
    sys.exit(total["runs, an error"] > 0)


if __name__ == "__main__":
    main()
