"""Compares the checker with Python on dataclasses that a function makes.

    python3 -m tests.fuzz_configs SEED COUNT

Each program is a dataclass with a random __post_init__, and functions that make it
from numbers. Python runs them, and then each int field's value is the size of an
array that a function returns: the right size must be accepted, and any other
rejected. If __post_init__ raises an error, the function that makes the config must be
rejected. No torch is needed."""

from __future__ import annotations

import collections
import concurrent.futures
import contextlib
import dataclasses
import io
import math
import random
import re
import sys
import tempfile
from pathlib import Path
from typing import Optional, Union

from shapecheck import cli

FIELDS = ["a", "b", "k", "m", "r"]  # k and m are Optional, and r may be "auto"


def number(r: random.Random, depth: int = 2) -> str:
    kind = r.randrange(9 if depth else 4)
    if kind < 3:
        return f"self.{r.choice(FIELDS)}"
    if kind == 3:
        return str(r.randint(0, 5))
    a, b = number(r, depth - 1), number(r, depth - 1)
    if kind == 4:
        return f"({a} {r.choice(['//', '%'])} {r.randint(1, 4)})"
    if kind == 5:
        return f"{r.choice(['min', 'max'])}({a}, {b})"
    if kind == 6:
        return f"({a} if {test(r, 0)} else {b})"
    if kind == 7:
        return r.choice([f"int({a} * 1.5)", f"math.ceil({a} / 4)", f"({a} or {b})"])
    return f"({a} {r.choice(['+', '*', '-'])} {b})"


def test(r: random.Random, depth: int = 1) -> str:
    kind = r.randrange(6 if depth else 5)
    if kind == 0:
        return f"self.{r.choice('km')} is {r.choice(['', 'not '])}None"
    if kind == 1:
        return f'self.r {r.choice(["==", "!="])} "auto"'
    if kind == 2:
        return r.choice(["self.flag", "not self.flag", "self.k", "not self.m"])
    if kind < 5:
        op = r.choice(["<", "<=", "==", "!=", ">", ">="])
        return f"self.{r.choice('ab')} {op} {number(r, 0)}"
    return f"{test(r, 0)} {r.choice(['and', 'or'])} {test(r, 0)}"


def block(r: random.Random, depth: int) -> list[str]:
    out = []
    for _ in range(r.randint(1, 3)):
        kind = r.randrange(9)
        if kind < 3 or not depth:
            out.append(f"self.{r.choice(FIELDS)} = {number(r)}")
        elif kind == 3:
            out.append(f"self.{r.choice(FIELDS)} {r.choice(['+=', '*='])} {number(r, 0)}")
        elif kind == 4:
            out += [f"n = {number(r)}", f"self.{r.choice(FIELDS)} = n + 1"]
        elif kind == 5 and r.random() < 0.4:
            out.append(f"assert {test(r)}")
        elif kind == 6:
            f = r.choice("kmr")
            out += [f"if self.{f} == 'auto':" if f == "r" else f"if self.{f} is None:"]
            out += [f"    self.{f} = {number(r)}"]
        else:
            out += [f"if {test(r)}:"] + ["    " + s for s in block(r, depth - 1)]
            if r.random() < 0.5:
                out += ["else:"] + ["    " + s for s in block(r, depth - 1)]
    return out


def dataclass(r: random.Random) -> str:
    # most configs settle what may be None, and then compute with it
    settle = []
    for f, unset in [("k", "is None"), ("m", "is None"), ("r", '== "auto"')]:
        if r.random() < 0.7:
            value = r.choice(["self.a", "2 * self.b", "max(self.a, 1)", str(r.randint(0, 5))])
            settle += [f"if self.{f} {unset}:", f"    self.{f} = {value}"]
    lines = ["@dataclass", "class C:", "    a: int", f"    b: int = {r.randint(0, 6)}"]
    lines += [f"    k: Optional[int] = {r.choice(['None', '3'])}", "    m: Optional[int] = None"]
    lines += ['    r: Union[int, str] = "auto"', f"    flag: bool = {r.random() < 0.5}"]
    lines += ["", "    def __post_init__(self):"]
    return "\n".join(lines + ["        " + s for s in settle + block(r, 2)]) + "\n"


def call(r: random.Random) -> str:
    args = [str(r.randint(0, 9))]
    for f in ("b", "k", "m", "r"):
        if r.random() < 0.4:
            args.append(f"{f}={r.randint(0, 9)}")
    if r.random() < 0.3:
        args.append(f"flag={r.random() < 0.5}")
    return f"C({', '.join(args)})"


HEAD = """import math
from dataclasses import dataclass
from typing import Optional, Union

import torch
from jaxtyping import Float
from torch import Tensor


"""


def one(seed: int) -> list[tuple[str, str]]:
    r = random.Random(seed)
    source = dataclass(r)
    space = {
        "dataclass": dataclasses.dataclass, "math": math, "Optional": Optional, "Union": Union,
        "__name__": __name__,
    }  # fmt: skip
    exec(source, space)  # noqa: S102
    functions, want = [], {}
    for i in range(3):
        made = call(r)
        # the numbers may be variables too, so that tests aren't decided at once
        names = re.sub(r"\d+", lambda m: f"{m[0]} * one", made) if i == 2 else made
        try:
            c = eval(made, space)  # noqa: S307
        except (TypeError, AssertionError, ZeroDivisionError):
            functions.append(f"def raises{i}() -> None:\n    c = {made}\n")
            want[f"raises{i}"] = False
            continue
        for f in FIELDS:
            v = getattr(c, f)
            if type(v) is not int or v < 0 or v > 10**6:
                continue
            for right in (True, False):
                name = f"{'right' if right else 'wrong'}{i}{f}"
                size = v if right else v + r.choice([1, 2])
                start = "" if names == made else "    one = 1\n"
                functions.append(
                    f'def {name}() -> Float[Tensor, "{size}"]:\n{start}'
                    f"    c = {names}\n    return torch.zeros(c.{f})\n"
                )
                want[name] = right
    if not functions:
        return []
    text = HEAD + source + "\n\n" + "\n\n".join(functions)
    with tempfile.TemporaryDirectory() as d:
        path = Path(d) / "program.py"
        path.write_text(text)
        out = io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(out):
            cli.main([str(path)])
    report, found = out.getvalue(), []
    if "Traceback" in report:
        return [("crash", f"seed {seed}\n{text}\n{report}")]
    for name, right in want.items():
        errors = re.findall(rf"in {name}\b.*", report)
        unsupported = [
            e for e in errors
            if re.search("isn't supported|isn't known|can't be used|can't be None|None here", e)
            or "only the int, bool and float fields" in e or "takes an int" in e
        ]  # fmt: skip
        what = re.match("right|wrong|raises", name)[0]
        if unsupported:
            found.append((f"{what}, unsupported", unsupported[0]))
        elif right == (not errors):
            found.append((f"{what}, as it should be", ""))
        else:
            detail = f"seed {seed}, {name}: {errors}\n{text}"
            found.append((f"{what}, {'an error' if errors else 'ACCEPTED'}", detail))
    return found


def main(seed: int, count: int) -> None:
    n: collections.Counter[str] = collections.Counter()
    reasons: collections.Counter[str] = collections.Counter()
    shown = 0
    with concurrent.futures.ProcessPoolExecutor() as pool:
        for found in pool.map(one, range(seed, seed + count), chunksize=4):
            for what, detail in found:
                n[what] += 1
                if "unsupported" in what:
                    reasons[re.sub(r"`[^`]*`", "_", detail)[:150]] += 1
                elif detail and shown < 6:
                    shown += 1
                    print(f"{what}: {detail}")
    for what, k in sorted(n.items()):
        print(f"{k:6} {what}")
    for reason, k in reasons.most_common(12):
        print(f"{k:6}   {reason}")
    sys.exit(n["wrong, ACCEPTED"] > 0)


if __name__ == "__main__":
    main(int(sys.argv[1]), int(sys.argv[2]))
