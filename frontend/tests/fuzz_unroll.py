"""Random modules with lists of different modules, and forwards that keep lists
of arrays, against torch.

    python3 -m tests.fuzz_unroll PYTHON [SEED] [COUNT] [-v]

PYTHON is one with torch and jaxtyping. Every array that a forward makes has a
width of its own, so mixing up two of them gives another shape. It's annotated
with the shape that it has for one input, or now and then with another. What the checker
accepts must run for every input, with that shape. What does should be
accepted."""

import json
import random
import subprocess
import sys
import tempfile
from collections import Counter
from pathlib import Path

from shapecheck.cli import DEFAULT_STUBS, check_file, checker_path
from shapecheck.translate import load_stubs

HEADER = """
from typing import Optional, Tuple
import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor
"""
INIT = """class M{n}(nn.Module):
    def __init__(self, mult: Tuple[int, ...], blocks: int = 2, last: bool = True):
        super().__init__()
        self.levels = len(mult)
        self.blocks = blocks
        self.last = last
        self.up = nn.ModuleList()
        for i in {over}:
            level = nn.Module()
            level.block = nn.ModuleList()
            for j in range(blocks):
                level.block.append(nn.Linear(4, 8 * mult[i] + j))
            level.back = nn.Linear(8 * mult[i], 4)
            if i != self.levels - 1:
                level.more = nn.Linear(4, 3 * mult[i])
            self.up.{add}
        self.heads = nn.ModuleList([nn.Linear(4, 5 * m) for m in mult])
        self.mid = nn.Module()
        self.mid.one = nn.Linear(4, 17)
        self.mid.two = self.up[0].back

    def forward(
        self, x: Float[Tensor, "b 4"], k: int, t: Optional[Float[Tensor, "b 4"]] = None
    ) -> Float[Tensor, "b {width}"]:
"""


class Body:
    """A random forward, as lines. lists are the names of the lists of arrays
    there are, and arrays those of the arrays."""

    def __init__(self, r: random.Random):
        self.r = r
        self.arrays, self.lists, self.ints = ["x"], [], []
        self.count = 0

    def index(self) -> str:
        return self.r.choice(["0", "1", "-1", "-2", *self.ints, *self.ints])

    def level(self) -> str:
        return self.r.choice(["0", "1", "-1", *self.ints])

    def array(self) -> str:
        """An expression for an array of any width."""
        r = self.r
        k = r.random()
        if k < 0.35 and self.lists:
            return f"{r.choice(self.lists)}[{self.index()}]"
        if k < 0.45 and self.lists:
            return f"{r.choice(self.lists)}.pop()"
        if k < 0.55:
            return f"self.up[{self.level()}].block[{self.level()}](x)"
        if k < 0.62:
            return f"self.heads[{self.level()}](x)"
        if k < 0.68:
            return "self.mid.one(x)"
        if k < 0.72 and self.lists:
            i = self.level()
            return f"self.up[{i}].back({r.choice(self.lists)}[{i}])"
        if k < 0.75:
            return f"self.up[{self.level()}].more(x)"
        if k < 0.85:
            return f"torch.cat([{self.array()}, {self.array()}], dim=1)"
        return r.choice(self.arrays)

    def list_(self) -> str:
        r = self.r
        k = r.random()
        if k < 0.3 or not self.lists:
            return "[" + ", ".join(self.array() for _ in range(r.randint(1, 3))) + "]"
        xs = r.choice(self.lists)
        if k < 0.5:
            return f"[{xs}[{self.index()}], {xs}[{self.index()}]]"
        if k < 0.6:
            return f"{xs}[::-1]"
        if k < 0.7:
            return f"{xs}[{r.choice(['1:', ':-1', ':2'])}]"
        if k < 0.75:
            return xs
        if k < 0.85:
            return f"[torch.cat([y, x], dim=1) for y in {xs}]"
        return f"[self.up[i].block[0](x) for i in {self.range()}]"

    def range(self) -> str:
        return self.r.choice(
            ["range(self.levels)", "reversed(range(self.levels))", "range(self.blocks)",
             "range(1, self.levels)", "range(len(self.up) - 1)"]
        )  # fmt: skip

    def test(self) -> str:
        known = [f"{i} != self.levels - 1" for i in self.ints] + [f"{i} > 0" for i in self.ints]
        known += [f"len({x}) > 2" for x in self.lists]
        unknown = ["k > 2", "t is not None", "self.last", "k > 2"]
        return self.r.choice(known + unknown)

    def block(self, depth: int, size: int) -> list[str]:
        out = []
        for _ in range(size):
            out += self.stmt(depth)
        return out or ["pass"]

    def inside(self, depth: int, size: int) -> list[str]:
        """A block, whose new names aren't used after it."""
        saved = list(self.arrays), list(self.lists), list(self.ints)
        out = self.block(depth + 1, size)
        self.arrays, self.lists, self.ints = saved
        return ["    " + s for s in out]

    def stmt(self, depth: int) -> list[str]:
        r = self.r
        k = r.random()
        if k < 0.2:
            name = r.choice(
                [f"a{self.count}", *(a for a in self.arrays if a.isidentifier() and a != "x")]
            )
            self.count += 1
            value = self.array()
            self.arrays = list(dict.fromkeys([*self.arrays, name]))
            return [f"{name} = {value}"]
        if k < 0.4 and self.lists:
            return [f"{r.choice(self.lists)}.append({self.array()})"]
        if k < 0.6 or not self.lists:
            name = r.choice([f"xs{self.count}", *self.lists])
            self.count += 1
            value = self.list_()
            self.lists = list(dict.fromkeys([*self.lists, name]))
            return [f"{name} = {value}"]
        if depth > 1:
            return self.stmt(depth)
        if k < 0.75:
            out = [f"if {self.test()}:", *self.inside(depth, r.randint(1, 2))]
            if r.random() < 0.6:
                out += ["else:", *self.inside(depth, r.randint(1, 2))]
            return out
        saved = list(self.arrays), list(self.lists), list(self.ints)
        var = f"i{self.count}"
        self.count += 1
        form = r.random()
        if form < 0.55:
            head = f"for {var} in {self.range()}:"
            self.ints.append(var)
        elif form < 0.65:
            head = f"for {var} in range(k):"
        elif form < 0.8:
            head = f"for {var}, y{var} in enumerate({r.choice(self.lists)}):"
            self.ints.append(var)
            self.arrays.append(f"y{var}")
        elif form < 0.9:
            head = f"for y{var} in reversed({r.choice(self.lists)}):"
            self.arrays.append(f"y{var}")
        else:
            head = f"for m{var}, y{var} in zip(self.heads, {r.choice(self.lists)}):"
            self.arrays += [f"y{var}", f"m{var}(x)"]
        body = self.block(depth + 1, r.randint(1, 2))
        self.arrays, self.lists, self.ints = saved
        return [head, *("    " + s for s in body)]


def program(r: random.Random, n: int) -> tuple[str, str, str]:
    """The class, with a hole for its width, and the function that makes it."""
    over, add = r.choice(
        [
            ("range(self.levels)", "append(level)"),
            ("reversed(range(len(mult)))", "insert(0, level)"),
        ]
    )
    b = Body(r)
    lines = b.block(0, r.randint(2, 5))
    result = r.choice(b.lists) if b.lists else None
    end = f"torch.cat({result}, dim=1)" if result and r.random() < 0.7 else b.array()
    if result and r.random() < 0.5:
        end = f"torch.cat([{b.array()}, {b.array()}, {result}[-1]], dim=1)"
    init = INIT.replace("{n}", str(n)).replace("{over}", over).replace("{add}", add)
    mult = r.choice(["(1, 2, 3)", "(2, 1)", "(3, 1, 2, 5)"])
    make = f"\n\ndef make{n}() -> M{n}:\n    return M{n}({mult}, blocks={r.randint(1, 3)})\n"
    return init, "\n".join("        " + s for s in [*lines, f"return {end}"]), make


RUN = """
import json, signal, warnings
def late(*_):
    raise TimeoutError("it goes on")  # for y in xs: xs.append(y)
signal.signal(signal.SIGALRM, late)
warnings.filterwarnings("ignore")
out = []
for n in range(COUNT):
    seen = []
    for last in (True, False):
        m = globals()[f"make{n}"]()
        m = type(m)(MULT[n], blocks=m.blocks, last=last)
        for k in (0, 1, 2, 3, 5):
            for t in (None, torch.zeros(2, 4)):
                try:
                    signal.setitimer(signal.ITIMER_REAL, 0.1)
                    y = m(torch.zeros(2, 4), k, t)
                    seen.append(y.shape[1] if tuple(y.shape)[:1] == (2,) and y.dim() == 2 else None)
                except Exception as x:
                    seen.append(f"{type(x).__name__}: {x}")
                finally:
                    signal.setitimer(signal.ITIMER_REAL, 0)
    out.append(seen)
print(json.dumps(out))
"""


def main() -> None:
    args = [a for a in sys.argv[1:] if a != "-v"]
    args += ["0", "60"][len(args) - 1 :]
    python, seed, count = args[0], int(args[1]), int(args[2])
    r = random.Random(seed)
    programs = [program(r, n) for n in range(count)]
    plain = HEADER + "\n\n".join(i.replace("{width}", "_") + b + m for i, b, m in programs)
    mults = [m[m.index("(", m.index("return")) + 1 : m.index("), ") + 1] for _, _, m in programs]
    with tempfile.TemporaryDirectory() as tmp:
        run = Path(tmp, "r.py")
        run.write_text(f"{plain}\nCOUNT = {count}\nMULT = [{', '.join(mults)}]\n{RUN}")
        p = subprocess.run([python, run], capture_output=True, text=True)
        assert p.returncode == 0, p.stderr[-2000:]
        ran = json.loads(p.stdout)
        source, starts, right = HEADER, [], []
        for (init, body, make), seen in zip(programs, ran):
            widths = [w for w in seen if isinstance(w, int)]
            width = r.choice(widths) + (r.random() < 0.15) if widths else 7
            starts.append(source.count("\n") + 1)
            source += init.replace("{width}", str(width)) + body + make + "\n\n"
            right.append(all(w == width for w in seen))
        path = Path(tmp, "m.py")
        path.write_text(source)
        report = check_file(path, load_stubs([DEFAULT_STUBS]), checker_path())
    errors: dict[int, str] = {}
    for x in report.errors:
        line, message = x[len(str(path)) + 1 :].split(":", 1)
        n = max(i for i, s in enumerate(starts) if s <= int(line))
        errors.setdefault(n, message.strip())
    accepted = [n for n in range(count) if n not in errors and not right[n]]
    for n in accepted:
        seen = Counter(str(w) for w in ran[n])
        print(f"WRONGLY ACCEPTED, {dict(seen)}\n{programs[n][1]}{programs[n][2]}")
    refused = Counter(
        errors[n].split(": ", 1)[-1][:110] for n in range(count) if right[n] and n in errors
    )
    if "-v" in sys.argv:
        for n in range(count):
            if right[n] and n in errors:
                print(f"rejected but runs: {errors[n][:300]}\n{programs[n][1]}{programs[n][2]}")
    for message, k in refused.most_common():
        print(f"{k} rejected but run: {message}")
    print(
        f"seed {seed}: {count} modules, {sum(right)} right and {count - sum(right)} wrong; "
        f"{len(accepted)} wrongly accepted, {sum(refused.values())} wrongly rejected"
    )
    sys.exit(bool(accepted))


if __name__ == "__main__":
    main()
