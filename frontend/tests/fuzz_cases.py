"""Random modules whose layers depend on their settings, against torch.

    python3 -m tests.fuzz_cases PYTHON [SEED] [COUNT]

PYTHON is one with torch and jaxtyping. A module makes layers under random
conditions on an int, an Optional int, a bool and a config, and its forward uses them
under others. What the checker accepts must run at every setting, with the
shape that it's annotated with. What runs at every setting should be accepted."""

import json
import random
import subprocess
import sys
import tempfile
from pathlib import Path

from shapecheck.cli import DEFAULT_STUBS, check_file, checker_path
from shapecheck.translate import load_stubs

HEADER = """
from dataclasses import dataclass
from typing import Optional
import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor

@dataclass
class Cfg:
    d: int = 3
    e: int = 0
    g: int = 0
    up: bool = False
    k: Optional[int] = None
"""
# in __init__, where c is the config
CONDITIONS = [
    "{e} != 0", "{e} > 0", "{e}", "{e} == 0", "{e} >= 1", "0 < {e}", "{g} != 0", "{g} > 1",
    "{g} == {e}", "{up}", "not {up}", "{k} is not None", "{k} is None", "{e} and {up}",
    "{e} != 0 or {g} != 0", "{e} % 2 == 1", "not {e}",
]  # fmt: skip
WIDTHS = ["{d}", "{e}", "{g}", "2 * {d}", "{d} + 1", "{d} + {e}", "({e} or {d})",
          "({e} if {e} else {d})", "({k} if {k} is not None else {d})",
          "(2 * {d} if {up} else {d})"]  # fmt: skip


def program(r: random.Random, n: int) -> str:
    config = r.random() < 0.5
    names = {x: f"c.{x}" if config else x for x in ("d", "e", "g", "up", "k")}
    # what forward calls them
    mine = {x: f"self.c.{x}" if config else f"self.{x}" for x in names}
    init, forward = [], []
    if config:
        init.append("self.c = c")
    else:
        init += [f"self.{x} = {x}" for x in names]
    d = names["d"]
    for i in range(r.randint(1, 2)):
        cond = r.choice(CONDITIONS)
        w = r.choice(WIDTHS).format(**names)
        a, b = (d, w), (w, d)
        if r.random() < 0.15:
            a = (w, d)
        one, two = f"nn.Linear({a[0]}, {a[1]})", f"nn.Linear({b[0]}, {b[1]})"
        form, test = r.randrange(5), cond.format(**names)
        other = "None"
        if form == 0:
            init += [f"self.a{i} = {one} if {test} else {other}",
                     f"self.b{i} = {two} if {test} else {other}"]  # fmt: skip
        elif form == 1:
            init += [f"if {test}:", f"    self.a{i} = {one}", f"    self.b{i} = {two}"]
        elif form == 2:
            init += [f"if {test}:", f"    self.a{i} = {one}", f"    self.b{i} = {two}",
                     "else:", f"    self.a{i} = self.b{i} = None"]  # fmt: skip
        elif form == 3:
            other = r.choice(["nn.Identity()", f"nn.Linear({d}, {d})"])
            init += [f"self.a{i} = {one} if {test} else {other}",
                     f"self.b{i} = {two} if {test} else {other}"]  # fmt: skip
        else:
            init += [f"self.has{i} = {test}", f"self.a{i} = {one} if self.has{i} else {other}",
                     f"self.b{i} = {two} if self.has{i} else {other}"]  # fmt: skip
        use = f"x = self.b{i}(self.a{i}(x))"
        if r.random() < 0.1:
            use = f"x = self.a{i}(x)"
        guards = [cond.format(**mine)] * 5
        if form in (0, 2, 4):
            guards += [f"self.a{i} is not None"] * 3
        if form == 4:
            guards += [f"self.has{i}"] * 5
        if r.random() < 0.25:
            guards = [r.choice(CONDITIONS).format(**mine)]
        if form == 3 and r.random() < 0.8:
            forward.append(use)
        elif r.random() < 0.2:
            forward += [f"if not ({r.choice(guards)}):", "    return x", use]
        elif r.random() < 0.1:
            forward += [f"assert {r.choice(guards)}", use]
        else:
            forward += [f"if {r.choice(guards)}:", f"    {use}"]
    params = (
        "c: Cfg"
        if config
        else "d: int, e: int = 0, g: int = 0, up: bool = False, k: Optional[int] = None"
    )
    lines = [
        f"class M{n}(nn.Module):",
        f"    def __init__(self, {params}):",
        "        super().__init__()",
    ]
    lines += ["        " + s for s in init]
    lines += ["", '    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:']
    return "\n".join(lines + ["        " + s for s in [*forward, "return x"]]) + "\n"


RUN = """
import json, sys, warnings
warnings.filterwarnings("ignore")
out = {}
for n in range(COUNT):
    M = globals()[f"M{n}"]
    bad = None
    for d in (1, 3):
        for e in (-1, 0, 1, 2, 3):
            for g in (0, 1, 2):
                for up in (False, True):
                    for k in (None, 2, 3):
                        kw = dict(d=d, e=e, g=g, up=up, k=k)
                        try:
                            m = M(Cfg(**kw)) if CONFIG[n] else M(**kw)
                        except Exception as x:
                            # a negative size: __init__ is inferred to require e >= 0
                            if e >= 0 and not bad:
                                bad = f"{kw}: __init__: {type(x).__name__}: {x}"
                            continue
                        try:
                            y = m(torch.zeros(2, d))
                            assert_ok = tuple(y.shape) == (2, d)
                            why = None if assert_ok else f"shape {tuple(y.shape)}"
                        except AssertionError:
                            why = None  # the module's own
                        except Exception as x:
                            why = f"{type(x).__name__}: {x}"
                        if why and not bad:
                            bad = f"{kw}: {why}"
    out[n] = bad
print(json.dumps(out))
"""


def main() -> None:
    python, seed, count = sys.argv[1], int((sys.argv + ["0"])[2]), int((sys.argv + [0, 0, 60])[-1])
    if len(sys.argv) > 3:
        count = int(sys.argv[3])
    r = random.Random(seed)
    programs = [program(r, n) for n in range(count)]
    source = HEADER + "\n" + "\n\n".join(programs)
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp, "m.py")
        path.write_text(source)
        report = check_file(path, load_stubs([DEFAULT_STUBS]), checker_path())
        configs = [p.split("\n")[1].endswith("(self, c: Cfg):") for p in programs]
        run = f"COUNT = {count}\nCONFIG = {configs}\n{RUN}"
        Path(tmp, "r.py").write_text(source + run)
        p = subprocess.run([python, Path(tmp, "r.py")], capture_output=True, text=True)
        assert p.returncode == 0, p.stderr[-2000:]
        ran = json.loads(p.stdout)
    starts = [source[: source.index(f"class M{n}(")].count("\n") + 1 for n in range(count)]
    errors: dict[int, str] = {}
    for x in report.errors:
        line, message = x[len(str(path)) + 1 :].split(":", 1)
        n = max(i for i, s in enumerate(starts) if s <= int(line))
        errors.setdefault(n, message.strip())
    wrong = [n for n in range(count) if ran[str(n)] and n not in errors]
    missed = [n for n in range(count) if not ran[str(n)] and n in errors]
    good = sum(not ran[str(n)] for n in range(count))
    for n in wrong:
        print(f"WRONGLY ACCEPTED, {ran[str(n)]}\n{programs[n]}")
    for n in missed:
        print(f"rejected but runs: {errors[n][:300]}\n{programs[n]}")
    print(
        f"seed {seed}: {count} modules, {good} right and {count - good} wrong; "
        f"{len(wrong)} wrongly accepted, {len(missed)} wrongly rejected"
    )
    sys.exit(bool(wrong))


if __name__ == "__main__":
    main()
