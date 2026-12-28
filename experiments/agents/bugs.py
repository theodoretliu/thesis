"""Which bugs does a smoke run miss, and does the checker catch them?

    python bugs.py N SEED [TASK ...]

Makes N random one-place changes to each task's solution, in the functions
that work on shapes: an int, an operator, an axis, or one setting for another.
For each, it runs the smoke run, the hidden tests and the checker, and prints
a line of JSON. Only solutions that the checker accepts are used."""

import ast
import copy
import json
import random
import re
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from harness import CHECK, edited, run
from tasks import TASKS

SKIP = {"loss", "sample_top_p", "make_masks", "subsequent_mask", "__post_init__"}


def ints_of(cls: ast.AST) -> list[str]:
    """self.x and config.x that a class uses in arithmetic or as sizes."""
    out = set()
    for n in ast.walk(cls):
        parts = []
        if isinstance(n, ast.BinOp) and not isinstance(n.op, (ast.MatMult, ast.BitAnd)):
            parts = [n.left, n.right]
        if isinstance(n, ast.Call) and ast.unparse(n.func).split(".")[-1] in (
            "Linear", "view", "Embedding", "reshape", "zeros", "ones", "Conv1d", "Conv2d", "split"
        ):  # fmt: skip
            parts = n.args
        out |= {ast.unparse(p) for p in parts if isinstance(p, (ast.Attribute, ast.Name))}
    return sorted(x for x in out if not re.search(r"\b(x|y|q|k|v|mask|scores|att|bias|out|res)$", x))


def changes(tree: ast.Module):
    """Every change, as (function, node, new node)."""
    for scope in tree.body:
        if not isinstance(scope, (ast.ClassDef, ast.FunctionDef)):
            continue
        ints = ints_of(scope)
        fns = [n for n in ast.walk(scope) if isinstance(n, ast.FunctionDef) and n.name not in SKIP]
        for f in fns:
            notes = {id(m) for a in f.args.args if a.annotation for m in ast.walk(a.annotation)}
            notes |= {id(m) for m in ast.walk(f.returns)} if f.returns else set()
            names = {n.arg for n in f.args.args} | {n.id for n in ast.walk(f) if isinstance(n, ast.Name)}
            usable = [x for x in ints if x.split(".")[0] in names]
            for n in (m for s in f.body for m in ast.walk(s)):
                if id(n) in notes:
                    continue
                if isinstance(n, ast.Constant) and type(n.value) is int:
                    yield f, n, ast.Constant(n.value + 1)
                    if n.value > 0:
                        yield f, n, ast.Constant(n.value - 1)
                if isinstance(n, ast.BinOp) and isinstance(n.op, (ast.Mult, ast.FloorDiv, ast.Add, ast.Sub)):
                    yield f, n, n.left
                    if isinstance(n.op, (ast.Add, ast.Mult)):
                        yield f, n, n.right
                    if isinstance(n.op, ast.Sub):
                        yield f, n, ast.BinOp(n.left, ast.Add(), n.right)
                if isinstance(n, (ast.Name, ast.Attribute)) and ast.unparse(n) in usable:
                    if isinstance(n.ctx, ast.Load):
                        for x in usable:
                            if x != ast.unparse(n):
                                yield f, n, ast.parse(x, mode="eval").body
                if isinstance(n, ast.Call) and isinstance(n.func, ast.Attribute):
                    if n.func.attr in ("transpose", "contiguous", "unsqueeze"):
                        yield f, n, n.func.value


class Swap(ast.NodeTransformer):
    def __init__(self, old, new):
        self.old, self.new = old, new

    def visit(self, n):
        return copy.deepcopy(self.new) if n is self.old else self.generic_visit(n)


def one(task, i: int, src: str, what: str, where: Path) -> dict:
    where.mkdir(parents=True)
    (where / "model.py").write_text(src)
    smoke = run(task.setup + "\n" + task.smoke, where, True)
    hidden = "\n".join(task.hidden)
    fails = run(task.setup + "\n" + hidden, where)
    out = subprocess.run(f"{CHECK} {where}/model.py", shell=True, capture_output=True, text=True)
    errors = [x for x in out.stdout.splitlines() if x.startswith("/") and ": note:" not in x]
    ok = any(re.search(r": ok \(", x) for x in errors)
    first = "" if ok or not errors else errors[0].split("model.py:", 1)[-1][:160]
    return dict(task=task.id, i=i, change=what, smoke=smoke[:120], hidden=fails[:120], ok=ok, error=first)


def main() -> None:
    count, seed, *ids = sys.argv[1:]
    with tempfile.TemporaryDirectory() as tmp, ThreadPoolExecutor(5) as pool:
        jobs = []
        for task in TASKS:
            if task.id not in ids:
                continue
            tree = ast.parse(edited(task))
            every = list(changes(tree))
            random.Random(f"{seed}{task.id}").shuffle(every)
            for i, (f, old, new) in enumerate(every[: int(count)]):
                # the transformer changes the tree in place, so it gets a fresh one
                memo = {}
                mine = copy.deepcopy(tree, memo)
                src = ast.unparse(Swap(memo[id(old)], new).visit(mine))
                what = f"{f.name}:{old.lineno}: {ast.unparse(old)} -> {ast.unparse(new)}"
                jobs.append(pool.submit(one, task, i, src, what, Path(tmp) / f"{task.id}{i}"))
        for j in jobs:
            print(json.dumps(j.result()), flush=True)


if __name__ == "__main__":
    main()
