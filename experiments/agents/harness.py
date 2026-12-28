"""Does the checker help an agent change a model? See docs/37-agents.md.

    python harness.py validate            each task's own solution passes its tests
    python harness.py setup ARM DIR ...   make a workspace for each task
    python harness.py grade DIR           run the hidden tests on the workspaces

A task is an edit to one of the goal models, a smoke run at one config, which
the agent sees, and hidden tests at others, which it doesn't."""

import json
import os
import re
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
PYTHON = os.environ.get("EXP_PYTHON", sys.executable)
CHECK = os.environ.get("EXP_CHECK", f"cd {ROOT}/frontend && python3 -m shapecheck")
sys.path.insert(0, str(HERE))
from tasks import TASKS  # noqa: E402

PRELUDE = """\
import sys, warnings
warnings.filterwarnings("ignore")
sys.path.insert(0, {dir!r})
import torch, torch.nn as nn, torch.nn.functional as F
torch.set_num_threads(1); torch.manual_seed(0)
from jaxtyping import install_import_hook
with install_import_hook("model", "beartype.beartype"):
    import model as M
"""


def original(name: str) -> str:
    """The model, without the header, which says that it's for a checker."""
    src = (ROOT / "examples" / "goal" / f"{name}.py").read_text()
    return re.sub(r'\A""".*?"""\n+', "", src, flags=re.S)


def edited(task) -> str:
    src = original(task.model)
    for old, new in task.solution:
        assert old in src, (task.id, old)
        src = src.replace(old, new)
    return src


def run(code: str, where: Path, annotations: bool = False) -> str:
    """"" if the code runs, and otherwise its error. A wrong annotation is an
    error only with annotations, since the model itself may be right."""
    prelude = PRELUDE.format(dir=str(where))
    code = (prelude if annotations else re.sub(r"\nfrom jaxt.*\n.*\n    ", "\n", prelude)) + code
    try:
        r = subprocess.run([PYTHON, "-B", "-c", code], capture_output=True, text=True, timeout=240)
    except subprocess.TimeoutExpired:
        return "timeout"
    return "" if r.returncode == 0 else (r.stderr.strip().splitlines() or ["failed"])[-1][:300]


def tests(task, where: Path, annotations: bool = False) -> list[str]:
    """What each hidden test gives."""
    return [run(task.setup + "\n" + t, where, annotations) for t in task.hidden]


def grade_one(task, where: Path) -> dict:
    shape = subprocess.run(
        f"{CHECK} {where}/model.py", shell=True, capture_output=True, text=True
    ).stdout
    errors = [x for x in shape.splitlines() if x.startswith("/") and ": note:" not in x]
    results = tests(task, where)
    return {
        "task": task.id,
        "smoke": run(task.setup + "\n" + task.smoke, where, True),
        "hidden": results,
        "passed": not any(results),
        "annotations": tests(task, where, True),
        "checks": any(re.search(r": ok \(", x) for x in errors),
        "checker": [x.split("model.py:", 1)[-1][:220] for x in errors][:6],
    }


def setup(arm: str, out: Path, ids: list[str]) -> None:
    for task in TASKS:
        if ids and task.id not in ids:
            continue
        d = out / task.id
        d.mkdir(parents=True)
        (d / "model.py").write_text(original(task.model))
        (d / "TASK.md").write_text(task.prompt.strip() + "\n")
        (d / "smoke.py").write_text(
            PRELUDE.format(dir=str(d)) + task.setup + "\n" + task.smoke + '\nprint("smoke run: ok")\n'
        )
        scripts = {"smoke": f"exec {PYTHON} -B {d}/smoke.py"}
        if arm == "checker":
            scripts["shapecheck"] = f"{CHECK} {d}/model.py"
        if arm == "python":
            scripts["py"] = f'cd {d} && exec {PYTHON} -B "$@"'
        for name, line in scripts.items():
            (d / name).write_text(f"#!/bin/sh\n{line}\n")
            (d / name).chmod(0o755)


def main() -> None:
    what, *args = sys.argv[1:]
    with ThreadPoolExecutor(5) as pool:
        if what == "setup":
            setup(args[0], Path(args[1]).resolve(), args[2:])
        elif what == "grade":
            dirs = [(t, Path(args[0]).resolve() / t.id) for t in TASKS]
            jobs = [pool.submit(grade_one, t, d) for t, d in dirs if d.exists()]
            print(json.dumps([j.result() for j in jobs], indent=1))
        elif what == "validate":
            with tempfile.TemporaryDirectory() as tmp:
                jobs = []
                for t in TASKS:
                    if args and t.id not in args:
                        continue
                    for kind, src in [("before", original(t.model)), ("solved", edited(t))]:
                        d = Path(tmp) / t.id / kind
                        d.mkdir(parents=True)
                        (d / "model.py").write_text(src)
                        jobs.append((t, kind, pool.submit(grade_one, t, d)))
                for t, kind, job in jobs:
                    r = job.result()
                    good = not (r["smoke"] or any(r["hidden"] + r["annotations"])) if kind == "solved" else not r["passed"]
                    line = f"{'ok ' if good else 'BAD'} {t.id} {kind}: "
                    print(line + (f"checks={r['checks']}" if kind == "solved" else ""))
                    if not good:
                        print("   ", r["smoke"], r["hidden"], r["annotations"])
                    if kind == "solved" and not r["checks"]:
                        print("    checker:", *r["checker"][:3], sep="\n      ")


if __name__ == "__main__":
    main()
