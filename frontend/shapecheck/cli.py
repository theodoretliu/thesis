"""python -m shapecheck [--dump-ir] FILE...: check jaxtyping-annotated Python
files with the OCaml shape checker."""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
from collections import Counter
from collections.abc import Sequence
from dataclasses import dataclass
from pathlib import Path

from . import ir
from .signatures import FrontendError
from .translate import Stubs, load_stubs, translate

FRONTEND = Path(__file__).resolve().parent.parent
DEFAULT_STUBS = FRONTEND / "stubs"
DEFAULT_CHECKER = FRONTEND.parent / "checker" / "_build" / "default" / "bin" / "shapecheck.exe"


@dataclass
class Report:
    errors: list[str]  # "path:line: message"
    notes: list[str]
    checked: int  # functions whose bodies went to the checker
    passed: list[str]  # functions whose bodies checked without errors, in every variant and case
    inferred: dict[str, list[str]]  # preconditions the checker added, e.g. n >= 0


def checker_path(explicit: str | None = None) -> Path:
    path = Path(explicit or os.environ.get("SHAPECHECK_CHECKER") or DEFAULT_CHECKER)
    if not path.exists():
        raise FrontendError(
            f"the checker isn't built at {path}; run `dune build` in checker/ "
            "(or set SHAPECHECK_CHECKER)"
        )
    return path


def run_checker(program: ir.Json, checker: Path) -> list[dict]:
    proc = subprocess.run([str(checker)], input=json.dumps(program), capture_output=True, text=True)
    if proc.returncode not in (0, 1):
        raise FrontendError(f"the checker failed: {proc.stderr.strip()}")
    return json.loads(proc.stdout)["results"]


# the checker reports a statement as "in f, line 7, `z = x @ w`: ..."
LOCATED = re.compile(r"in (\S+), line (\d+), (.*)", re.S)


def alike(messages: list[tuple[int, str]], specialised: dict[str, str]) -> list[tuple[int, str]]:
    """The messages about a class's specialisations, with those that say the
    same of several as one: about the class, if they're about all of them."""
    names = sorted(specialised, key=len, reverse=True)
    count = Counter(specialised.values())
    groups: dict[tuple[int, str], list[str]] = {}
    about: dict[tuple[int, str], set[str]] = {}
    for line, message in messages:
        general, found = message, set()
        for n in names:
            if n in general:
                general = general.replace(n, specialised[n])
                found.add(n)
        groups.setdefault((line, general), []).append(message)
        about.setdefault((line, general), set()).update(found)
    out = []
    for (line, general), ms in groups.items():
        found = about[line, general]
        if found and len(found) == sum(count[c] for c in {specialised[n] for n in found}):
            out.append((line, general))
            continue
        more = len(set(ms)) - 1
        out.append(
            (line, ms[0] + (f" (and so {more} other case{'s'[: more - 1]})" if more else ""))
        )
    return out


# what the checker says of a call that contradicts what the function asserts
ALWAYS_FAILS = "this call always fails: "


def check_file(path: Path, stubs: Stubs, checker: Path) -> Report:
    source = path.read_text()
    program, t = translate(source, stubs, str(path))
    errors = [
        (e.line, f"in {e.function}: {e.message}" if e.function else e.message) for e in t.errors
    ]
    # a function with Optional parameters is several checker functions
    lines = {v: t.functions[name].node.lineno for v, name in t.owners.items()}
    results = run_checker(program, checker) if program["functions"] else []
    # an assert that can't hold in one case is what rules the case out. it's an error
    # if there's one in all of them
    bodies = {f["name"] for f in program["functions"] if f["body"] is not None}
    works = {
        t.owners.get(r["name"], r["name"])
        for r in results
        if r["name"] in bodies and r["fails"] is None
    }
    for r in results:
        if r["fails"] is not None and t.owners.get(r["name"], r["name"]) not in works:
            r["error"] = r["fails"]
    failing = {t.owners.get(r["name"]) for r in results if r["error"] is not None}
    # a network that a function makes can't run if no way to call it works
    networks: dict[str, list[str | None]] = {}
    for r in results:
        if r["name"] in t.made_by:
            networks.setdefault(t.made_by[r["name"]], []).append(r["error"])
    results = [r for r in results if r["name"] not in t.made_by]
    unable = {name for name, es in networks.items() if None not in es} - failing
    for name in sorted(unable):
        m = LOCATED.match(networks[name][0])
        line, message = (int(m.group(2)), m.group(3)) if m else (lines[name], networks[name][0])
        errors.append((line, f"in {name}: what this makes can't run: {message}"))
    seen = set()
    impossible = []
    for r in results:
        if r["error"] is None:
            continue
        m = LOCATED.match(r["error"])
        if (
            m
            and ALWAYS_FAILS in m.group(3)
            and t.owners.get(r["name"], r["name"]).rpartition(".")[0] in t.unused
        ):
            # a case of a class that can't work, and that nothing makes
            impossible.append((int(m.group(2)), f"{m.group(1)} can't run: {m.group(3)}"))
            r["error"] = None
            continue
        if m:
            # the same error in several cases of a function is reported once
            key = (t.owners.get(r["name"], r["name"]), m.group(2), m.group(3))
            if key not in seen:
                errors.append((int(m.group(2)), f"in {m.group(1)}, {m.group(3)}"))
            seen.add(key)
        else:
            errors.append((lines.get(r["name"], 1), r["error"]))
    # a function's cases share its signature, so what they infer is reported
    # once, for the function
    cases = {f["name"] for f in program["functions"] if "group" in f}
    inferred = {
        r["name"]: r["inferred"] for r in results if r.get("inferred") and r["name"] not in cases
    }
    notes = (
        [(n.line, n.message) for n in t.notes]
        + impossible
        + [
            (lines.get(name, 1), f"{name} requires {', '.join(cs)} (inferred from its body)")
            for name, cs in inferred.items()
        ]
    )
    assumed = {r["name"]: r["assumed"] for r in results if r.get("assumed")}
    notes += [
        (lines.get(name, 1), f"{name} assumes {', '.join(cs)}, which the checker can't know")
        for name, cs in assumed.items()
    ]
    notes.sort(key=lambda n: n[0])
    failed = {r["name"] for r in results if r["error"] is not None} | unable
    ok = {
        f["name"]: f["body"] is not None and f["name"] not in failed for f in program["functions"]
    }
    origins = {n: [n] for n in t.functions if n.rpartition(".")[0] not in t.specialised}
    origins |= t.origins

    def each(names: list[str], test) -> list[bool]:
        """test for every variant and case of the functions."""
        fs = [t.functions.get(n) for n in names]
        return [
            f is not None and test(c)
            for f in fs
            for v in (f.variants if f else [None])
            for c in (v.cases if v else [None])
        ]

    checked = sum(any(each(ns, lambda c: c.body is not None)) for ns in origins.values())
    passed = [n for n, ns in origins.items() if (xs := each(ns, lambda c: ok[c.name])) and all(xs)]
    errors, notes = alike(errors, t.specialised), alike(notes, t.specialised)
    errors.sort(key=lambda e: e[0])
    return Report(
        errors=[f"{path}:{line}: {msg}" for line, msg in errors],
        notes=[f"{path}:{line}: note: {msg}" for line, msg in notes],
        checked=checked,
        passed=passed,
        inferred=inferred,
    )


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(prog="shapecheck", description=__doc__)
    parser.add_argument("files", nargs="+", type=Path)
    parser.add_argument("--dump-ir", action="store_true", help="print the IR instead of checking")
    parser.add_argument(
        "--stubs", action="append", type=Path, default=[], help="another stub directory"
    )
    parser.add_argument("--checker", help="the shapecheck executable (default: checker/_build)")
    args = parser.parse_args(argv)

    try:
        stubs = load_stubs([DEFAULT_STUBS] + args.stubs)
        if args.dump_ir:
            failed = False
            for path in args.files:
                program, t = translate(path.read_text(), stubs, str(path))
                print(ir.dumps(program))
                for e in t.errors:
                    failed = True
                    where = f"in {e.function}: " if e.function else ""
                    print(f"{path}:{e.line}: {where}{e.message}", file=sys.stderr)
            return 1 if failed else 0
        checker = checker_path(args.checker)
        failed = False
        for path in args.files:
            report = check_file(path, stubs, checker)
            for line in report.notes + report.errors:
                print(line)
            if report.errors:
                failed = True
            else:
                n = report.checked
                print(f"{path}: ok ({n} function{'' if n == 1 else 's'} checked)")
        return 1 if failed else 0
    except FrontendError as e:
        print(f"shapecheck: {e.message}", file=sys.stderr)
        return 2
