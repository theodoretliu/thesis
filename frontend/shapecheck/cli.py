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
from collections.abc import Callable, Sequence
from dataclasses import dataclass, replace
from pathlib import Path
from typing import Any

from . import calls, gather, ir, toplevel, unrun, values, vision
from .signatures import FrontendError
from .translate import Stubs, Translator, load_stubs, translate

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
    top_level: bool  # whether any code at the top level of the file was checked
    followed: list[str]  # functions that were checked where the top level calls them
    tried: list[str]  # networks that nothing here runs, and that work on some input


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
        code = proc.returncode
        how = f"was stopped by signal {-code}" if code < 0 else f"failed with exit code {code}"
        raise FrontendError(f"the checker {how}: {proc.stderr.strip()}")
    return json.loads(proc.stdout)["results"]


# the checker reports a statement as "in f, line 7, `z = x @ w`: ..."
LOCATED = re.compile(r"in (the top level|\S+), line (\d+), (.*)", re.S)


# what the checker says of a statement at the top level that it can't follow, and
# that may well be right
LIMITS = re.compile(
    "only an array can be in a list|can't unpack|given tuple|isn't supported|is only supported|"
    # a tuple of arrays, and an annotation that's a name like ArrayLike
    r"expected an int in a shape, got array|^`[^`]*`: annotation of \S+ \(array\[\*_|"
    # one that takes a shape too
    r"nn\.LayerNorm\.__init__: .*given shape|"
    # total = 0, and then total = total + x in a loop
    r"it's Literal\[-?\d+\] before the first iteration, array of shape"
)
MAX_RERUNS = 20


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
    misuses = list(t.misuses.values())
    # a function with Optional parameters is several checker functions
    lines = {v: t.functions[name].node.lineno for v, name in t.owners.items()}
    results = run_checker(program, checker) if program["functions"] else []
    # the checker stops at the first error in a function. a script's is reported, and
    # then the rest is checked without that statement
    found: dict[int, str | None] = {}
    top = next((r for r in results if r["name"] == toplevel.NAME), None)
    while top is not None and len(found) < MAX_RERUNS:
        m = LOCATED.match(top["error"] or top["fails"] or "")
        line = int(m.group(2)) if m else None
        if line is None or line in found:
            break
        limit = LIMITS.search(m.group(3))
        found[line] = m.group(3) if limit else None
        if not limit:
            errors.append((line, f"in {m.group(1)}, {m.group(3)}"))
        again, t2 = translate(source, stubs, str(path), found)
        t.notes = [n for n in t2.notes]
        t.top_level = t2.top_level
        errors += [
            (e.line, f"in {e.function}: {e.message}")
            for e in t2.errors
            if e.function == toplevel.NAME and e not in t.errors
        ]
        t.errors = t2.errors
        rerun = [r for r in run_checker(again, checker) if r["name"] == toplevel.NAME]
        top.update(rerun[0] if rerun else {"error": None, "fails": None})
    tried: list[str] = []
    if t.shapeless and not t.errors:
        wrong_networks, tried = unrun_networks(source, stubs, path, checker, t)
        errors += wrong_networks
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
    unsure = set()  # constructors that may only work for some sizes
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
        cls, _, method = t.owners.get(r["name"], r["name"]).rpartition(".")
        if (
            m
            and method == "__init__"
            and t.specialised.get(cls, cls) in t.hinted
            and ALWAYS_FAILS not in m.group(3)
        ):
            why = f"`{m.group(1)}` isn't checked: it may not work for every size: {m.group(3)}"
            impossible.append((int(m.group(2)), why))
            unsure.add(t.owners.get(r["name"], r["name"]))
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
    origins = {
        n: [n]
        for n in t.functions
        if n.rpartition(".")[0] not in t.specialised
        and n != toplevel.NAME
        and not n.startswith(vision.PREFIX)
    }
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

    checked = sum(
        any(each(ns, lambda c: c.body is not None)) and not unsure.intersection(ns)
        for ns in origins.values()
    )
    passed = [n for n, ns in origins.items() if (xs := each(ns, lambda c: ok[c.name])) and all(xs)]
    # what can't work whatever the shapes are is said once, and not also as something
    # that isn't supported
    errors = [e for e in errors if e[0] not in t.misuses]
    errors += [(m.line, f"in {m.function or toplevel.NAME}: {m.message}") for m in misuses]
    wrong = {m.function for m in misuses}
    passed = [n for n in passed if n not in wrong]
    errors, notes = alike(errors, t.specialised), alike(notes, t.specialised)
    followed = t.followed.functions.items()

    def place(line: int, message: str) -> tuple[int, str]:
        """What a function that's followed is called, and its names."""
        for name, fn in followed:
            if fn.lineno <= line <= (fn.end_lineno or fn.lineno):
                message = message.replace(f"in {toplevel.NAME}", f"in {name}", 1)
        if line in t.gathered_lines:
            message = gather.said(message)
        return line, vision.said(values.said(calls.unmarked(message)))

    errors, notes = [place(*e) for e in errors], [place(*n) for n in notes]
    errors.sort(key=lambda e: e[0])
    return Report(
        errors=[f"{path}:{line}: {msg}" for line, msg in errors],
        notes=[f"{path}:{line}: note: {msg}" for line, msg in notes],
        checked=checked,
        top_level=t.top_level,
        followed=sorted(t.followed.functions),
        tried=tried,
        passed=passed,
        inferred=inferred,
    )


def unrun_networks(
    source: str, stubs: Stubs, path: Path, checker: Path, t: Translator
) -> tuple[list[tuple[int, str]], list[str]]:
    """The errors of networks that the file never runs, and those that work on some
    input (see unrun.py)."""
    tries = unrun.Tries(set(t.ran))
    names_of: dict[str, str] = {}  # each network's class

    def attempt() -> tuple[list[dict[str, Any]], Callable[[set[str]], list[dict[str, Any]]]]:
        """The program with the tries, and what checks some of them."""
        program, t2 = translate(source, stubs, str(path), None, tries)
        names_of.update(t2.specialised)
        names = {x.name() for x in tries.tries}
        for f in program["functions"]:
            if f["name"] not in names and not f["name"].endswith(".__init__"):
                f["body"] = None

        def check(chosen: set[str]) -> list[dict[str, Any]]:
            unused = names - chosen
            some = [{**f, "body": None} if f["name"] in unused else f for f in program["functions"]]
            return run_checker({**program, "functions": some}, checker)

        return program["functions"], check

    wrong: dict[str, tuple[unrun.Try, str]] = {}
    tried = set()
    for _ in range(2):
        functions, check = attempt()
        found = {f["name"] for f in functions}
        if not any(x.name() in found for x in tries.tries):
            break
        more: list[unrun.Try] = []
        # the usual sizes first: the others are only needed if a network fails on those
        usual = [x for x in tries.tries if x.usual]
        for chosen in [usual, tries.tries] if len(usual) < len(tries.tries) else [usual]:
            results = check({x.name() for x in chosen})
            more, failed, fine = unrun.outcome(functions, results, chosen)
            if len(fine) == len({x.group() for x in tries.tries}):
                break
        tried |= {names_of.get(x, x) for x in fine}
        wrong.update(failed)
        tries.tries = more
        if not more:
            break
    # with sizes like 2 * hidden_size in the errors, and not those that were tried
    tries.tries = [replace(x, any=True) for x, _ in wrong.values() if x.given]
    if tries.tries:
        _, check = attempt()
        by = {r["name"]: r for r in check({x.name() for x in tries.tries})}
        for group, (x, error) in wrong.items():
            r = by.get(x.name())
            if (
                r
                and r["error"]
                and r["always"]
                and unrun.line_of(r["error"]) == unrun.line_of(error)
            ):
                wrong[group] = (x, r["error"])
    errors = []
    for x, error in wrong.values():
        m = re.match(r"in .*?, line (\d+), (.*)", error, re.S)
        if m:
            name = f"{x.of or names_of.get(x.network, x.network)}.forward"
            what = "arguments and input" if x.given else "input"
            errors.append((int(m.group(1)), f"in {name}, for any {what}, {m.group(2)}"))
    return errors, sorted(tried)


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
                top = " and the top level" if report.top_level else ""
                calls = f", and calls to {', '.join(report.followed)}" if report.followed else ""
                if report.tried:
                    calls += f", and there are inputs for {', '.join(report.tried)}"
                print(f"{path}: ok ({n} function{'' if n == 1 else 's'}{top} checked{calls})")
        return 1 if failed else 0
    except FrontendError as e:
        print(f"shapecheck: {e.message}", file=sys.stderr)
        return 2
