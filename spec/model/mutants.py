"""Would the fuzzer notice? Breaks one rule of the checker at a time, in a copy, and
counts how many random programs it takes to find an unsound acceptance.

    python3 spec/model/mutants.py [--programs N] [--jobs N] [--no-guard] [--confirm PATH] [NAME...]

It needs dune on the PATH. The first six bring back holes that the checker had
before 3cfc728, and "a guessed size is natural" one from before 91d2b5e. --no-guard
also takes out the check that a loop doesn't contradict what's known before it, which
can hide a mutant. Exits with 1 if a mutant survives.

With --confirm, each mutant checks all N programs, and proofs/'s checker is given its
derivations. This counts the functions that the mutant accepts and shouldn't, and what
that checker says of them. It exits with 1 if that's ever yes.
"""

import argparse
import concurrent.futures
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile

ROOT = pathlib.Path(__file__).resolve().parents[2]

MUTANTS = {
    "for: no check of the value before the loop": (
        'starts_as "the loop" before (at zero);',
        "",
    ),
    "for: nor of the one before a peeled loop": (
        'starts_as "the second iteration" second (at one)',
        "()",
    ),
    "for: a continue in a peeled first iteration": (
        "it may also end in a continue *)\n                  if leaves body then (",
        "*)\n                  if false && leaves body then (",
    ),
    "loop: the way out without a break": ("leave before;", ""),
    "an int that isn't known is a size": (
        "Option.iter (assume_sign label (Z3utils.mk_int v)) !inference;",
        "Z3utils.(add [ Z3.Arithmetic.mk_ge ctx (mk_int v) (mk_int_numeral 0) ]);",
    ),
    "and, or: every operand's facts are kept": (
        "| [] -> [ condition locals c ]",
        "| _ :: _ when true -> before @ [ condition locals c ] "
        + "| [] -> [ condition locals c ]",
    ),
    "for: a break changes nothing": (
        "?never before values =\n              if leaves body then (",
        "?never before values =\n              if false && leaves body then (",
    ),
    "for: a guessed size is natural": (
        "let d = Z3utils.possible_dim e in",
        "let d = Z3utils.add_to_solver e in",
    ),
    "for: a peeled loop always runs": (
        "else finish exits ~never before (at count)",
        "else finish exits before (at count)",
    ),
    "for: the normal end exists in spite of a break": (
        "              if leaves body then (\n                let where c f =",
        "              if leaves body then (\n                "
        + "List.iter assume_sizes values;\n                let where c f =",
    ),
    "for: the invariant isn't checked": ("check ~leave zero at;", ""),
    "if: the else branch isn't joined": (
        "here (fun () -> merge c (local x la) (local x lb))",
        "here (fun () -> ignore (merge c (local x la) (local x lb)); local x la)",
    ),
    "a call's requires isn't checked": (
        "when (if inferable c then prove_or_infer else Z3utils.prove) e ->",
        "when ignore e; true ->",
    ),
    "the solver proves everything": (
        "open Z3utils\n",
        "module Z3utils = struct include Z3utils let prove _ = true "
        + "let prove_int_eq _ _ = true end open Z3utils\n",
    ),
}

GUARD = ("if possible && not (satisfiable ()) then", "if false && possible then")


def attempt(name, tmp, programs, guard=True, confirm=None):
    edits = [MUTANTS[name]] + ([] if guard else [GUARD])
    copy = pathlib.Path(tmp) / re.sub(r"\W+", "-", name)
    shutil.copytree(
        ROOT / "checker", copy, ignore=shutil.ignore_patterns("_build", "_opam")
    )
    source = copy / "src/typing.ml"
    text = source.read_text()
    for old, new in edits:
        if text.count(old) != 1:
            return name, "the code that it changes is no longer there"
        text = text.replace(old, new)
    source.write_text(text)
    # unused names are only warnings in the release profile
    build = [
        "dune",
        "build",
        "--root=.",
        "--profile=release",
        "./bin/shapecheck.exe",
    ]
    out = subprocess.run(build, cwd=copy, capture_output=True, text=True, check=False)
    exe = copy / "_build/default/bin/shapecheck.exe"
    if out.returncode or not exe.exists():
        return name, "doesn't build: " + out.stderr[-400:]
    fuzz = [
        sys.executable,
        ROOT / "spec/model/fuzz.py",
        f"--programs={programs}",
        f"--checker={exe}",
        f"--confirm={confirm}" if confirm else "--stop",
    ]
    out = subprocess.run(fuzz, capture_output=True, text=True, check=False)
    if confirm:
        counts = {
            k: int(v)
            for v, k in re.findall(r"^ *(\d+) +(.*)$", out.stdout, re.MULTILINE)
        }
        wrong = counts.get("wrongly accepted by the checker", 0)
        no, uncovered = (
            counts.get(f"of which confirm says: {v}", 0) for v in ("no", "not covered")
        )
        yes = wrong - no - uncovered
        if yes or out.returncode or not counts:
            found = "MISSED"
        else:
            found = "caught" if wrong else "nothing to catch"
        return name, (
            f"{found}: accepts {wrong} functions wrongly. confirm says no to {no} "
            f"and yes to {yes}, and doesn't cover {uncovered}"
        )
    found = re.search(r"stopped after (\d+)", out.stdout)
    if found:
        return name, f"caught within {found[1]} programs"
    return name, f"SURVIVES {out.stdout[-60:]}{out.stderr[-300:]}"


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--programs", type=int, default=20000)
    ap.add_argument("--jobs", type=int, default=5)
    ap.add_argument("--no-guard", action="store_true")
    ap.add_argument("--confirm", type=pathlib.Path)
    ap.add_argument("names", nargs="*", default=list(MUTANTS))
    o = ap.parse_args()
    failed = 0
    with (
        tempfile.TemporaryDirectory() as tmp,
        concurrent.futures.ThreadPoolExecutor(o.jobs) as pool,
    ):
        tasks = [
            pool.submit(attempt, n, tmp, o.programs, not o.no_guard, o.confirm)
            for n in o.names
        ]
        for t in concurrent.futures.as_completed(tasks):
            name, result = t.result()
            failed += not result.startswith(("caught", "nothing to catch"))
            print(f"{name}: {result}", flush=True)
    sys.exit(failed > 0)


if __name__ == "__main__":
    main()
