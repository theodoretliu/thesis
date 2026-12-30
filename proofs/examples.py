"""Confirms the derivations of the examples, and that the wrong ones can't be.

    python3 proofs/examples.py [--confirm PATH] [--z3 PATH] [NAME...]

Build the checker (checker/) and confirm (proofs/) first. Every function that
examples/pass and examples/goal define has to be confirmed, but for those in
UNCONFIRMED, which have to give the reason that's there. For examples/fail, the
derivation is forged to say that everything checks, and none of the functions that the
checker rejects may be confirmed, but for one whose only error is a call that always
fails: it stops at an assert, so it never gets a shape wrong, which is all that's
proved. A claim that leaves out a condition, of what only one case of a function
asserts, may not be confirmed either. Exits with 1 otherwise.
"""

import argparse
import collections
import json
import pathlib
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = pathlib.Path(__file__).resolve().parents[1]
CHECKER = ROOT / "checker/_build/default/bin/shapecheck.exe"

TIMEOUTS = (10_000, 60_000)  # milliseconds for a step
UNPROVED = "a step isn't proved"

RUN = "its signature has a run of dims that broadcasts, in a parameter"
OVER = "a comprehension over a shape"
BLOCK = "norm_layer=nn.LayerNorm,act_layer=nn.GELU"
PARTIAL = "norm_layer=partial(torch.nn.LayerNorm,eps=1e-06),act_layer=nn.GELU"
STAGE = (
    "depth=2,norm_layer=nn.LayerNorm,input_resolution=(7,7),window_size=7,"
    "downsample=PatchMerging"
)
SIDE = "min(input_resolution[0],input_resolution[1])"
ALWAYS_FAILS = "this call always fails: "
UNCONFIRMED = {
    ("llama", "reshape_for_broadcast"): OVER,
    ("rope", "scale_last"): OVER,
    ("masks", "masked_softmax"): RUN,
    ("masks", "masked_softmax[dropout=None]"): RUN,
    ("transformer", "attention"): RUN,
    ("transformer", "attention[dropout=None]"): RUN,
    ("llama", "FeedForward.__init__[ffn_dim_multiplier!=None]"): (
        "it assumes int(ffn_dim_multiplier * hidden_dim) >= 0"
    ),
    **{
        ("swin", f"SwinTransformerBlock[{BLOCK},{case}].__init__"): (
            "it assumes int(dim * mlp_ratio) >= 0"
        )
        for case in (
            f"window_size>={SIDE}",
            f"window_size<{SIDE},shift_size>0",
            f"window_size<{SIDE},shift_size<=0",
        )
    },
    # a last stage that makes its image smaller, which can't run and nothing makes
    **{
        ("swin", f"BasicLayer[drop_path={rates},{STAGE}].forward"): (
            "the checker rejects it"
        )
        for rates in (
            "[0.1818181872367859,0.20000000298023224]",
            "[0.2869565188884735,0.30000001192092896]",
        )
    },
    **{
        ("sam", f"Block[{PARTIAL},{case}].__init__"): (
            "it assumes int(dim * mlp_ratio) >= 0"
        )
        for case in (
            "use_rel_pos=False,input_size=None,window_size=0",
            "use_rel_pos=False,input_size=None,window_size!=0",
            "use_rel_pos=True,input_size=None,window_size!=0",
            "use_rel_pos=False,input_size=given",
            "use_rel_pos=True,input_size=given",
        )
    },
    ("settings", "SwiGLU.__init__[scale!=None]"): (
        "it assumes int(scale * hidden) >= 0"
    ),
}


def without_conditions(claim):
    """Forge a function's claim to say that what only one case asserts always holds.
    Returns whether there was any. A quotient is only known if its divisor is positive,
    so `if n > 0` may go without saying."""
    forged = [
        p[2] if p[0] == "When" and p[1][:2] != ["Lt", ["Int", 0]] else p
        for p in claim["passes"]
    ]
    changed = forged != claim["passes"]
    claim["passes"] = forged
    return changed


def confirm(o, path, forge=None):
    """The checker's answers for a file, and confirm's, by function. forge may be
    "ok", for a claim that everything checks, or "conditions": then it's about the
    functions whose claims were changed."""
    dump = [sys.executable, "-m", "shapecheck", "--dump-ir", str(path)]
    p = subprocess.run(
        dump, cwd=ROOT / "frontend", check=False, capture_output=True, text=True
    )
    if p.returncode:
        return None  # the frontend rejects it
    out = subprocess.run(
        [CHECKER, "--derivation"],
        input=p.stdout,
        check=False,
        capture_output=True,
        text=True,
    ).stdout
    answers = json.loads(out)
    if forge == "ok":
        for claim in answers["derivation"]:
            claim.update(ok=True, assumed=[])
    if forge == "conditions":
        forged = {c["name"] for c in answers["derivation"] if without_conditions(c)}
        if not forged:
            return {}, {}
    with tempfile.TemporaryDirectory() as tmp:
        program = pathlib.Path(tmp, "program.json")
        derivation = pathlib.Path(tmp, "derivation.json")
        program.write_text(p.stdout)
        derivation.write_text(json.dumps(answers))
        # Z3's time limit is by the clock, so on a busy machine it may give up on a
        # step that it can prove. more time can't make it prove a wrong one
        for ms in TIMEOUTS:
            q = subprocess.run(
                [o.confirm, program, derivation, "--json", "--z3", o.z3]
                + ["--timeout", str(ms)],
                check=False,
                capture_output=True,
                text=True,
            )
            if q.returncode not in (0, 1):
                sys.exit(f"{path}: {q.stderr}")
            said = {v["name"]: v for v in map(json.loads, q.stdout.splitlines())}
            if forge or not any(UNPROVED in (v["why"] or "") for v in said.values()):
                break
    if forge == "conditions":
        said = {f: v for f, v in said.items() if f in forged}
    return {r["name"]: r for r in answers["results"]}, said


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument(
        "--confirm", default=ROOT / "proofs/.lake/build/bin/confirm", type=pathlib.Path
    )
    ap.add_argument("--z3", default="z3")
    ap.add_argument("--jobs", default=6, type=int, help="files at a time")
    ap.add_argument("names", nargs="*")
    o = ap.parse_args()
    wrong = 0
    n = collections.Counter()
    seen = set()
    files = [
        (kind, path)
        for kind in ("pass", "goal", "fail")
        for path in sorted((ROOT / "examples" / kind).glob("*.py"))
        if not path.stem.startswith("run_") and (not o.names or path.stem in o.names)
    ]
    with ThreadPoolExecutor(o.jobs) as pool:
        passing = [path for kind, path in files if kind == "pass"]
        forged = pool.map(lambda p: confirm(o, p, "conditions"), passing)
        every = pool.map(
            lambda f: confirm(o, f[1], "ok" if f[0] == "fail" else None), files
        )
        for path, got in zip(passing, forged):
            for f, v in got[1].items() if got else ():
                n["functions with a condition left out of a claim"] += 1
                n[f"  confirm says of those: {v['verdict']}"] += 1
                if v["verdict"] == "yes":
                    wrong += 1
                    print(f"{path}: {f}: yes, though a condition was left out")
        for (kind, path), got in zip(files, every):
            if got is None:
                continue
            name = path.stem
            answers, said = got
            for f, v in said.items():
                if kind == "fail":
                    if answers[f]["error"] is None:
                        continue
                    if ALWAYS_FAILS in answers[f]["error"]:
                        n["functions that always stop at an assert"] += 1
                        n[f"  confirm says of them: {v['verdict']}"] += 1
                        continue
                    n["wrong functions, with a forged derivation"] += 1
                    n[f"  confirm says: {v['verdict']}"] += 1
                    if v["verdict"] == "yes":
                        wrong += 1
                        print(f"{path}: {f}: yes, to {answers[f]['error']}")
                    continue
                n[f"{kind}: functions"] += 1
                n[f"{kind}:   {v['verdict']}"] += 1
                n[f"{kind}: obligations"] += v["obligations"]
                n[f"{kind}:   of which for Z3"] += v["z3"]
                n[f"{kind}: relies on a function that isn't confirmed"] += bool(
                    v["relies"]
                )
                seen.add((name, f))
                if v["why"] != UNCONFIRMED.get((name, f)):
                    wrong += 1
                    print(f"{path}: {f}: {v['verdict']}: {v['why']}")
    if not o.names:
        for key in UNCONFIRMED.keys() - seen:
            wrong += 1
            print(f"{key} isn't there")
    for k, v in n.items():
        print(f"{v:8} {k}")
    sys.exit(wrong > 0)


if __name__ == "__main__":
    main()
