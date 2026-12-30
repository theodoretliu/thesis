"""Random programs, looking for counterexamples to soundness.

    python3 spec/model/fuzz.py [--programs N] [--seed S] [--checker PATH] [--confirm PATH]

Each program is checked by the rules in calculus.py and, if it's there, by the
real checker. Whatever either accepts is run on the arguments that its signature
allows, in the box. A shape error, or a result of another shape, is reported with
the program, and the exit code is 1, as it is if the checker crashes. With --confirm, proofs/'s checker is given the
real one's derivations, and only what it says yes to counts: it has to reject what a
broken checker accepts.
"""

import argparse
import collections
import json
import os
import pathlib
import random
import subprocess
import sys
import tempfile

import calculus as c
from library import INT, LIBRARY, PRIMS, SIGS, A, sig

ROOT = pathlib.Path(__file__).resolve().parents[2]
CHECKER = ROOT / "checker/_build/default/bin/shapecheck.exe"
MAX_WORLDS = 3000
CRASHED = []  # the programs that the checker crashed on, which aren't tested

PARAMS = [
    [("x", A("a"))],
    [("x", A("a", "b"))],
    [("x", A("*S"))],
    [("x", A("*S", "a"))],
    [("x", A("a", "*S"))],
    [("x", A("a")), ("n", INT)],
    [("x", A("a", "b")), ("y", A("b", "a"))],
    [("x", A("*S")), ("y", A("*S"))],
    [("x", A("a", "*S")), ("y", A("b", "*S"))],
    [("x", A("*S", "a")), ("n", INT)],
    [("x", A("a", "a")), ("n", INT)],
    [("x", A("n")), ("n", INT)],
    [("x", A("a", 1)), ("y", A("a", "b"))],
    [("n", INT), ("m", INT)],
]


class Gen:
    """Builds a body by proposing statements, and mostly keeping those that the
    rules accept: random programs are nearly all wrong in the first line."""

    def __init__(self, rng, sigs):
        self.rng, self.sigs = rng, sigs

    def int(self, st):
        ints = [x for x, (k, _) in st.env.items() if k == "int" and x[0] != "_"]
        if ints and self.rng.random() < 0.7:
            return ["Var", self.rng.choice(ints)]
        return ["Lit", self.rng.choice([-1, 0, 0, 1, 1, 1, 2, 2, 3])]

    def test(self, st, calls=False):
        r = self.rng.random()
        if r < 0.2:
            return ["Unknown", []]
        if r > 0.93:
            return [
                self.rng.choice(["And", "Or"]),
                [self.test(st, c) for c in (False, calls)],
            ]
        t = [self.rng.choice(["Le", "Lt", "Eq"]), self.int(st), self.int(st)]
        if calls and r > 0.75:
            arrs = [x for x, (k, _) in st.env.items() if k == "arr"]
            if arrs:
                f = self.rng.choice(["atleast2", "atleast2", "size", "pick"])
                t[2] = ["Call", f, [["Var", self.rng.choice(arrs)]]]
        return ["Not", t] if r < 0.3 else t

    def call(self, st):
        f = self.rng.choice(list(self.sigs))
        if "f0" in self.sigs and self.rng.random() < 0.3:
            f = "f0"
        arrs = [x for x, (k, _) in st.env.items() if k == "arr"]
        args = []
        for _, t in self.sigs[f]["params"]:
            if t[0] == "Int":
                args.append(self.int(st))
            elif arrs:
                args.append(["Var", self.rng.choice(arrs)])
            else:
                return None
        kind = "arr" if self.sigs[f]["ret"][0] == "Array" else "int"
        return kind, ["Call", f, args]

    def propose(self, st, depth, in_loop):
        r = self.rng.random()
        if r < 0.10 and depth:
            t = self.test(st, calls=True)
            yes, no = "True", "True"
            if not c.calls(t):
                yes, no = c.Checker(self.sigs).test(st, t)
            a = self.block(st.assume(yes), depth - 1, in_loop)
            b = (
                self.block(st.assume(no), depth - 1, in_loop)
                if self.rng.random() < 0.6
                else []
            )
            return ["Cond", t, a, b, self.joined(st, a, b)]
        if r < 0.25 and depth:
            if self.rng.random() < 0.25:
                body = self.block(st, depth - 1, True)
                return ["Loop", [[x, x] for x in self.changed(st, body)], body]
            lo = ["Lit", 0] if self.rng.random() < 0.8 else self.int(st)
            hi, i = self.int(st), f"i{depth}"
            v, inside = st.fresh("0", "3")
            body = self.block(inside.set(i, ("int", v)), depth - 1, True)
            names = [x for x in self.changed(st, body) if x != i]
            return ["For", i, lo, hi, [[x, x] for x in names], body]
        if r < 0.29:
            return ["Assert", self.test(st)]
        if in_loop and r < 0.40:
            return [self.rng.choice(["Break", "Continue"]), []]
        made = self.call(st)
        if made is None:
            return None
        kind, t = made
        same = [x for x, (k, _) in st.env.items() if k == kind and x[0] != "i"]
        if same and self.rng.random() < 0.6:
            return ["Let", self.rng.choice(same), t]
        return ["Let", self.rng.choice("zw" if kind == "arr" else "jk"), t]

    def changed(self, st, stmts):
        """The locals of st that stmts set."""
        out = []

        def go(s):
            if s[0] == "Let" and s[1] in st.env and s[1] not in out:
                out.append(s[1])
            for part in s[1:]:
                if isinstance(part, list):
                    for t in part:
                        if isinstance(t, list) and t and isinstance(t[0], str):
                            go(t)

        for s in stmts:
            go(s)
        return sorted(out)

    def joined(self, st, a, b):
        """And those that both branches make."""
        sets = lambda stmts: {s[1] for s in stmts if s[0] == "Let"}
        return sorted({*self.changed(st, a + b)} | sets(a) & sets(b))

    def block(self, st, depth, in_loop=False):
        out = []
        for _ in range(self.rng.randint(1, 3 if in_loop else 4)):
            for _ in range(12):
                if not st.worlds or len(st.worlds) > MAX_WORLDS:
                    return out
                s = self.propose(st, depth, in_loop)
                if s is None:
                    continue
                if s[0] in ("Break", "Continue"):
                    return out + [s]
                try:
                    ends = c.Checker(self.sigs).run(st, [s])
                except c.Reject:
                    if self.rng.random() < 0.02:
                        return out + [s]
                    continue
                out.append(s)
                ends = [e for k, e in ends if k == "norm" and e.worlds]
                if not ends:
                    return out
                st = ends[0]
                break
        return out


def twist(rng, stmts, carried, counts):
    """Makes an iteration unlike the others: a first one that differs, or a way out
    in the middle."""
    stmts = list(stmts)
    way = [rng.choice(["Break", "Continue"]), []]
    first = ["Eq", ["Var", "i2"], ["Lit", 0]] if counts else ["Unknown", []]
    test = rng.choice([["Unknown", []], first])
    if rng.random() < 0.5:
        stmts.insert(rng.randint(0, len(stmts)), ["Cond", test, [way], [], []])
    else:
        x = rng.choice([x for x, _ in carried])
        t = ["Lit", rng.choice([0, 1, 2])]
        let = ["Let", x, ["Call", "zeros", [t]]]
        stmts.insert(0, ["Cond", first, [let], [], [x]])
        if rng.random() < 0.5:
            stmts.insert(1, ["Cond", test, [way], [], []])
    return stmts


def loops(rng):
    """A body about one array and one loop, where iterations differ. Unlike Gen's,
    it's not kept to what the rules accept."""
    x, n = ["Var", "x"], ["Var", "n"]

    def lit(*ks):
        return ["Lit", rng.choice(ks)]

    def change():
        t = rng.choice(
            [["Call", "grow", [x]]] * 4
            + [["Call", "zeros", [t]] for t in (lit(0, 1, 2, 3), lit(1, 2), n)]
            + [["Call", "cut", [x, lit(1, 2)]], ["Call", "cat", [x, x]]]
        )
        return ["Let", "x", t]

    def test():
        call = ["Call", rng.choice(["atleast2", "size"]), [x]]
        return rng.choice(
            [["Unknown", []]] * 3
            + [["Eq", ["Var", "i"], lit(0, 0, 1)]] * (3 if counts else 0)
            + [["Le", n, lit(0, 1)], ["Lt", ["Var", "i" if counts else "n"], n]]
            + [[rng.choice(["And", "Or"]), [["Unknown", []], ["Le", lit(0, 2), call]]]]
        )

    def stmts(k):
        out = []
        for _ in range(k):
            q = rng.random()
            if collects and rng.random() < 0.5:
                out.append(push)
            if q < 0.5:
                out.append(change())
                continue
            inner = [change()] if q < 0.75 else []
            if q > 0.65:
                inner.append([rng.choice(["Break", "Continue"]), []])
            if collects and rng.random() < 0.3:
                inner.insert(0, push)
            t = test()
            if q > 0.95:
                inner = [["Cond", ["Unknown", []], inner, [], names]]
            other = [change()] if rng.random() < 0.4 else []
            out.append(["Cond", t, inner, other, names])
        if rng.random() < 0.15:
            out.append([rng.choice(["Break", "Continue"]), []])
        return out

    counts = False
    before = [["Assert", ["Le", lit(0, 1), n]], ["Assert", ["Le", n, lit(1, 2)]]]
    before = [s for s in before if rng.random() < 0.4]
    collects = rng.random() < 0.25  # a list, which may start empty
    push = ["Let", "xs", ["Append", ["Var", "xs"], x]]
    stacked = ["Call", "stack", [["Stacked", ["Var", "xs"]]]]
    if rng.random() < 0.3:
        before.append(["Cond", test(), [], [], []])
    if rng.random() < 0.2:
        before.append(["Cond", test(), [change()], [change()], ["x"]])
    if rng.random() < 0.1:
        return [*before, ["Return", x]]
    names = ["x", "xs"] if collects else ["x"]
    if collects:
        before.append(["Let", "xs", ["List", []]])
        if rng.random() < 0.2:
            before.append(push)
    if rng.random() < 0.3:  # like a cache that the first iteration fills
        before.append(["Let", "x", ["Call", "zeros", [lit(0, 0, 1)]]])
    counts = rng.random() < 0.7
    body = stmts(rng.randint(1, 3))
    if counts:
        loop = ["For", "i", lit(0, 0, 0, 1), rng.choice([n, n, n, lit(1, 2)])]
    else:
        loop = ["Loop"]
    end = ["Return", stacked if collects and rng.random() < 0.7 else x]
    return [*before, [*loop, [[y, y] for y in names], body], end]


def names_joined(stmts, carried=()):
    """Break and Continue name the locals that the loop carries."""
    for s in stmts:
        if s[0] in ("Break", "Continue"):
            s[1:] = [list(carried)]
        elif s[0] == "Cond":
            names_joined(s[2] + s[3], carried)
        elif s[0] in ("For", "Loop"):
            names_joined(s[-1], [x for x, _ in s[-2]])


def declare(rng, st, v, params):
    """A return type and existentials that fit the type v, and often do."""
    scope = {x for x, t in params if t[0] == "Int"}
    for _, t in params:
        if t[0] == "Array":
            scope |= {e[1] for e in t[1] if e[0] != "Int"}
    exists = []

    def dim(e):
        if c.names(e) <= scope and len(e) < 200:
            out = c.to_entry(e)
        else:
            exists.append(f"e{len(exists)}")
            return ["Id", exists[-1]]
        if rng.random() < 0.08:  # a wrong one
            return ["Add", out, ["Int", 1]]
        if rng.random() < 0.05:
            return ["Max", out, ["Int", 1]]
        return out

    if v[0] == "int":
        return sig(params, ["IntExpr", dim(v[1])], exists=exists)
    if not {d[1] for d in v[1] if isinstance(d, tuple)} <= scope:
        raise c.Reject("a list variable out of scope")
    shape = [["Spread", d[1]] if isinstance(d, tuple) else dim(d) for d in v[1]]
    return sig(params, ["Array", shape], exists=exists)


def function(rng, name, sigs):
    if rng.random() < 0.4:
        params = [("x", A(rng.choice(["n", "a", "a"]))), ("n", INT)]
        body = loops(rng)
        names_joined(body)
        dims = ["e0", "e1"] if body[-1][1][0] == "Call" else ["e0"]
        s = sig(params, A(*dims), exists=dims)
        return {"name": name, "sig": s, "body": body}
    params = rng.choice(PARAMS)
    requires = []
    ints = [x for x, t in params if t[0] == "Int"]
    if ints and rng.random() < 0.6:
        requires.append(["Le", ["Int", rng.choice([0, 0, 1])], ["Id", ints[0]]])
    if ints and rng.random() < 0.15:
        requires.append(["Le", ["Id", ints[0]], ["Int", rng.choice([1, 2])]])
    st, _, _ = c.entry_state(sig(params, A(), requires))
    body = Gen(rng, sigs).block(st, 2)
    for s in body:
        if s[0] in ("For", "Loop") and rng.random() < 0.4:
            arrays = [c for c in s[-2] if c[0] in "xyz"]
            if arrays:
                s[-1] = twist(rng, s[-1], arrays, s[0] == "For")
    locals_ = [x for x, (k, _) in st.env.items() if k == "arr"] or ["n"]
    ran = c.Checker(sigs)
    try:
        ends = [e for k, e in ran.run(st, body) if k == "norm" and e.worlds]
    except c.Reject:
        ends = []
    end = ends[0] if ends else st
    out = rng.choice([x for x in end.env if x[0] in "xyzw"] or locals_)
    body.append(["Return", ["Var", out]])
    names_joined(body)
    s = declare(rng, end, end.env[out], params)
    s["requires"] = requires
    return {"name": name, "sig": s, "body": body}


def holds(f, w):
    try:
        return eval(f, c.GLOBALS, w)
    except ZeroDivisionError:  # a % b == 0 also requires b > 0
        return False


def has(fn, kinds):
    return any(f'"{k}"' in json.dumps(fn["body"]) for k in kinds)


def run_all(fns, main, rng, known, limit=60):
    """The first counterexample, the arguments tried, and those skipped. known
    are facts that callers must prove, as the checker prints them."""
    fn = fns[main]
    s = fn["sig"]
    st, _, _ = c.entry_state(s)
    worlds = st.worlds
    if len(worlds) > limit:
        worlds = rng.sample(worlds, limit)
    ran = skipped = 0
    for w in worlds:
        w = dict(zip(st.vars, w))
        if not all(holds(f, w) for f in known):
            continue
        vs = [w[x] if t[0] == "Int" else c.shape_at(t[1], w) for x, t in s["params"]]
        for _ in range(
            3 if has(fn, ["Unknown", "nonzero", "pick", "f0", "Loop", "mystery"]) else 1
        ):
            try:
                end = c.Machine(PRIMS, fns, rng).call(main, vs)
            except c.OutsideBox:
                end = None
            if end is None:
                skipped += 1
                continue
            ran += 1
            if end[0] == "err" or end[0] == "fin" and not c.meets(end[1], s, w):
                return (vs, end), ran, skipped
    return None, ran, skipped


def terms(sg):
    """Dims that a wrong rule might come up with, as source and as an entry."""
    dims, ints = [], []
    for x, t in sg["params"]:
        if t[0] == "Int":
            ints.append(x)
        else:
            dims += [e[1] for e in t[1] if e[0] == "Id" and e[1] not in dims]
    dims = [d for d in dims if d not in ints]
    out = [str(k) for k in range(5)] + dims + ints
    out += [f"({a}+{k})" for a in dims + ints for k in (1, 2)]
    out += [f"({a}+{b})" for a in dims for b in dims + ints]
    out += [f"({k}+max(0,{n}))" for n in ints for k in ["0", "1"] + dims]
    out += [f"({a}*{b})" for a in dims for b in dims + ints]
    return out + [f"{f}({a},{b})" for a in dims for b in ints for f in ("min", "max")]


def near_misses(fn, rng, most=4):
    """The function with return types that fit many of its runs, but not all. Each
    comes with a run that it doesn't fit, so whatever accepts it is unsound."""
    sg = fn["sig"]
    st, _, _ = c.entry_state(sg)
    runs = []
    for w in rng.sample(st.worlds, min(50, len(st.worlds))):
        w = dict(zip(st.vars, w))
        vs = [w[x] if t[0] == "Int" else c.shape_at(t[1], w) for x, t in sg["params"]]
        for _ in range(4 if has(fn, ["Unknown", "Loop", "mystery"]) else 1):
            end = c.Machine(PRIMS, {"f0": fn}, rng).call("f0", vs)
            if end and end[0] == "err":
                return []
            if end and end[0] == "fin":
                runs.append((w, vs, end[1]))
    if not runs or isinstance(runs[0][2], int):
        return []
    # where a list variable is in the result, if it is
    lists = [x for x, k in runs[0][0].items() if isinstance(k, tuple)]
    for spread in [None] + [(x, i) for x in lists for i in range(3)]:
        cut = []
        for w, _, v in runs:
            if spread:
                x, i = spread
                j = i + len(w[x])
                if v[i:j] != w[x]:
                    break
                v = v[:i] + v[j:]
            cut.append(v)
        if len(cut) == len(runs) and len({len(v) for v in cut}) == 1:
            break
    else:
        return []
    rel = {"Eq": "==", "Le": "<=", "Lt": "<"}
    fits = []  # for each dim, what's always equal to it, and what holds often
    options = terms(sg)
    for k in range(len(cut[0])):
        always, equal, bounds = [], [], []
        for e in options:
            vals = [(eval(e, c.GLOBALS, w), v[k]) for (w, _, _), v in zip(runs, cut)]
            if all(a == b for a, b in vals):
                always.append(e)
                continue
            for f, op in rel.items():
                for swap in (False, True) if f != "Eq" else (False,):
                    source = f"b{op}a" if swap else f"a{op}b"
                    hits = sum(eval(source, {"a": a, "b": b}) for a, b in vals)
                    if 0.25 * len(runs) <= hits < len(runs):
                        (equal if f == "Eq" else bounds).append((f, e, swap))
        fits.append((always, equal, bounds))
    out = []
    for k, (_, equal, bounds) in enumerate(fits):
        some = rng.sample(equal, min(most, len(equal)))
        for f, e, swap in some + rng.sample(bounds, min(most, len(bounds))):
            exists, ensures, shape = [], [], []
            for j, (always, _, _) in enumerate(fits):
                if j == k and f == "Eq":
                    shape.append(c.to_entry(e))
                elif j != k and always:
                    shape.append(c.to_entry(always[0]))
                else:
                    exists.append(f"e{j}")
                    shape.append(["Id", f"e{j}"])
                    if j == k:
                        pair = [c.to_entry(e), ["Id", f"e{j}"]]
                        ensures.append([f, *(pair[::-1] if swap else pair)])
            if spread:
                shape.insert(spread[1], ["Spread", spread[0]])
            new = {**sg, "ret": ["Array", shape], "exists": exists, "ensures": ensures}
            wrong = [(w, vs, v) for w, vs, v in runs if not c.meets(v, new, w)]
            if wrong:
                out.append(({**fn, "sig": new}, wrong))
    out = rng.sample(out, min(most, len(out)))
    # and facts about the parameters that some runs don't meet. nothing that's
    # returned shows these, so one that's accepted was assumed without reason
    pairs = [(a, b) for a in options for b in options if a != b]
    for a, b in rng.sample(pairs, min(40, len(pairs))):
        f = rng.choice(["Le", "Le", "Lt", "Eq"])
        hits = [eval(f"{a}{rel[f]}{b}", c.GLOBALS, w) for w, _, _ in runs]
        if 0.4 * len(runs) <= sum(hits) < len(runs):
            claim = [f, c.to_entry(a), c.to_entry(b)]
            new = {**sg, "ensures": [claim]}
            wrong = [r for r, hit in zip(runs, hits) if not hit]
            out.append(({**fn, "sig": new}, wrong))
            if len(out) >= most + 3:
                break
    return out


def confirmed(confirm, program, derivation):
    """What proofs/'s checker says of each function."""
    with tempfile.TemporaryDirectory() as tmp:
        paths = [os.path.join(tmp, f) for f in ("program.json", "derivation.json")]
        for path, text in zip(paths, (program, derivation)):
            pathlib.Path(path).write_text(text)
        p = subprocess.run(
            [str(confirm), *paths, "--json"],
            check=False,
            capture_output=True,
            text=True,
        )
    if p.returncode not in (0, 1):
        sys.exit(f"confirm failed: {p.stderr}")
    return {v["name"]: v for v in map(json.loads, p.stdout.splitlines())}


def real(checker, programs, confirm=None):
    """What the checker says of each function of each program."""
    env = [{"name": f, "overloads": [s]} for f, (_, s) in LIBRARY.items()]

    def rename(j, i):
        if isinstance(j, list):
            if j == ["Unknown", []]:
                return ["Truth", ["Scalar"]]
            if j and j[0] == "Call" and j[1] in ("f0", "f1"):
                return ["Call", f"{j[1]}_{i}", rename(j[2], i)]
            return [rename(x, i) for x in j]
        return j

    items = [
        {**fn, "name": f"{f}_{i}", "body": rename(fn["body"], i)}
        for i, fns in enumerate(programs)
        for f, fn in fns.items()
    ]
    program = json.dumps({"env": env, "functions": items})
    p = subprocess.run(
        [str(checker)] + ["--derivation"] * (confirm is not None),
        input=program,
        check=False,  # it exits with 1 if anything is rejected
        capture_output=True,
        text=True,
    )
    if not p.stdout:  # find which one it is
        if len(programs) == 1:
            print("CRASH", p.stderr.strip(), json.dumps(programs[0]), flush=True)
            CRASHED.append(programs[0])
            why = "crash: " + p.stderr.strip()
            failed = {"error": why, "inferred": [], "assumed": []}
            return [{f: failed for f in programs[0]}]
        return [a for fns in programs for a in real(checker, [fns], confirm)]
    out = {r["name"]: r for r in json.loads(p.stdout)["results"]}
    if confirm:
        for f, v in confirmed(confirm, program, p.stdout).items():
            out[f]["confirmed"] = v
    for r in out.values():
        if "the checker itself failed" in (r["error"] or ""):
            i = int(r["name"].split("_")[1])
            print("CRASH", r["error"], json.dumps(programs[i]), flush=True)
            CRASHED.append(programs[i])
    return [{f: out[f"{f}_{i}"] for f in fns} for i, fns in enumerate(programs)]


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--programs", type=int, default=1000)
    ap.add_argument("--seed", type=int, default=0)
    ap.add_argument("--checker", type=pathlib.Path, default=CHECKER)
    ap.add_argument("--confirm", type=pathlib.Path, help="proofs/'s checker")
    ap.add_argument("--batch", type=int, default=25)
    ap.add_argument("--show", type=int, default=0, help="disagreements to print")
    ap.add_argument("--stop", action="store_true", help="at the checker's first")
    o = ap.parse_args()
    use_checker = o.checker.exists()

    def verdict(ans, f):
        """What confirm says of f and those it may call."""
        vs = [ans[g]["confirmed"] for g in ans if g <= f]
        return next((v for v in vs if v["verdict"] != "yes"), vs[-1])

    n = collections.Counter()
    why = collections.Counter()
    bad = 0

    def broken(who, fns, f, cex, ans=None):
        nonlocal bad
        if who == "checker" and o.confirm:
            v = verdict(ans, f)
            n["wrongly accepted by the checker"] += 1
            if v["verdict"] != "yes":
                n[f"  of which confirm says: {v['verdict']}"] += 1
                return
            who = "confirm"
        bad += 1
        print(f"COUNTEREXAMPLE ({who}): {f}{tuple(cex[0])} gives {cex[1]}")
        print(json.dumps(fns), flush=True)
        if o.stop and who != "model":
            print(f"stopped after {o.programs - todo} programs")
            sys.exit(1)

    todo = o.programs
    seed = o.seed
    while todo > 0:
        programs = []
        while len(programs) < min(o.batch, todo):
            seed += 1
            rng = random.Random(seed)
            try:
                f0 = function(rng, "f0", SIGS)
                fns = {"f0": f0}
                if rng.random() < 0.5:
                    f1 = function(rng, "f1", {**SIGS, "f0": f0["sig"]})
                    fns["f1"] = f1
            except c.Reject:
                n["not made"] += 1
                continue
            programs.append(fns)
        todo -= len(programs)
        answers = (
            real(o.checker, programs, o.confirm)
            if use_checker
            else [None] * len(programs)
        )
        wrong = [
            (fn, runs)
            for fns in programs
            for fn, runs in near_misses(
                fns["f0"], random.Random(len(json.dumps(fns["f0"])))
            )
        ]
        n["near misses"] += len(wrong)
        said = []
        if use_checker:
            said = real(o.checker, [{"f0": fn} for fn, _ in wrong], o.confirm)
        for i, (fn, runs) in enumerate(wrong):
            try:
                c.check({**SIGS, "f0": fn["sig"]}, fn)
                broken("model", {"f0": fn}, "f0", (runs[0][1], runs[0][2]))
            except c.Reject:
                pass
            if not said or said[i]["f0"]["error"] is not None:
                continue
            if said[i]["f0"]["assumed"]:
                n["near misses accepted with an assumption"] += 1
                continue
            runs = [
                r
                for r in runs
                if all(holds(f, r[0]) for f in said[i]["f0"]["inferred"])
            ]
            if runs:
                broken("checker", {"f0": fn}, "f0", (runs[0][1], runs[0][2]), said[i])
            else:
                n["near misses accepted with a requires"] += 1
        for fns, ans in zip(programs, answers):
            rng = random.Random(len(json.dumps(fns)))
            sigs = {**SIGS, **{f: fn["sig"] for f, fn in fns.items()}}
            ok = {}
            for f, fn in fns.items():
                n["functions"] += 1
                for k, what in (("For", "for"), ("Loop", "loops of unknown length"), ("Cond", "ifs"), ("Break", "breaks"),
                                ("Continue", "continues"), ("f0", "calls to f0")):  # fmt: skip
                    n["with " + what] += has(fn, [k])
                try:
                    c.check(sigs, fn)
                    ok[f] = None
                except c.Reject as e:
                    ok[f] = str(e)
            for f, fn in fns.items():
                mine = all(ok[g] is None for g in fns if g <= f)
                theirs = ans and all(ans[g]["error"] is None for g in fns if g <= f)
                known = ans[f]["inferred"] if theirs else []
                assumed = theirs and any(ans[g]["assumed"] for g in fns)
                n["model accepts"] += mine
                if ans:
                    n["checker accepts"] += theirs
                    if theirs and o.confirm:
                        v = verdict(ans, f)
                        n[f"  confirm says: {v['verdict']}"] += 1
                        n["  obligations"] += ans[f]["confirmed"]["obligations"]
                        n["  of which for Z3"] += ans[f]["confirmed"]["z3"]
                        if v["verdict"] != "yes":
                            why[f"confirm: {v['verdict']}: {reason(v['why'])}"] += 1
                    n["both accept"] += bool(mine and theirs)
                    n["neither accepts"] += not mine and not theirs
                    n["only the model accepts"] += bool(mine and not theirs)
                    n["only the checker accepts"] += bool(theirs and not mine)
                    if theirs and not mine:
                        n["  of which with inferred requires"] += any(
                            ans[g]["inferred"] for g in fns
                        )
                        why["model: " + reason(next(filter(None, ok.values())))] += 1
                    if mine and not theirs:
                        m = next(ans[g]["error"] for g in fns if ans[g]["error"])
                        why["checker: " + reason(m)] += 1
                    if bool(mine) != bool(theirs) and o.show > 0:
                        o.show -= 1
                        print("DISAGREE", ok, {g: ans[g]["error"] for g in fns})
                        print(json.dumps(fns))
                if mine:
                    cex, ran, skipped = run_all(fns, f, rng, [])
                    n["runs of what the model accepts"] += ran
                    n["  skipped, outside the box"] += skipped
                    if cex:
                        broken("model", fns, f, cex)
                if assumed:
                    n["checker accepts with an assumption"] += 1
                elif theirs:
                    cex, ran, skipped = run_all(fns, f, rng, known)
                    n["runs of what the checker accepts"] += ran
                    n["  skipped, outside the box "] += skipped
                    if cex:
                        broken("checker", fns, f, cex, ans)
                if not mine and not theirs:
                    cex, _, _ = run_all(fns, f, rng, [])
                    n["rejected by both, and does go wrong"] += cex is not None
    for k, v in n.items():
        print(f"{v:8} {k}")
    for k, v in why.most_common(16):
        print(f"{v:8} {k}")
    print(f"{bad} counterexamples")
    print(f"{len(CRASHED)} programs that the checker crashed on")
    sys.exit(bad > 0 or bool(CRASHED))


def reason(m):
    """A message without the particular dims."""
    m = m.split("\n")[0]
    for word in ("can't prove", "returns", "may not broadcast"):
        if word in m:
            return word
    return c.re.sub(r"[\d_]+|\[.*?\]|'.*?'", "#", m)[:90]


if __name__ == "__main__":
    main()
