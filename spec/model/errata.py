"""The 2020 rules exactly as printed (writeup/thesis.tex, chapter 3), and the
errata of writeup/theory.tex checked against them.

    python3 spec/model/errata.py

Each judgement yields every conclusion that has a derivation, so a rule that's too
weak gives several, or a wrong one, and a missing rule gives none. Dims are ints:
the counterexamples don't need symbolic ones. Contexts are dicts, and types are
("Nd", dims), ("Int",) and ("Lit", i).
"""

import itertools


def app(G, S, P, fun, args):  # Figure "application checking"
    params, ret = fun
    if not params and not args:
        for t in returns(G, S, P, ret):
            yield G, S, P, t
    if params and args:  # CheckApp
        (p, h1), *t1 = params
        h2, *t2 = args
        for ctx in param(G, S, {**P, p: h2}, h1, h2):
            yield from app(*ctx, (t1, ret), t2)


def param(G, S, P, t, a):
    nd = ("Nd", [])
    if (t, a) in [(nd, nd), (nd, ("Int",)), (("Int",), nd)]:
        yield G, S, P
    if t == nd and a[0] == "Lit":
        yield G, S, P
    if t[0] == a[0] == "Lit" and t[1] == a[1]:
        yield G, S, P
    if t[0] == a[0] == "Nd" and t[1]:  # CheckParamArray
        h, *l1 = t[1]
        for G1, S1, P1, rem in dim(G, S, P, h, a[1]):
            yield from param(G1, S1, P1, ("Nd", l1), ("Nd", rem))


def dim(G, S, P, d, l):
    k = d[0]
    if k in ("Id", "Int", "Add", "Mul"):
        if not l:
            return
        h, *t = l
        if k == "Id":
            n = d[1]
            if n not in G:  # CheckDimIdNotFound
                yield {**G, n: h}, S, P, t
            if n in G and G[n] == h:
                yield G, S, P, t
            if n in P and P[n] == ("Lit", h):
                yield G, S, P, t
        elif k == "Int" and d[1] == h or k != "Int" and h in transform(G, P, d):
            yield G, S, P, t
        return
    n = d[1]
    for i in range(len(l) + 1):
        front, back = l[:i], l[i:]
        if k == "Spread":
            if n not in S:
                yield G, {**S, n: front}, P, back
            elif front == S[n]:
                yield G, S, P, back
        elif n in S and k in ("Drop", "Keep"):
            for js in indices(P, d[2]):
                if pick(k, S[n], js) == front:
                    yield G, S, P, back
        elif n in S and k == "Broadcast" and broadcasts(S[n], front):
            yield G, S, P, back


def returns(G, S, P, t):
    if t[0] != "Nd" or not t[1]:
        yield t
        return
    d, *rest = t[1]
    for _, t1 in returns(G, S, P, ("Nd", rest)):
        k = d[0]
        if k == "Id" and d[1] in G:
            yield "Nd", d  # RetNdarrayFullId: Ndarray (Id i)
        elif k == "Int":
            yield "Nd", [d[1], *t1]
        elif k in ("Add", "Mul"):
            for a in transform(G, P, d[1]):
                for b in transform(G, P, d[2]):
                    yield "Nd", [(k, a, b), *t1]
        elif k == "Spread" and d[1] in S:
            yield "list", S[d[1]] + t1  # not an Ndarray
        elif k in ("Drop", "Keep") and d[1] in S:
            for js in indices(P, d[2]):
                yield "list", pick(k, S[d[1]], js) + t1


def transform(G, P, d):
    out = []
    if d[0] == "Id" and d[1] in G:
        out.append(G[d[1]])
    if d[0] == "Id" and P.get(d[1], ("",))[0] == "Lit":
        out.append(P[d[1]][1])
    if d[0] in ("Add", "Mul"):
        for a in transform(G, P, d[1]):
            for b in transform(G, P, d[2]):
                out.append(a + b if d[0] == "Add" else a * b)
    return out


def indices(P, l):
    if not l:  # TransformListEmpty: any list. short ones will do
        for n in range(3):
            yield from map(list, itertools.product(range(3), repeat=n))
        return
    for rest in indices(P, l[1:]):
        if isinstance(l[0], int):
            yield [l[0], *rest]
        elif P.get(l[0], ("",))[0] == "Lit":
            yield [P[l[0]][1], *rest]


def pick(k, l, js):
    return [x for i, x in enumerate(l) if (i in js) == (k == "Keep")]


def broadcasts(a, b):
    if not a or not b:
        return True
    ok = a[-1] == b[-1] or 1 in (a[-1], b[-1])
    return ok and broadcasts(a[:-1], b[:-1])


def types(params, ret, *args):
    """Every type that a call has."""
    out = []
    for *_, t in app({}, {}, {}, (params, ret), list(args)):
        if t not in out:
            out.append(t)
    return out


def main():
    def nd(*ds):
        return "Nd", list(ds)

    A, B, C, n = (("Id", x) for x in "ABCn")
    sA, sB = ("Spread", "A"), ("Spread", "B")
    bA = ("Broadcast", "A")
    INT = ("Int",)

    def lit(i):
        return "Lit", i

    cases = [
        (
            "no rule gives an int parameter an int, or a literal: zeros(2)",
            types([("k", INT)], nd(("Id", "k")), lit(2)),
            [],
        ),
        (
            "nor an int, when the result doesn't use it",
            types([("k", INT)], INT, INT),
            [],
        ),
        (
            "a returned Id drops the dims after it, and isn't replaced: [A, C]",
            types([("x", nd(A, B)), ("y", nd(B, C))], nd(A, C), nd(2, 3), nd(3, 4)),
            [("Nd", A)],
        ),
        (
            "an int parameter in a returned shape has no rule: [k] of k: Literal[2]",
            types([("k", lit(2))], nd(("Id", "k")), lit(2)),
            [],
        ),
        (
            "a returned Add isn't added: [A + B]",
            types([("x", nd(A)), ("y", nd(B))], nd(("Add", A, B)), nd(1), nd(2)),
            [nd(("Add", 1, 2))],
        ),
        (
            "a returned Spread isn't an Ndarray",
            types([("x", nd(sA))], nd(sA), nd(2, 3)),
            [("list", [2, 3])],
        ),
        (
            "x: [n] binds n though n is an int parameter: f(2, [3])",
            types([("n", lit(2)), ("x", nd(n))], INT, lit(2), nd(3)),
            [INT],
        ),
        (
            "and one after it isn't compared: f([3], 2)",
            types([("x", nd(n)), ("n", lit(2))], INT, nd(3), lit(2)),
            [INT],
        ),
        (
            "an integer in arithmetic has no rule: [A, A + 1] and [2, 3]",
            types([("x", nd(A, ("Add", A, ("Int", 1))))], INT, nd(2, 3)),
            [],
        ),
        (
            "three arrays that broadcast with the first, but not together",
            types(
                [("x", nd(sA)), ("y", nd(bA)), ("z", nd(bA))], INT, nd(1), nd(2), nd(3)
            ),
            [INT],
        ),
        (
            "a split that the result shows isn't determined: [*A, *B] -> [*A]",
            types([("x", nd(sA, sB))], nd(sA), nd(2, 3)),
            [("list", []), ("list", [2]), ("list", [2, 3])],
        ),
        (
            "literals may be negative dims: [*A] to [-1, *A]",
            types([("x", nd(sA))], nd(("Int", -1), sA), nd()),
            [nd(-1)],
        ),
    ]
    bad = 0
    for what, got, want in cases:
        ok = got == want
        bad += not ok
        print("ok  " if ok else "FAIL", what, "" if ok else f"got {got}")
    # TransformListEmpty: Drop(A, [0]) may drop anything else too
    got = types([("x", nd(sA))], nd(("Drop", "A", [0])), nd(5, 6, 7))
    ok = ("list", [6, 7]) in got and ("list", []) in got
    bad += not ok
    print("ok  " if ok else "FAIL", "Drop(A, [0]) of [5, 6, 7] has the types", got)
    raise SystemExit(bad > 0)


if __name__ == "__main__":
    main()
