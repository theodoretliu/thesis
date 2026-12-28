"""Primitives: a signature in the checker's IR, and what each does to shapes. The
function raises ShapeError wherever the real one would."""

from calculus import EXISTS, INTS, Halt, ShapeError, prod

INT = ["Int"]


def Id(x):
    return ["Id", x]


def A(*es):
    return ["Array", [e if isinstance(e, list) else dim(e) for e in es]]


def dim(e):
    if isinstance(e, int):
        return ["Int", e]
    return ["Spread", e[1:]] if e[0] == "*" else ["Id", e]


def I(e):
    return ["IntExpr", e]


def sig(params, ret, requires=(), exists=(), ensures=()):
    return {
        "params": [list(p) for p in params],
        "ret": ret,
        "requires": list(requires),
        "exists": list(exists),
        "ensures": list(ensures),
    }


def need(ok, why):
    if not ok:
        raise ShapeError(why)


def zeros(_, n):
    need(isinstance(n, int) and n >= 0, f"zeros({n})")
    return (n,)


def cat(_, x, y):
    need(x and y and x[1:] == y[1:], f"cat {x} {y}")
    return (x[0] + y[0],) + x[1:]


def cat_last(_, x, y):
    need(x and y and x[:-1] == y[:-1], f"cat_last {x} {y}")
    return x[:-1] + (x[-1] + y[-1],)


def matmul(_, x, y):
    need(len(x) >= 2 and len(y) == 2 and x[-1] == y[0], f"{x} @ {y}")
    return x[:-1] + y[1:]


def add(_, x, y):
    out = []
    n = max(len(x), len(y))
    for a, b in zip((1,) * (n - len(x)) + x, (1,) * (n - len(y)) + y):
        need(a == b or 1 in (a, b), f"{x} + {y}")
        out.append(b if a == 1 else a)
    return tuple(out)


def same(_, x, y):
    need(x == y, f"same {x} {y}")
    return x


def sum0(_, x):
    need(x, "sum of a scalar")
    return x[1:]


def swap(_, x):
    need(len(x) >= 2, f"swap {x}")
    return x[:-2] + (x[-1], x[-2])


def merge(_, x):
    need(len(x) >= 2, f"merge {x}")
    return (x[0] * x[1],) + x[2:]


def fold(_, x, k):
    need(x and k >= 1 and x[0] % k == 0, f"fold {x} by {k}")
    return (k, x[0] // k) + x[1:]


def narrow(_, x, n):
    need(x and 0 <= n <= x[0], f"narrow {x} to {n}")
    return (n,) + x[1:]


def cut(_, x, n):
    need(x and n >= 0, f"cut {x} to {n}")
    return (min(n, x[0]),) + x[1:]


def size(_, x):
    need(x, "size of a scalar")
    return x[0]


def idiv(_, a, b):
    need(b != 0, "division by zero")
    return a // b


def nonzero(rng, x):
    return (rng.randint(0, min(EXISTS - 1, prod(x))), len(x))


def pick(rng, x):
    need(prod(x) > 0, "pick from nothing")
    return rng.randint(0, min(EXISTS, prod(x)) - 1)


def atleast2(_, x):
    need(x, "atleast2 of a scalar")
    if x[0] < 2:
        raise Halt
    return x[0]


def le(a, b):
    return ["Le", a, b]


zero, one = ["Int", 0], ["Int", 1]
a, b, k, n = map(Id, "abkn")
ab = [("a", INT), ("b", INT)]
xB = ("x", A("a", "*B"))

LIBRARY = {
    "zeros": (zeros, sig([("n", INT)], A("n"), [le(zero, n)])),
    "cat": (cat, sig([xB, ("y", A("b", "*B"))], A(["Add", a, b], "*B"))),
    "cat_last": (
        cat_last,
        sig([("x", A("*B", "a")), ("y", A("*B", "b"))], A("*B", ["Add", a, b])),
    ),
    "matmul": (
        matmul,
        sig([("x", A("*B", "m", "k")), ("y", A("k", "p"))], A("*B", "m", "p")),
    ),
    "add": (
        add,
        sig([("x", A("*A")), ("y", A("*B"))], A(["Broadcasted", ["A", "B"]])),
    ),
    "same": (same, sig([("x", A("*A")), ("y", A("*A"))], A("*A"))),
    "sum0": (sum0, sig([xB], A("*B"))),
    "unsqueeze": (lambda _, x: (1,) + x, sig([("x", A("*A"))], A(1, "*A"))),
    "swap": (swap, sig([("x", A("*A", "a", "b"))], A("*A", "b", "a"))),
    "flatten": (lambda _, x: (prod(x),), sig([("x", A("*A"))], A(["Prod", "A"]))),
    "merge": (merge, sig([("x", A("a", "b", "*C"))], A(["Mul", a, b], "*C"))),
    "fold": (
        fold,
        sig(
            [xB, ("k", INT)],
            A("k", ["Div", a, k], "*B"),
            [le(one, k), ["Eq", ["Mul", k, ["Div", a, k]], a]],
        ),
    ),
    "narrow": (
        narrow,
        sig([xB, ("n", INT)], A("n", "*B"), [le(zero, n), le(n, a)]),
    ),
    "cut": (cut, sig([xB, ("n", INT)], A(["Min", n, a], "*B"), [le(zero, n)])),
    "size": (size, sig([xB], I(a))),
    "iadd": (lambda _, a, b: a + b, sig(ab, I(["Add", a, b]))),
    "isub": (lambda _, a, b: a - b, sig(ab, I(["Sub", a, b]))),
    "imul": (lambda _, a, b: a * b, sig(ab, I(["Mul", a, b]))),
    "idiv": (idiv, sig(ab, I(["Div", a, b]), [le(one, b)])),
    "imin": (lambda _, a, b: min(a, b), sig(ab, I(["Min", a, b]))),
    # an int whose value the signature says nothing about
    "mystery": (lambda rng: rng.choice(INTS), sig([], INT)),
    "grow": (
        lambda _, x: (need(x, "grow a scalar"), (x[0] + 1,) + x[1:])[1],
        sig([xB], A(["Add", a, one], "*B")),
    ),
    "stack": (
        lambda _, x: (need(x and x[0] >= 1, "stack of nothing"), x)[1],
        sig([xB], A("a", "*B"), [le(one, a)]),
    ),
    # it asserts something of its argument
    "atleast2": (
        atleast2,
        sig([xB], ["IntExpr", a], ensures=[le(["Int", 2], a)]),
    ),
    "nonzero": (
        nonzero,
        sig(
            [("x", A("*A"))],
            A("k", ["Rank", "A"]),
            exists=["k"],
            ensures=[le(zero, k), le(k, ["Prod", "A"])],
        ),
    ),
    "pick": (
        pick,
        sig(
            [("x", A("*A"))],
            I(k),
            [le(one, ["Prod", "A"])],
            ["k"],
            [le(zero, k), ["Lt", k, ["Prod", "A"]]],
        ),
    ),
}

PRIMS = {f: p for f, (p, _) in LIBRARY.items()}
SIGS = {f: s for f, (_, s) in LIBRARY.items()}
