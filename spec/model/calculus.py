"""The shape calculus as a program: a small-step machine and the static rules.

Both work on a fragment of the checker's own IR (frontend/README.md), so that a
program can be given to this and to the checker unchanged. The rules are those of
proofs/ShapeCalculus/Typing.lean, applied by an algorithm.

The solver is replaced by enumeration. A symbolic state holds its worlds: every
valuation in a finite box that meets the facts. A fact is proved if it's true in
all of them. So there's no question of what the solver knows, but what's proved
is only proved for sizes in the box, and that's where programs are run.

A dim is the source of a Python expression over the state's variables. A shape is
a list of dims and ("*", A), a list variable.
"""

import ast
import itertools
import re

DIMS = range(4)  # what a signature's dims range over
INTS = range(-1, 4)  # and its int parameters
LISTS = [l for n in range(3) for l in itertools.product((0, 1, 2), repeat=n)]


class Reject(Exception):
    """The program isn't well-typed, or the algorithm can't tell."""


class ShapeError(Exception):
    """A primitive was applied outside its domain."""


class Halt(Exception):
    """A primitive raised an exception that isn't a shape error."""


class OutsideBox(Exception):
    """A function was called with sizes that its body wasn't checked for."""


# ---------------------------------------------------------------- expressions


def prod(l):
    out = 1
    for x in l:
        out *= x
    return out


def fdiv(a, b):
    return a // b if b else 0


GLOBALS = {"prod": prod, "fdiv": fdiv}
NAME = re.compile(r"[A-Za-z_]\w*")
FUNS = {"prod", "len", "fdiv", "min", "max", "and", "or", "not", "True", "False"}


def names(e):
    return set(NAME.findall(e)) - FUNS


def simple(e):
    return str(int(eval(e, GLOBALS))) if not names(e) else e


def op(f, a, b):
    if f in ("fdiv", "min", "max"):
        return simple(f"{f}({a},{b})")
    if (f, b) in (("+", "0"), ("-", "0"), ("*", "1")):
        return a
    if (f, a) in (("+", "0"), ("*", "1")):
        return b
    return simple(f"({a}{f}{b})")


def subst(e, x, by):
    return NAME.sub(lambda m: by if m[0] == x else m[0], e)


OPS = {"Add": "+", "Sub": "-", "Mul": "*", "Div": "fdiv", "Min": "min", "Max": "max"}


# --------------------------------------------------------------------- states


class State:
    """Variables, the worlds where the facts hold, and the locals' types, which
    are ("arr", shape) and ("int", dim)."""

    count = itertools.count()

    def __init__(self, vars, worlds, env):
        self.vars, self.worlds, self.env = vars, worlds, env

    def _over(self, body):
        head = "lambda W: "
        pat = "(" + "".join(v + "," for v in self.vars) + ")"
        return eval(head + body.replace("@", f"{pat} in W"), GLOBALS)(self.worlds)

    def proves(self, fact):
        return self._over(f"all({fact} for @)")

    def values(self, e):
        return self._over(f"[{e} for @]")

    def assume(self, fact):
        keep = self.values(f"bool({fact})")
        worlds = [w for w, k in zip(self.worlds, keep) if k]
        return State(self.vars, worlds, self.env)

    def set(self, x, t):
        return State(self.vars, self.worlds, {**self.env, x: t})

    def fresh(self, lo, hi):
        """A new variable, with every value from lo to hi - 1 (expressions)."""
        x = f"v{next(self.count)}"
        lo, hi = self.values(lo), self.values(hi)
        worlds = [w + (k,) for w, a, b in zip(self.worlds, lo, hi) for k in range(a, b)]
        return x, State(self.vars + [x], worlds, self.env)

    def normal(self, shape):
        """The shape without list variables that are provably empty."""
        return [
            i for i in shape if isinstance(i, str) or not self.proves(f"len({i[1]})==0")
        ]


def same_dims(st, s, t):
    """s and t are provably one shape. A list variable only equals itself."""
    s, t = st.normal(s), st.normal(t)
    return len(s) == len(t) and all(
        a == b
        if isinstance(a, tuple) or isinstance(b, tuple)
        else a == b or st.proves(f"{a}=={b}")
        for a, b in zip(s, t)
    )


def same(st, a, b):
    if a[0] != b[0]:
        return False
    if a[0] == "int":
        return a[1] == b[1] or st.proves(f"{a[1]}=={b[1]}")
    return same_dims(st, a[1], b[1])


# ------------------------------------------------------------------- matching


def entry(e, d, l):
    """A signature's dim, with its variables' bindings."""
    k = e[0]
    if k == "Id":
        if e[1] not in d:
            raise Reject(f"unbound {e[1]}")
        return d[e[1]]
    if k == "Int":
        return str(e[1])
    if k in OPS:
        return op(OPS[k], entry(e[1], d, l), entry(e[2], d, l))
    if k in ("Prod", "Rank"):
        out = "1" if k == "Prod" else "0"
        for i in l[e[1]]:
            if k == "Prod":
                out = op("*", out, i if isinstance(i, str) else f"prod({i[1]})")
            else:
                out = op("+", out, "1" if isinstance(i, str) else f"len({i[1]})")
        return out
    raise Reject(f"unsupported entry {k}")


def bound(e, d, l):
    k = e[0]
    if k == "Id":
        return e[1] in d
    if k in ("Prod", "Rank"):
        return e[1] in l
    return k == "Int" or (bound(e[1], d, l) and bound(e[2], d, l))


def match(st, pat, shape, d, l):
    """Every way to extend the bindings so that the pattern is the shape."""
    if not pat:
        if not shape:
            yield d, l
        return
    p, pat = pat[0], pat[1:]
    if p[0] == "Spread":
        if p[1] in l:
            n = len(l[p[1]])
            if same_dims(st, l[p[1]], shape[:n]):
                yield from match(st, pat, shape[n:], d, l)
            return
        for n in range(len(shape) + 1):
            yield from match(st, pat, shape[n:], d, {**l, p[1]: shape[:n]})
        return
    if not shape or isinstance(shape[0], tuple):
        return
    if bound(p, d, l):
        if st.proves(f"{entry(p, d, l)}=={shape[0]}"):
            yield from match(st, pat, shape[1:], d, l)
    elif p[0] == "Id":
        yield from match(st, pat, shape[1:], {**d, p[1]: shape[0]}, l)


def match_args(st, params, args, d, l):
    if not params:
        yield d, l
        return
    (x, t), (kind, v) = params[0], args[0]
    if t[0] == "Array" and kind == "arr":
        ways = match(st, t[1], v, d, l)
    elif t[0] == "Int" and kind == "int":
        # an earlier array may have bound x already: x: [n], n: int
        ways = match(st, [["Id", x]], [v], d, l)
    else:
        return
    for way in ways:
        yield from match_args(st, params[1:], args[1:], *way)


def fact(c, d, l):
    f = {"Le": "<=", "Lt": "<", "Eq": "=="}[c[0]]
    return f"({entry(c[1], d, l)}{f}{entry(c[2], d, l)})"


def broadcast(st, a, b):
    """Aligned from the right. The rule is Bcast in proofs/ShapeCalculus/ListFns."""
    a, b = st.normal(a), st.normal(b)
    if not a or not b:
        return a or b
    ones = lambda s, t: (
        all(isinstance(i, str) and st.proves(f"{i}==1") for i in s)
        and st.proves(f"{len(s)}<={entry(['Rank', 'S'], {}, {'S': t})}")
    )
    if ones(b, a):
        return a
    if ones(a, b):
        return b
    x, y = a[-1], b[-1]
    if isinstance(x, tuple) or isinstance(y, tuple):
        if x != y:
            raise Reject("broadcast with a list variable")
        return broadcast(st, a[:-1], b[:-1]) + [x]
    if x == y or st.proves(f"{y}==1 or {x}=={y}"):
        z = x
    elif st.proves(f"{x}==1"):
        z = y
    else:
        raise Reject(f"{x} and {y} may not broadcast")
    return broadcast(st, a[:-1], b[:-1]) + [z]


def result(st, t, d, l):
    if t[0] == "Int":
        raise AssertionError("call gives it a name")
    if t[0] == "IntExpr":
        return "int", entry(t[1], d, l)
    out = []
    for e in t[1]:
        if e[0] == "Spread":
            out += l[e[1]]
        elif e[0] == "Broadcasted":
            out += broadcast(st, *(l[a] for a in e[1]))
        else:
            out.append(entry(e, d, l))
    return "arr", out


EXISTS = 5  # an existential's values are below this, when it's run too


def call(st, sig, args):
    """The type of a call, and the state after it."""
    if len(args) != len(sig["params"]):
        raise Reject("wrong number of arguments")
    way = next(match_args(st, sig["params"], args, {}, {}), None)
    if way is None:
        raise Reject("the arguments don't match")
    d, l = way
    for c in sig["requires"]:
        if not st.proves(fact(c, d, l)):
            raise Reject(f"can't prove {fact(c, d, l)}")
    for x in sig["exists"]:
        v, st = st.fresh(str(INTS.start), str(EXISTS))
        d = {**d, x: v}
    for c in sig["ensures"]:
        st = st.assume(fact(c, d, l))
    if sig["ret"][0] == "Int":  # an int that nothing is known about
        v, st = st.fresh(str(INTS.start), str(INTS.stop))
        return ("int", v), st
    kind, v = result(st, sig["ret"], d, l)
    if kind == "arr" and sig["exists"]:
        for e in v:
            st = st if isinstance(e, tuple) else st.assume(f"0<={e}")
    return (kind, v), st


# --------------------------------------------------------------- static rules

LIMIT = 4  # how many states a statement may end in, if they can't be joined


class Checker:
    def __init__(self, sigs, ret=None):
        self.sigs = sigs
        self.ret = ret  # called with the state and type of each return
        self.returns = []

    def term(self, st, t):
        if t[0] == "Var":
            if t[1] not in st.env:
                raise Reject(f"unbound local {t[1]}")
            return st.env[t[1]], st
        if t[0] == "Lit":
            return ("int", str(t[1])), st
        if t[0] == "Call":
            args = []
            for a in t[2]:
                v, st = self.term(st, a)
                args.append(v)
            return call(st, self.sigs[t[1]], args)
        raise Reject(f"unsupported term {t[0]}")

    def test(self, st, c):
        """What a test says when it's true, and when it's false."""
        if c[0] == "Unknown":
            return "True", "True"
        if c[0] == "Not":
            a, b = self.test(st, c[1])
            return b, a
        if c[0] in ("And", "Or"):
            yes, no = zip(*(self.test(st, t) for t in c[1]))
            f, g = ("and", "or") if c[0] == "And" else ("or", "and")
            return f"({f' {f} '.join(yes)})", f"({f' {g} '.join(no)})"
        vals = [self.term(st, t)[0] for t in c[1:]]
        if any(k != "int" for k, _ in vals):
            raise Reject("a test of something that isn't an int")
        f = {"Le": "<=", "Lt": "<", "Eq": "=="}[c[0]]
        e = f"({vals[0][1]}{f}{vals[1][1]})"
        return e, f"(not {e})"

    def run(self, st, stmts):
        """The ways out of the statements: ("norm"|"brk"|"cont", state). Returns
        are checked where they are."""
        states, out = [st], []
        for s in stmts:
            ends = [w for st in states if st.worlds for w in self.stmt(st, s)]
            out += [w for w in ends if w[0] != "norm"]
            states = [st for k, st in ends if k == "norm"]
            if len(states) > LIMIT:
                raise Reject("too many cases")
        return [("norm", st) for st in states] + out

    def stmt(self, st, s):
        k = s[0]
        if k == "Let":
            v, st = self.term(st, s[2])
            return [("norm", st.set(s[1], v))]
        if k == "Return":
            v, st = self.term(st, s[1])
            self.returns.append((st, v))
            if self.ret:
                self.ret(st, v)
            return []
        if k == "Assert":
            return [("norm", st.assume(self.test(st, s[1])[0]))]
        if k == "Raise":
            return []
        if k in ("Break", "Continue"):
            return [("brk" if k == "Break" else "cont", st)]
        if k == "Cond" and calls(s[1]):
            return self.stmt(st, nested(*s[1:]))
        if k == "Let" and s[2][0] in ("List", "Append"):
            raise Reject("a list")
        if k == "Let2":  # a Let, and then the statement that uses it
            v, st = self.term(st, s[2])
            return self.stmt(st.set(s[1], v), s[3])
        if k == "Cond":
            yes, no = self.test(st, s[1])
            ways = self.run(st.assume(yes), s[2]) + self.run(st.assume(no), s[3])
            ends = [e for w, e in ways if w == "norm" and e.worlds]
            out = [w for w in ways if w[0] != "norm"]
            for e in ends:  # what only a branch sets isn't seen after it
                e.env = {x: v for x, v in e.env.items() if x in st.env or x in s[4]}
            return [("norm", e) for e in join(st, ends)] + out
        if k == "For":
            return self.loop(st, s)
        if k == "Loop":  # any number of iterations: a for over an unknown int
            n, st = st.fresh("0", "4")
            return self.loop(st.set("_n", ("int", n)), counted(s))
        raise Reject(f"unsupported statement {k}")

    def loop(self, st, s):
        _, x, lo, hi, carried, body = s
        (a, lo), st = self.term(st, lo)
        (b, hi), st = self.term(st, hi)
        if (a, b) != ("int", "int"):
            raise Reject("a range of something that isn't an int")
        carried = [c for c, _ in carried]
        count = op("max", "0", op("-", hi, lo))
        i, inside = st.fresh("0", count)
        if not inside.worlds:
            return [("norm", st)]  # it never runs
        inside = inside.set(x, ("int", op("+", lo, i)))

        def ends(invariant):
            at = inside
            for c in carried:
                at = at.set(c, invariant[c])
            return self.run(at, body)

        # guess the invariant from an iteration that starts as the loop does
        before = {c: st.env[c] for c in carried}
        returned, self.ret, kept = self.ret, None, len(self.returns)
        invariant = dict(before)
        for w, e in ends(before):
            if w != "brk" and e.worlds:
                for c in carried:
                    invariant[c] = growth(e, before[c], e.env[c], i, st.vars)
                break
        self.ret, self.returns = returned, self.returns[:kept]
        # at iteration 0 it's the value before the loop by construction:
        # e + 0 * g. each iteration must take it from i to i + 1
        broken = []
        for w, e in ends(invariant):
            if w == "brk":
                broken.append(e)
                continue
            for c in carried:
                if not same(e, e.env[c], at(invariant[c], i, f"({i}+1)")):
                    raise Reject(f"{c} isn't what the invariant says")
        after = st
        for c in carried:
            after = after.set(c, at(invariant[c], i, count))
        return [("norm", e) for e in join(st, [after] + broken)]


def calls(c):
    if c[0] in ("And", "Or"):
        return any(map(calls, c[1]))
    if c[0] == "Not":
        return calls(c[1])
    return c[0] != "Unknown" and any(t[0] == "Call" for t in c[1:])


def nested(c, a, b, names):
    """A test that calls something, as ifs: an operand runs only if those before it
    don't decide the value."""
    if c[0] == "Not":
        return nested(c[1], b, a, names)
    if c[0] in ("And", "Or") and len(c[1]) > 1:
        first, rest = c[1][0], [c[0], c[1][1:]]
        inner = [nested(rest, a, b, names)]
        if c[0] == "And":
            return nested(first, inner, b, names)
        return nested(first, a, inner, names)
    if c[0] in ("And", "Or"):
        return nested(c[1][0], a, b, names)
    if c[0] != "Unknown":
        for i, t in enumerate(c[1:], 1):
            if t[0] == "Call":
                x = f"_t{i}"
                used = [*c[:i], ["Var", x], *c[i + 1 :]]
                return ["Let2", x, t, nested(used, a, b, names)]
    return ["Cond", c, a, b, names]


def counted(s):
    return ["For", "_i", ["Lit", 0], ["Var", "_n"], s[1], s[2]]


def at(t, i, by):
    if t[0] == "int":
        return "int", simple(subst(t[1], i, by))
    return "arr", [d if isinstance(d, tuple) else simple(subst(d, i, by)) for d in t[1]]


def growth(st, a, b, i, scope):
    """a, plus what an iteration that started with a added to it, i times."""

    def dim(x, y):
        if x == y or st.proves(f"{x}=={y}"):
            return x
        g = {b - a for a, b in zip(st.values(x), st.values(y))}
        by = str(g.pop()) if len(g) == 1 else op("-", y, x)
        if not names(by) <= set(scope):
            raise Reject("it grows by something the loop makes")
        return op("+", x, op("*", i, by))

    if a[0] != b[0]:
        raise Reject("a local changes its kind")
    if a[0] == "int":
        return "int", dim(a[1], b[1])
    if [isinstance(x, tuple) and x for x in a[1]] != [
        isinstance(x, tuple) and x for x in b[1]
    ]:
        raise Reject("a local changes its rank")
    return "arr", [x if isinstance(x, tuple) else dim(x, y) for x, y in zip(a[1], b[1])]


def join(base, states):
    """One state that describes them all, where a dim in which they differ is a new
    variable; or all of them if there's none. Variables that aren't base's go."""
    if len(states) < 2:
        return states
    env, cols = {}, []

    def dim(ds):
        if len(set(ds)) == 1 and names(ds[0]) <= set(base.vars):
            return ds[0]
        if ds not in cols:
            cols.append(ds)
        return f"@{cols.index(ds)}"

    for x in states[0].env:
        ts = [st.env.get(x) for st in states]
        if None in ts:
            continue
        if len({t[0] for t in ts}) > 1:
            return states
        if ts[0][0] == "int":
            env[x] = "int", dim(tuple(t[1] for t in ts))
            continue
        if len({len(t[1]) for t in ts}) > 1:
            return states
        shape = []
        for ds in zip(*(t[1] for t in ts)):
            if any(isinstance(d, tuple) for d in ds):
                if len(set(ds)) > 1:
                    return states
                shape.append(ds[0])
            else:
                shape.append(dim(ds))
        env[x] = "arr", shape
    new = [f"v{next(State.count)}" for _ in cols]
    fill = lambda d: new[int(d[1:])] if d[0] == "@" else d
    for x, (k, v) in env.items():
        env[x] = (
            k,
            (
                fill(v)
                if k == "int"
                else [d if isinstance(d, tuple) else fill(d) for d in v]
            ),
        )
    n, worlds = len(base.vars), {}
    for j, st in enumerate(states):
        assert st.vars[:n] == base.vars
        vals = [st.values(ds[j]) for ds in cols]
        for w, *vs in zip(st.worlds, *vals):
            worlds[w[:n] + tuple(vs)] = None
    return [State(base.vars + new, list(worlds), env)]


def entry_state(sig):
    """Where a body starts: its variables may have any value in the box."""
    dims, lists, ints, env = [], [], [], {}
    for x, t in sig["params"]:
        if t[0] == "Int":
            ints.append(x)
            env[x] = "int", x
            continue
        shape = []
        for e in t[1]:
            if e[0] == "Spread":
                shape.append(("*", e[1]))
                if e[1] not in lists:
                    lists.append(e[1])
            else:
                shape.append(entry(e, Self(), {}))
                if e[0] == "Id" and e[1] not in dims + ints:
                    dims.append(e[1])
        env[x] = "arr", shape
    dims = [d for d in dims if d not in ints]
    worlds = itertools.product(
        *([DIMS] * len(dims) + [INTS] * len(ints) + [LISTS] * len(lists))
    )
    st = State(dims + ints + lists, list(worlds), env)
    d, l = itself(st, lists)
    for x, t in sig["params"]:  # sizes are natural numbers
        if t[0] == "Array":
            for e in t[1]:
                if e[0] != "Spread":
                    st = st.assume(f"0<={entry(e, d, l)}")
    for c in sig["requires"]:
        st = st.assume(fact(c, d, l))
    return st, d, l


class Self(dict):
    def __contains__(self, x):
        return True

    def __missing__(self, x):
        return x


def itself(st, lists):
    return {x: x for x in st.vars if x not in lists}, {x: [("*", x)] for x in lists}


def returned(st, v, sig, d, l):
    """v is what the signature says is returned, for some existentials."""
    t = sig["ret"]
    if t[0] == "Int":
        return v[0] == "int"
    if t[0] == "IntExpr":
        ways = match(st, [t[1]], [v[1]], d, l) if v[0] == "int" else []
    elif any(e[0] == "Broadcasted" for e in t[1]):
        raise Reject("a declared broadcast")
    else:
        ways = match(st, t[1], v[1], d, l) if v[0] == "arr" else []
    way = next(iter(ways), None)
    return way is not None and all(st.proves(fact(c, *way)) for c in sig["ensures"])


def check(sigs, fn):
    """Check a function's body against its signature, given all signatures."""
    sig = fn["sig"]
    st, d, l = entry_state(sig)

    def ret(st, v):
        if not returned(st, v, sig, d, l):
            raise Reject(f"returns {v}")

    ways = Checker(sigs, ret).run(st, fn["body"])
    if any(st.worlds for _, st in ways):
        raise Reject("it may end without returning")


# ------------------------------------------------------------------- machine
#
# A configuration is one of
#   ("run", statements, locals, stack), ("iter", For, i, stop, locals, stack),
#   ("ret", value, stack), ("fin", value), ("halt",), ("err", message)
# where a value is an int or a tuple of ints, an array's shape. A stack is None or
#   ("seq", statements, stack), ("loop", For, next i, stop, stack),
#   ("call", local, caller's locals, stack).


def numbers(v):
    return [v] if isinstance(v, int) else v


class Machine:
    def __init__(self, prims, fns, rng):
        self.prims, self.fns, self.rng = prims, fns, rng

    def value(self, t, env):
        if t[0] == "Call":  # of a primitive, in a test
            return self.prims[t[1]](self.rng, *(self.value(a, env) for a in t[2]))
        # lists of arrays, which only the machine has. a value is ("list", shapes)
        if t[0] == "List":
            return ("list", tuple(self.value(a, env) for a in t[1]))
        if t[0] == "Append":
            (_, xs), x = self.value(t[1], env), self.value(t[2], env)
            if any(x != y for y in xs):
                raise ShapeError(f"a list of {xs} and {x}")
            return ("list", (*xs, x))
        if t[0] == "Stacked":
            _, xs = self.value(t[1], env)
            return (len(xs), *xs[0]) if xs else (0,)
        if t[0] == "Lit":
            return t[1]
        if t[1] not in env:
            raise ShapeError(f"unbound local {t[1]}")
        return env[t[1]]

    def test(self, c, env):
        if c[0] == "Unknown":
            return self.rng.random() < 0.5
        if c[0] == "Not":
            return not self.test(c[1], env)
        if c[0] in ("And", "Or"):
            return (all if c[0] == "And" else any)(self.test(t, env) for t in c[1])
        a, b = (self.value(t, env) for t in c[1:])
        if not isinstance(a, int) or not isinstance(b, int):
            raise ShapeError("a test of something that isn't an int")
        return a <= b if c[0] == "Le" else a < b if c[0] == "Lt" else a == b

    def step(self, cfg):
        try:
            return self._step(cfg)
        except ShapeError as e:
            return ("err", str(e))
        except Halt:
            return ("halt",)

    def _step(self, cfg):
        kind = cfg[0]
        if kind == "ret":
            _, v, k = cfg
            if k is None:
                return ("fin", v)
            if k[0] == "call":
                _, x, env, rest = k
                if any(not INTS.start <= n < EXISTS for n in numbers(v)):
                    raise OutsideBox  # the caller didn't consider it
                return ("run", [], {**env, x: v}, rest)
            return ("ret", v, k[-1])
        if kind == "iter":
            _, s, i, hi, env, k = cfg
            if i < hi:
                return ("run", s[5], {**env, s[1]: i}, ("loop", s, i + 1, hi, k))
            return ("run", [], env, k)
        _, stmts, env, k = cfg
        if not stmts:
            if k is None or k[0] == "call":
                raise ShapeError("it ends without returning")
            if k[0] == "loop":
                return ("iter", k[1], k[2], k[3], env, k[4])
            return ("run", k[1], env, k[2])
        s, rest = stmts[0], stmts[1:]
        op = s[0]
        if op in ("Break", "Continue"):
            while k and k[0] == "seq":
                k = k[-1]
            if not k or k[0] != "loop":
                raise ShapeError("not in a loop")
            if op == "Break":
                return ("run", [], env, k[4])
            return ("iter", k[1], k[2], k[3], env, k[4])
        if op == "Raise":
            return ("halt",)
        if op == "Assert":
            return ("run", rest, env, k) if self.test(s[1], env) else ("halt",)
        if op == "Return":
            if s[1][0] == "Call":
                tmp = [["Let", "_ret", s[1]], ["Return", ["Var", "_ret"]]]
                return ("run", tmp, env, k)
            return ("ret", self.value(s[1], env), k)
        if op == "Let":
            _, x, t = s
            if t[0] != "Call":
                return ("run", rest, {**env, x: self.value(t, env)}, k)
            vs = [self.value(a, env) for a in t[2]]
            if t[1] in self.fns:
                fn = self.fns[t[1]]
                self.in_box(vs, fn["sig"])
                params = [p for p, _ in fn["sig"]["params"]]
                if len(params) != len(vs):
                    raise ShapeError("wrong number of arguments")
                return (
                    "run",
                    fn["body"],
                    dict(zip(params, vs)),
                    ("call", x, env, ("seq", rest, k)),
                )
            return ("run", rest, {**env, x: self.prims[t[1]](self.rng, *vs)}, k)
        if op == "Cond":
            branch = s[2] if self.test(s[1], env) else s[3]
            return ("run", branch, env, ("seq", rest, k))
        if op == "Loop":
            env = {**env, "_n": self.rng.randint(0, 3)}
            return ("run", [counted(s)] + rest, env, k)
        if op == "For":
            lo, hi = self.value(s[2], env), self.value(s[3], env)
            if not isinstance(lo, int) or not isinstance(hi, int):
                raise ShapeError("a range of something that isn't an int")
            return ("iter", s, lo, hi, env, ("seq", rest, k))
        raise AssertionError(op)

    def in_box(self, vs, sig):
        """Matching may split an argument among a list variable and dims, so all
        dims must be in both ranges, and few enough."""
        for v in vs:
            if isinstance(v, int):
                if v not in INTS:
                    raise OutsideBox
            elif len(v) > 2 or any(x > max(map(max, filter(None, LISTS))) for x in v):
                raise OutsideBox

    def call(self, f, vs, fuel=20000):
        """The final configuration, or None if fuel runs out."""
        params = [p for p, _ in self.fns[f]["sig"]["params"]]
        cfg = ("run", self.fns[f]["body"], dict(zip(params, vs)), None)
        for _ in range(fuel):
            if cfg[0] in ("fin", "halt", "err"):
                return cfg
            cfg = self.step(cfg)
        return None


def shape_at(entries, w):
    """The shape that a parameter's type is, for the signature's valuation w."""
    out = ()
    for e in entries:
        if e[0] == "Spread":
            out += tuple(w[e[1]])
        else:
            out += (eval(entry(e, Self(), {}), GLOBALS, w),)
    return out


def meets(value, sig, w):
    """A returned value has the declared type, for the valuation w."""
    st = State([], [()], {})
    v = ("int", str(value)) if isinstance(value, int) else ("arr", [*map(str, value)])
    d = {x: str(k) for x, k in w.items() if isinstance(k, int)}
    l = {x: [*map(str, k)] for x, k in w.items() if not isinstance(k, int)}
    return returned(st, v, sig, d, l)


def to_entry(e):
    """A dim as a signature's entry. Raises Reject if it isn't one."""

    def go(n):
        if isinstance(n, ast.Name):
            return ["Id", n.id]
        if isinstance(n, ast.Constant):
            return ["Int", n.value]
        if isinstance(n, ast.UnaryOp) and isinstance(n.operand, ast.Constant):
            return ["Int", -n.operand.value]
        if isinstance(n, ast.BinOp):
            f = {ast.Add: "Add", ast.Sub: "Sub", ast.Mult: "Mul"}[type(n.op)]
            return [f, go(n.left), go(n.right)]
        if isinstance(n, ast.Call):
            if n.func.id in ("prod", "len"):
                return ["Prod" if n.func.id == "prod" else "Rank", n.args[0].id]
            f = {"fdiv": "Div", "min": "Min", "max": "Max"}[n.func.id]
            return [f, *map(go, n.args)]
        raise Reject(ast.dump(n))

    return go(ast.parse(e, mode="eval").body)
