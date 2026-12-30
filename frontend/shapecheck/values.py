"""The largest value in an array of ints: an index that's past the end of an embedding,
or a label that isn't one of the classes, is an error when the code runs.

    tokens = torch.randint(0, 100, (4, 16))
    model(tokens)  # its nn.Embedding(50, 8) has no entry 99

It's known of torch.randint, arange and randperm, and it stays the same for parts of
an array, or another view of it. The stubs say what it must be: `assert input.max() <
num_embeddings`. That fact is what a call establishes, like an assert that it passes,
so the checker says when it can't hold, and tells callers of it too.

Random ints are taken to include the largest that they may be. So are some of them,
like tokens[:, :8], but not some of arange(100), whose first 8 are all less than 8. So
there are two bounds: the largest value, and the one that parts of the array may have,
which isn't known of arange.

A function that's given an array of ints, and relies on its values, gets more int
parameters in the IR, `x.max()` for the first and `x[...].max()` for the second. A call
passes what's known, and else UNKNOWN, for which nothing is wrong. Which functions rely
on them is only known at the end, so until then a call has a mark, MaxOf, for each array
(see finished).
"""

from __future__ import annotations

import ast
import re
from collections import Counter
from collections.abc import Iterable, Iterator
from typing import Optional

from . import ir
from .dtypes import INTS, NUMBER, of_annotation
from .ir import Json
from .signatures import Overload, ghost, last_name

UNKNOWN = ir.Lit(-1)
MARK = "MaxOf"
VALUES = " (the values of "
# the largest value in an array, and in parts of it
Bounds = tuple[Optional[Json], Optional[Json]]
# methods that give the same values
SAME = set(
    "view reshape flatten unflatten squeeze unsqueeze transpose permute t expand expand_as "
    "view_as reshape_as repeat contiguous clone detach cpu cuda to long int type_as flip "
    "roll".split()
)
ATTRIBUTES = {"T", "mT", "data"}
JOINED = {"torch.stack", "torch.cat", "torch.concat"}


def root(e: ast.expr) -> ast.expr:
    """What e is a view of, or a part."""
    while True:
        if isinstance(e, (ast.Subscript, ast.Attribute, ast.Starred)):
            e = e.value
        elif isinstance(e, ast.Call) and isinstance(e.func, ast.Attribute):
            e = e.func.value
        else:
            return e


def here(body: Iterable[ast.AST]) -> Iterator[ast.AST]:
    """What's in the statements, without the functions and classes they define."""
    for n in body:
        if not isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
            yield n
            yield from here(ast.iter_child_nodes(n))


def tested(test: ast.expr) -> Iterator[str]:
    """The names whose values a test is about: after `if x.max() < n` they may be less
    than what's known."""
    for n in ast.walk(test):
        f = n.func if isinstance(n, ast.Call) else None
        if isinstance(f, ast.Attribute) and f.attr in ("max", "amax", "all", "any", "item"):
            yield from (x.id for x in ast.walk(n) if isinstance(x, ast.Name))


def filled_once(body: Iterable[ast.stmt]) -> set[str]:
    """The names that are assigned once, and appended to in one place. That's so of each
    list that a comprehension is, though its name may be there again: a function that's
    followed from two places has the same one."""
    assigned, appended = Counter(), Counter()
    for n in here(body):
        if named(n) and isinstance(n.ctx, ast.Store):
            assigned[n.id] += 1
        elif isinstance(n, ast.Attribute) and named(n.value):
            if n.attr in ("append", "extend", "insert"):
                appended[n.value.id] += 1
    return {x for x, n in appended.items() if x[0] == "(" or n == assigned[x] == 1}


def variables(t: Json) -> Iterator[str]:
    if isinstance(t, list):
        if t and t[0] == "Var":
            yield t[1]
        else:
            for x in t:
                yield from variables(x)


def targets_of(s: ast.stmt) -> list[ast.expr]:
    """What s assigns, one by one."""
    out = list(s.targets) if isinstance(s, ast.Assign) else []
    return [x for t in out for x in (t.elts if isinstance(t, (ast.Tuple, ast.List)) else [t])]


def is_torch(f: ast.expr) -> bool:
    return isinstance(root(f), ast.Name) and root(f).id in ("torch", "F", "nn", "np")


def written(
    body: Iterable[ast.stmt],
    modules: Iterable[str],
    within: Iterable[ast.AST] | None = None,
    writers: Iterable[str] = (),
) -> set[str]:
    """The names whose arrays the statements may write into, or test the values of, and
    those that may be of the same arrays. A module's name, like torch, isn't one.

    Given within, only what those of them write into, and not what's tested. writers are
    the functions that write into what they're given."""
    links: dict[str, set[str]] = {}
    seeds: set[str] = set()

    def link(target: ast.expr, value: ast.expr) -> None:
        if isinstance(target, (ast.Tuple, ast.List)):
            same = isinstance(value, (ast.Tuple, ast.List)) and len(value.elts) == len(target.elts)
            for i, t in enumerate(target.elts):
                link(t, value.elts[i] if same else value)
            return
        a = root(target)
        for b in value.elts if isinstance(value, (ast.Tuple, ast.List)) else [value]:
            b = root(b)
            if isinstance(a, ast.Name) and isinstance(b, ast.Name):
                links.setdefault(a.id, set()).add(b.id)
                links.setdefault(b.id, set()).add(a.id)

    def seed(e: ast.expr) -> None:
        if isinstance(root(e), ast.Name):
            seeds.add(root(e).id)

    for n in here(body):
        if isinstance(n, ast.Assign):
            for t in n.targets:
                link(t, n.value)
        elif isinstance(n, ast.AnnAssign) and n.value is not None:
            link(n.target, n.value)
        elif isinstance(n, (ast.For, ast.comprehension)):
            link(n.target, n.iter)
    for n in here(body if within is None else within):
        if isinstance(n, ast.AugAssign):
            seed(n.target)
        elif isinstance(n, ast.Assign):
            for t in n.targets:
                for x in ast.walk(t):
                    if isinstance(x, ast.Subscript):
                        seed(x)
        elif isinstance(n, ast.Call):
            f = n.func
            if isinstance(f, ast.Attribute) and f.attr.endswith("_") and not f.attr.endswith("__"):
                seed(f.value)
            for k in n.keywords:
                if k.arg == "out":
                    seed(k.value)
            if last_name(f) in writers or "forward" in writers and not is_torch(f):
                for x in [*n.args, *(k.value for k in n.keywords)]:
                    seed(x)
        elif within is None and isinstance(n, (ast.If, ast.While, ast.Assert, ast.IfExp)):
            seeds.update(tested(n.test))
    out, todo = set(modules), list(seeds)
    while todo:
        name = todo.pop()
        if name not in out:
            out.add(name)
            todo += links.get(name, ())
    return out


class Values:
    """The part of Translator that knows the largest values of arrays of ints."""

    def parameter_values(self, fn: ast.FunctionDef, args: Iterable[ast.arg]) -> None:
        """What's known when a function starts."""
        self.largest_of = {}
        self.written = written(fn.body, self.aliases)
        self.in_lists = {}
        self.filled_once = filled_once(fn.body) - self.written
        for a in args:
            known = a.arg in self.locals and a.arg not in self.written
            if known and of_annotation(a.annotation) == INTS and is_array(a.annotation):
                self.largest_of[a.arg] = (ir.Var(ghost(a.arg)), ir.Var(ghost(a.arg, part=True)))

    def shifted(self, t: Json | None, by: Json, op: str, e: ast.AST) -> Json | None:
        """t + by, or t - by."""
        if t is None:
            return None
        if t[0] == by[0] == "Lit":
            return ir.Lit(t[1] + by[1] if op == "add" else t[1] - by[1])
        args = [("a", t), ("b", by)]
        return self.stub_call(self.stubs.functions[f"operator.{op}"], args, {}, e)

    def largest(self, e: ast.expr) -> Bounds | None:
        """The largest values that an array of ints may have, if they're known."""
        if isinstance(e, ast.Name):
            return self.largest_of.get(e.id) if e.id in self.locals else None
        if isinstance(e, ast.Subscript):
            b = self.largest(e.value)
            index = e.slice.elts if isinstance(e.slice, ast.Tuple) else [e.slice]
            if b is None or all(is_whole(i) for i in index):
                return b
            return some_of(b) if all(self.takes_any(i) for i in index) else None
        if isinstance(e, ast.Attribute):
            return self.largest(e.value) if e.attr in ATTRIBUTES else None
        if isinstance(e, ast.IfExp):
            a, b = self.largest(e.body), self.largest(e.orelse)
            return a if a == b else None
        if isinstance(e, ast.BinOp) and isinstance(e.op, (ast.Add, ast.Sub)):
            x, by = e.left, e.right
            if isinstance(e.op, ast.Add) and self.dtype(x) == NUMBER:
                x, by = by, x
            b = self.largest(x) if self.dtype(by) == NUMBER else None
            if b is None or self.unknown_here(b):
                return None
            op = "add" if isinstance(e.op, ast.Add) else "sub"
            return tuple(self.shifted(t, self.term(by), op, e) for t in b)
        if not isinstance(e, ast.Call):
            return None
        q = self.qualname(e.func)
        if q in JOINED and e.args and isinstance(e.args[0], (ast.List, ast.Tuple)):
            each = [self.largest(x) for x in e.args[0].elts]
            return each[0] if each and all(x == each[0] for x in each) else None
        if q in JOINED and e.args and named(e.args[0]) and e.args[0].id in self.lists:
            b = self.in_lists.get(e.args[0].id)
            return b if b is not None and all(map(self.in_scope, b)) else None
        if q in ("torch.randint", "torch.arange", "torch.randperm"):
            t = self.drawn_values(q.rpartition(".")[2], e)
            return None if t is None else (t, None if q == "torch.arange" else t)
        if isinstance(e.func, ast.Attribute) and e.func.attr in SAME:
            return self.largest(e.func.value)
        return None

    def appended(self, xs: ast.Name, items: list[ast.expr]) -> None:
        """Note what a list is of, if nothing else is appended to it. A comprehension is
        such a list too (see comprehensions.py)."""
        if xs.id in self.filled_once and len(items) == 1:
            b = self.largest(items[0])
            if b is not None:
                self.in_lists[xs.id] = some_of(b)

    def unknown_here(self, b: Bounds) -> bool:
        """Whether b is of a parameter, for which a call may pass UNKNOWN: that's less
        than any size, but UNKNOWN + 50 isn't."""
        return any(x.endswith(".max()") for t in b for x in variables(t))

    def in_scope(self, t: Json | None) -> bool:
        """Whether what a largest value is computed from is known here: what was noted in
        a loop isn't, after it."""
        return all(x.endswith(".max()") or x in self.locals for x in variables(t))

    def takes_any(self, i: ast.expr) -> bool:
        """Whether an index chooses by position, and not by value as a mask may."""
        if is_whole(i) or isinstance(i, ast.Slice) or self.dtype(i) == NUMBER:
            return True
        return self.largest(i) is not None  # like a randperm

    def drawn_values(self, f: str, e: ast.Call) -> Json | None:
        given = {k.arg: k.value for k in e.keywords}
        if None in given or any(isinstance(a, ast.Starred) for a in e.args):
            return None
        args = list(e.args)
        if f == "randint":
            if "size" not in given and args:
                args.pop()
            end = given.get("high") or (args[-1] if args else None)
        elif f == "arange":
            if len(args) > 2 or "step" in given:
                return None
            end = given.get("end") or (args[-1] if args else None)
        else:
            end = given.get("n") or (args[0] if args else None)
        if end is None or self.dtype(end) != NUMBER:
            return None
        return self.shifted(self.term(end), ir.Lit(1), "sub", e)

    def note_values(self, name: str, b: Bounds | None, e: ast.AST) -> None:
        """Say what the largest values are in the local name, which was just assigned.
        What they're computed from may change later, so they're given names."""
        if b is None or name in self.written:
            return
        found: list[tuple[Json, Json]] = []
        for t, what in zip(b, (ghost(name), ghost(name, part=True))):
            if t is None or t[0] != "Call" or any(x == t for x, _ in found):
                continue
            if self.before is None:
                return
            known = f"({what})"
            while known in self.taken:
                known = known[:-1] + "')"
            self.taken.add(known)
            self.before.append(ir.At(e.lineno, self.text(e), ir.Let(known, t)))
            self.locals[known] = known
            found.append((t, ir.Var(known)))
        whole, part = (next((v for x, v in found if x == t), t) for t in b)
        self.largest_of[name] = (whole, part)

    def check_values(
        self,
        name: str,
        overloads: list[tuple[Overload, Json]],
        args: list[Json],
        given: dict[str, ast.expr],
        e: ast.AST,
    ) -> None:
        """What a stub says of the values in its arguments, for a call. given has the
        argument for each parameter, and overloads have the signature that's used."""
        if self.before is None:
            return
        known = {}
        for p in sorted({p for ov, _ in overloads for p, _ in ov.values}):
            b = self.largest(given[p]) if isinstance(given.get(p), ast.expr) else None
            if b is not None and b[0] is not None:
                known[p] = b[0]
        if not known:
            return
        sigs = []
        for ov, sig in overloads:
            params = sig["params"] + [[ghost(p), ir.IntType()] for p in known]
            facts = [c for p, c in ov.values if p in known]
            sigs.append(ir.signature(params, ir.NoneType(), [], [], facts))
        key = f"{name}{VALUES}{', '.join(known)})"
        while self.env.get(key, sigs) != sigs:
            key += "'"  # other overloads
        self.env[key] = sigs
        call = ir.Call(key, [*args, *known.values()])
        self.before.append(ir.At(e.lineno, self.text(e), ir.Let("(the values)", call)))

    def marks(self, params: Iterable, given: dict[str, ast.expr]) -> list[Json]:
        """What a call to a function of the file says of the values it passes."""
        out = []
        for p in params:
            a = given.get(p.name)
            if of_annotation(p.annotation) == INTS and isinstance(a, ast.expr):
                b = self.largest(a)
                if b is not None and b != (None, None):
                    out.append([MARK, p.name, *b])
        return out


def items_of(e: ast.expr, n: int) -> list[ast.expr]:
    """What each of n targets is assigned, if e says so."""
    written_out = isinstance(e, (ast.Tuple, ast.List)) and len(e.elts) == n
    return e.elts if written_out and not any(isinstance(x, ast.Starred) for x in e.elts) else []


def named(e: ast.AST) -> bool:
    return isinstance(e, ast.Name)


def some_of(b: Bounds) -> Bounds:
    """The largest values in a part of an array that has these."""
    return b[1], b[1]


def is_whole(i: ast.expr) -> bool:
    """Whether an index keeps all of a dim, or adds one."""
    if isinstance(i, ast.Slice):
        return i.lower is None and i.upper is None and i.step is None
    return isinstance(i, ast.Constant) and i.value in (None, ...)


def said(message: str) -> str:
    """An error of the checker, as it's about the values that an array may have."""
    message = re.sub(re.escape(VALUES) + r"[^)]*\)'*", "", message)
    if ".max() = " in message:
        message = re.sub(
            r"this call always fails: (it|what it calls) asserts ",
            r"this call can fail: \1 needs ",
            message,
        )
    return message


def is_array(ann: ast.expr | None) -> bool:
    return any(isinstance(n, ast.Subscript) for n in ast.walk(ann)) if ann is not None else False


def by_name(params: Iterable, args: list, keywords: dict[str, ast.expr]) -> dict[str, ast.expr]:
    """The argument for each parameter, of those that are plain."""
    out = dict(keywords)
    for p, a in zip(params, args):
        if p.kind in ("varargs", "keyword") or isinstance(a, ast.Starred):
            break
        out[p.name] = a
    return out


def finished(functions: list[Json]) -> None:
    """Give the functions that rely on the values in an array parameters for the
    largest, and each call to one its arguments, in place of its marks."""

    def walk(x: Json, seen: set[int], marks: bool) -> Iterator[Json]:
        """The parts of x that are calls or variables, with those in marks or not."""
        if isinstance(x, dict):
            x = list(x.values())
        if not isinstance(x, list) or id(x) in seen:
            return
        seen.add(id(x))
        if x and x[0] in ("Call", "Var"):
            yield x
        if marks or not (x and x[0] == MARK):
            for y in x:
                yield from walk(y, seen, marks)

    def values(x: Json) -> list[str]:
        """The parameters for largest values that x uses, other than in marks."""
        variables = (v[1] for v in walk(x, set(), False) if v[0] == "Var")
        return [v for v in variables if v.endswith(".max()")]

    def marked(call: Json) -> dict[str, Json]:
        """The largest values that a call's marks say."""
        out = {}
        for m in call[2]:
            if m and m[0] == MARK:
                for t, part in zip(m[2:], (False, True)):
                    if t is not None:
                        out[ghost(m[1], part)] = t
        return out

    def head(f: Json) -> str:
        return f.get("group") or f["name"]

    used: dict[str, set[str]] = {head(f): set() for f in functions}
    calls = []
    passed = []  # a call passes a parameter's values on: from (f, x) to (g, y)
    seen: set[int] = set()
    for f in functions:
        used[head(f)].update(values(f["body"]))
        found = [x for x in walk(f["body"], set(), True) if x[0] == "Call" and x[1] in used]
        for call in found:
            for y, t in marked(call).items():
                passed += [(head(f), x, call[1], y) for x in values(t)]
            if id(call) not in seen:
                seen.add(id(call))
                calls.append(call)
    changed = True
    while changed:
        changed = False
        for f, x, g, y in passed:
            if y in used[g] and x not in used[f]:
                used[f].add(x)
                changed = True
    for f in functions:
        have = {p[0] for p in f["sig"]["params"]}
        extra = [[x, ir.IntType()] for x in sorted(used[head(f)]) if x not in have]
        f["sig"]["params"] = f["sig"]["params"] + extra
    for call in calls:
        known = marked(call)
        plain = [a for a in call[2] if not (a and a[0] == MARK)]
        call[2] = plain + [known.get(y, UNKNOWN) for y in sorted(used[call[1]])]
