"""Calls from the top level to functions that aren't annotated.

    def train(model, loader, optimizer):
        for x, y in loader:
            loss = F.cross_entropy(model(x), y)
            ...

    train(net, loader, optimizer)

What such a function takes isn't stated, but a call shows it. So where the top level
calls one, its body is checked there, in place of the call, for what it's given. Its
own names get a mark, so they can't be the caller's: x is x@@train:12 in a call on
line 12. A function that's called twice is checked twice, and one that's never called
isn't.
"""

from __future__ import annotations

import ast
import copy
import operator
import re
from collections.abc import Callable
from dataclasses import dataclass, field

from . import toplevel
from .datasets import shape_of

MARK = re.compile(r"@@\w+:\d+(\.\d+)?")
MAX_DEPTH = 5
MAX_COPIED = 200  # statements that without_returns may copy
MAX_STATEMENTS = 2000  # that all calls together may add
# annotations that don't say what a value's shapes are
GENERAL = {
    "Module", "DataLoader", "Dataset", "Namespace", "Any", "Callable", "Iterable", "Iterator",
    "dict", "Dict", "list", "List", "Sequence", "Generator", "SummaryWriter",
}  # fmt: skip


@dataclass
class Followed:
    """What came of the calls: the functions that were followed, by name, and why
    others weren't."""

    functions: dict[str, ast.FunctionDef] = field(default_factory=dict)
    refused: dict[str, str] = field(default_factory=dict)
    # mistakes, like a name that's read before anything defines it: line, function, message
    mistakes: list[tuple[int, str, str]] = field(default_factory=list)
    annotated: dict[str, int] = field(default_factory=dict)  # those with annotations -> line

    def unread(self) -> list[tuple[str, int]]:
        """The functions whose annotations nothing uses."""
        return [(n, line) for n, line in self.annotated.items() if n not in self.functions]


def unmarked(message: str) -> str:
    return MARK.sub("", message)


def last_names(ann: ast.expr) -> set[str]:
    return {
        n.id if isinstance(n, ast.Name) else n.attr
        for n in ast.walk(ann)
        if isinstance(n, (ast.Name, ast.Attribute))
    }


def params_of(fn: ast.FunctionDef) -> list[ast.arg]:
    a = fn.args
    return [*a.posonlyargs, *a.args, *a.kwonlyargs, *(x for x in (a.vararg, a.kwarg) if x)]


def is_open(fn: ast.FunctionDef) -> bool:
    """Whether fn's annotations leave out what its arguments are, so that it can only
    be checked where it's called."""
    a = fn.args
    named = [*a.posonlyargs, *a.args, *a.kwonlyargs]
    anns = [p.annotation for p in params_of(fn)] + [fn.returns]
    given = [a for a in anns if a is not None]
    if any(shape_of(n) is not None for a in given for n in ast.walk(a)):
        return False
    if not given or any(p.annotation is None for p in named):
        return True
    return any(last_names(a) & GENERAL for a in given)


def refusal(fn: ast.FunctionDef, transparent: Callable[[ast.expr], bool]) -> str | None:
    """Why fn's body can't take the place of a call, if it can't."""
    if not all(map(transparent, fn.decorator_list)):
        return "it has a decorator"
    if fn.args.vararg or fn.args.kwarg:
        return "it takes `*` or `**` arguments"
    for s in fn.body:
        for n in ast.walk(s):
            if isinstance(n, (ast.Yield, ast.YieldFrom, ast.Await)):
                return "it's a generator"
            if isinstance(n, (*toplevel.DEFINITIONS, ast.Global, ast.Nonlocal)):
                return "it has definitions or imports of its own"
    return None


def returns(s: ast.AST) -> bool:
    return any(isinstance(n, ast.Return) for n in ast.walk(s))


def results(fn: ast.FunctionDef) -> list[str]:
    """What the values that fn returns are called: one name, or one for each part
    if it always returns as many, or none."""
    values = [n.value for s in fn.body for n in ast.walk(s) if isinstance(n, ast.Return)]
    if all(v is None for v in values):
        return []
    counts = {len(v.elts) if isinstance(v, ast.Tuple) else None for v in values}
    count = counts.pop() if len(counts) == 1 else None
    return ["the result"] if count is None else [f"result {i}" for i in range(count)]


def without_returns(fn: ast.FunctionDef, names: list[str]) -> list[ast.stmt] | str:
    """fn's body, where each path ends in giving names what it returns, rather than in
    a `return`: `if c: return a`, and then more, is `if c: result = a`, and else more.
    Or why that can't be said."""
    copied = 0

    def given(value: ast.expr | None, at: ast.stmt) -> list[ast.stmt]:
        value = value or ast.copy_location(ast.Constant(None), at)
        values = [value] if names == ["the result"] else getattr(value, "elts", [])
        targets = [ast.copy_location(ast.Name(n, ast.Store()), at) for n in names]
        # each is what it is, whatever the others are
        return [
            ast.copy_location(ast.Assign([t], v), at) for t, v in zip(targets, values)
        ]  # fmt: skip

    def visit(stmts: list[ast.stmt]) -> list[ast.stmt]:
        nonlocal copied
        out: list[ast.stmt] = []
        for i, s in enumerate(stmts):
            if isinstance(s, ast.Return):
                return [*out, *given(s.value, s)] or [ast.copy_location(ast.Pass(), s)]
            if isinstance(s, ast.Raise):
                return [*out, s]
            if not returns(s):
                out.append(s)
                continue
            rest = stmts[i + 1 :]
            copied += len(rest)
            if copied > MAX_COPIED:
                raise ValueError("it returns in too many places")
            s = copy.copy(s)
            if isinstance(s, ast.If):
                s.orelse = visit([*s.orelse, *rest])
            elif not isinstance(s, ast.With):
                where = "a loop" if isinstance(s, (ast.For, ast.While)) else "a `try`"
                raise ValueError(f"it returns from inside {where}")
            s.body = visit([*s.body, *rest])
            return [*out, s]
        at = stmts[-1] if stmts else fn
        return [*out, *given(None, at)] or [ast.copy_location(ast.Pass(), at)]

    try:
        return visit(fn.body)
    except ValueError as err:
        return str(err)


class Follower:
    def __init__(
        self,
        tree: ast.Module,
        transparent: Callable[[ast.expr], bool],
        local: set[str],
        known: set[str],
        counts: dict[str, int],
    ):
        self.local = local
        self.known = known
        self.result = Followed()
        self.added = 0
        self.functions = {}
        self.transparent = transparent
        for s in tree.body:
            if isinstance(s, ast.FunctionDef) and counts.get(s.name) == 1 and is_open(s):
                self.functions[s.name] = s
        self.calls: list[str] = []  # those being followed
        self.branches = 0  # those of `if`s around the statement
        self.sites: dict[tuple[str, int], int] = {}

    def block(self, stmts: list[ast.stmt], hidden: set[str]) -> list[ast.stmt]:
        """The statements, with the calls in them followed. hidden are names that
        aren't the file's functions here."""
        out: list[ast.stmt] = []
        for s in stmts:
            before: list[ast.stmt] = []
            s = copy.copy(s)
            if isinstance(s, (ast.Expr, ast.Assign, ast.AugAssign, ast.AnnAssign, ast.Return)):
                if s.value is not None:
                    s.value = self.expression(s.value, before, hidden)
                if isinstance(s, ast.Expr) and hasattr(s.value, "result"):
                    s = None  # the call was all of it
            elif isinstance(s, ast.For):
                s.iter = self.expression(s.iter, before, hidden)
            elif isinstance(s, ast.If):
                s.test = self.expression(s.test, before, hidden)
            self.branches += isinstance(s, ast.If)
            if isinstance(s, (ast.For, ast.If, ast.With)):
                s.body = self.block(s.body, hidden) or [ast.copy_location(ast.Pass(), s)]
                if not isinstance(s, ast.With):
                    s.orelse = self.block(s.orelse, hidden)
            self.branches -= isinstance(s, ast.If)
            out += before
            if s is not None:
                out += unpacked(s)
        return out

    def expression(self, e: ast.expr, before: list[ast.stmt], hidden: set[str]) -> ast.expr:
        """e, with the result of each call that's followed in place of it. Only calls
        that are always evaluated are."""
        if isinstance(e, ast.Call):
            e = copy.copy(e)
            if isinstance(e.func, ast.Attribute):
                e.func = self.expression(e.func, before, hidden)
            given, e.args = e.args, []
            for a in given:
                if not isinstance(a, ast.Starred):
                    e.args.append(self.expression(a, before, hidden))
                    continue
                pair = self.expression(a.value, before, hidden)
                if isinstance(pair, ast.Tuple):  # f(*g()), where g returns a tuple
                    e.args += pair.elts
                else:
                    e.args.append(ast.copy_location(ast.Starred(pair, ast.Load()), a))
            e.keywords = [copy.copy(k) for k in e.keywords]
            for k in e.keywords:
                k.value = self.expression(k.value, before, hidden)
            if isinstance(e.func, ast.Name) and e.func.id in self.functions.keys() - hidden:
                return self.follow(e, before) or e
            return e
        kinds = (ast.BinOp, ast.UnaryOp, ast.Tuple, ast.List, ast.Attribute, ast.Subscript)
        if isinstance(e, (*kinds, ast.JoinedStr, ast.FormattedValue)):
            e = copy.copy(e)
            for name, x in ast.iter_fields(e):
                if isinstance(x, list):
                    setattr(e, name, [self.expression(y, before, hidden) for y in x])
                elif isinstance(x, ast.expr):
                    setattr(e, name, self.expression(x, before, hidden))
            if isinstance(e, ast.Subscript) and hasattr(e.value, "result"):
                i = e.slice.value if isinstance(e.slice, ast.Constant) else None  # f(x)[0]
                if isinstance(e.value, ast.Tuple) and type(i) is int and i < len(e.value.elts):
                    return e.value.elts[i]
        return e

    def follow(self, e: ast.Call, before: list[ast.stmt]) -> ast.expr | None:
        """Put the body of the function that e calls in before, and give what it
        returns. None if it can't be followed."""
        name = e.func.id
        fn = self.functions[name]
        why = refusal(fn, self.transparent)
        if name in self.calls or len(self.calls) >= MAX_DEPTH:
            why = why or "it calls itself"
        size = sum(isinstance(n, ast.stmt) for n in ast.walk(fn))
        if self.added + size > MAX_STATEMENTS:
            why = why or "there are too many calls to follow"
        own = {p.arg for p in params_of(fn)} | {x for s in fn.body for x in toplevel.stored(s)}
        if name not in self.result.functions and why is None:
            params = {p.arg for p in params_of(fn)}
            for n in toplevel.undefined(ast.Module(fn.body, []), params | (self.known - own)):
                in_main = n.id in self.local and n.id not in own
                message = f"`{n.id}` isn't defined before this"
                message += ": only `main` has it" if in_main else ""
                self.result.mistakes.append((n.lineno, name, message))
        names = results(fn)
        plain = without_returns(fn, names)
        if isinstance(plain, str):
            why = why or plain
        given = None if why else arguments(fn, e)
        if given is None:
            self.result.refused.setdefault(name, why or "a call gives it other arguments")
            return None
        self.added += size
        site = (name, e.lineno)
        n = self.sites[site] = self.sites.get(site, 0) + 1
        mark = f"@@{name}:{e.lineno}" + (f".{n}" if n > 1 else "")
        changed = {x for s in fn.body for x in toplevel.stored(s)}
        values: dict[str, ast.expr] = {}
        for p, value in given.items():
            if p not in changed and isinstance(value, (ast.Name, ast.Constant)):
                values[p] = value
            else:
                target = ast.copy_location(ast.Name(p + mark, ast.Store()), e)
                before.append(ast.copy_location(ast.Assign([target], value), e))
        own |= set(names)
        body = [Marked(own, mark, values).visit(copy.deepcopy(s)) for s in plain]
        body = Decided().visit(ast.Module(body, [])).body
        if isinstance(body[0], ast.Expr) and isinstance(body[0].value, ast.Constant):
            body.pop(0)
        if any(isinstance(s, ast.Raise) for s in body) and not self.branches:
            error = next(s for s in body if isinstance(s, ast.Raise))
            message = f"the call on line {e.lineno} always gets to this `raise`"
            self.result.mistakes.append((error.lineno, name, message))
        self.calls.append(name)
        body = self.block(body, set())
        self.calls.pop()
        self.result.functions[name] = fn
        before += body
        parts = [ast.copy_location(ast.Name(n + mark, ast.Load()), e) for n in names]
        if not parts:
            result = ast.copy_location(ast.Constant(None), e)
        elif names == ["the result"]:
            [result] = parts
        else:
            result = ast.copy_location(ast.Tuple(parts, ast.Load()), e)
        result.result = True
        return result


def unpacked(s: ast.stmt) -> list[ast.stmt]:
    """`a, b = f(x)`, where f is followed, as an assignment for each."""
    if not (
        isinstance(s, ast.Assign)
        and len(s.targets) == 1
        and isinstance(s.targets[0], (ast.Tuple, ast.List))
        and isinstance(s.value, ast.Tuple)
        and hasattr(s.value, "result")
        and len(s.targets[0].elts) == len(s.value.elts)
        and not any(isinstance(t, ast.Starred) for t in s.targets[0].elts)
    ):
        return [s]
    pairs = zip(s.targets[0].elts, s.value.elts)
    return [ast.copy_location(ast.Assign([t], v), s) for t, v in pairs]


COMPARE = {
    ast.Eq: operator.eq, ast.NotEq: operator.ne, ast.Lt: operator.lt, ast.LtE: operator.le,
    ast.Gt: operator.gt, ast.GtE: operator.ge, ast.Is: operator.is_, ast.IsNot: operator.is_not,
    ast.In: lambda a, b: a in b, ast.NotIn: lambda a, b: a not in b,
}  # fmt: skip


class Decided(ast.NodeTransformer):
    """Leaves out what a test rules out, if what a call gives decides the test, like
    `if how == "mean"` where how is "sum"."""

    def constant(self, e: ast.expr) -> tuple[object] | None:
        """The value of an expression of constants."""
        if isinstance(e, ast.Constant):
            return (e.value,)
        if isinstance(e, (ast.Tuple, ast.List, ast.Set)):
            parts = [self.constant(x) for x in e.elts]
            return None if None in parts else (tuple(p[0] for p in parts),)
        if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.Not):
            x = self.constant(e.operand)
            return None if x is None else (not x[0],)
        if isinstance(e, ast.Compare) and len(e.ops) == 1:
            a, b = self.constant(e.left), self.constant(e.comparators[0])
            if a is None or b is None:
                return None
            identity = isinstance(e.ops[0], (ast.Is, ast.IsNot))
            if identity and not any(x is None or isinstance(x, bool) for x in (a[0], b[0])):
                return None
            try:
                return (COMPARE[type(e.ops[0])](a[0], b[0]),)
            except TypeError:
                return None
        return None

    def test(self, e: ast.expr) -> ast.expr:
        """A test without the parts of an `and` or `or` that are decided."""
        if isinstance(e, ast.BoolOp):
            stop = isinstance(e.op, ast.Or)
            values = []
            for v in map(self.test, e.values):
                known = self.constant(v)
                if known is None:
                    values.append(v)
                elif bool(known[0]) is stop:
                    values.append(ast.copy_location(ast.Constant(stop), v))
                    break  # the rest isn't evaluated
            if not values:
                return ast.copy_location(ast.Constant(not stop), e)
            if len(values) == 1:
                return values[0]
            return ast.copy_location(ast.BoolOp(e.op, values), e)
        if isinstance(e, ast.UnaryOp) and isinstance(e.op, ast.Not):
            e = ast.copy_location(ast.UnaryOp(e.op, self.test(e.operand)), e)
        known = self.constant(e)
        return e if known is None else ast.copy_location(ast.Constant(bool(known[0])), e)

    def visit_If(self, s: ast.If) -> ast.AST | list[ast.stmt]:
        s.test = self.test(s.test)
        if isinstance(s.test, ast.Constant):
            taken = s.body if s.test.value else s.orelse
            out = []
            for x in taken:
                x = self.visit(x)
                out += x if isinstance(x, list) else [x]
            return out or ast.copy_location(ast.Pass(), s)
        return self.generic_visit(s)

    def visit_IfExp(self, e: ast.IfExp) -> ast.AST:
        e.test = self.test(e.test)
        if isinstance(e.test, ast.Constant):
            return self.visit(e.body if e.test.value else e.orelse)
        return self.generic_visit(e)


class Marked(ast.NodeTransformer):
    """Gives a function's own names a mark, and puts in what it's given."""

    def __init__(self, own: set[str], mark: str, values: dict[str, ast.expr]):
        self.own, self.mark, self.values = own, mark, values

    def visit_Name(self, n: ast.Name) -> ast.AST:
        if n.id in self.values:
            value = copy.copy(self.values[n.id])
            return ast.copy_location(value, n)
        if n.id in self.own:
            n.id += self.mark
        return n

    def visit_arg(self, n: ast.arg) -> ast.AST:
        # a lambda's parameter
        if n.arg in self.own:
            n.arg += self.mark
        return n


def arguments(fn: ast.FunctionDef, call: ast.Call) -> dict[str, ast.expr] | None:
    """What a call gives each parameter, or None if it's wrong or can't be told."""
    a = fn.args
    positional = [p.arg for p in [*a.posonlyargs, *a.args]]
    if any(isinstance(x, ast.Starred) for x in call.args) or len(call.args) > len(positional):
        return None
    out = dict(zip(positional, call.args))
    names = {*(p.arg for p in a.args), *(p.arg for p in a.kwonlyargs)}
    for k in call.keywords:
        if k.arg not in names or k.arg in out:
            return None
        out[k.arg] = k.value
    defaults = dict(zip(positional[len(positional) - len(a.defaults) :], a.defaults))
    defaults.update((p.arg, d) for p, d in zip(a.kwonlyargs, a.kw_defaults) if d is not None)
    for p in [*positional, *(p.arg for p in a.kwonlyargs)]:
        if p not in out:
            if not isinstance(defaults.get(p), ast.Constant):
                return None  # another default is what it was when fn was defined
            out[p] = defaults[p]
    return out


def followed(
    tree: ast.Module,
    transparent: Callable[[ast.expr], bool],
    local: set[str],
    known: set[str],
    counts: dict[str, int],
) -> tuple[ast.Module, Followed]:
    """The program, where the calls of the top level to open functions are followed,
    and these have no annotations, so that they're not checked by themselves. local are
    the names that only `main` has, and known the ones that functions can read."""
    if any(isinstance(n, ast.Global) for n in ast.walk(tree)) or toplevel.dynamic_names(tree):
        return tree, Followed()
    f = Follower(tree, transparent, local, known, counts)
    if not f.functions:
        return tree, f.result
    body = []
    for s in tree.body:
        if isinstance(s, ast.If) and toplevel.is_main(s.test):
            s = copy.copy(s)
            s.body = f.block(s.body, local) or [ast.copy_location(ast.Pass(), s)]
            body.append(s)
        elif isinstance(s, toplevel.DEFINITIONS):
            if isinstance(s, ast.FunctionDef) and s.name in f.functions:
                s = copy.deepcopy(s)
                if s.returns is not None or any(p.annotation for p in params_of(s)):
                    f.result.annotated[s.name] = s.lineno
                s.returns = None
                for p in params_of(s):
                    p.annotation = None
            body.append(s)
        else:
            body += f.block([s], local)
    new = copy.copy(tree)
    new.body = body
    return new, f.result
