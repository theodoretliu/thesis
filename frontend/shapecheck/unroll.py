"""A method of a class whose structure is known, as one without it.

A U-Net's forward goes over lists of different modules, and keeps a stack of
arrays whose shapes all differ:

    hs = [self.conv_in(x)]
    for i in range(self.num_resolutions):
        for j in range(self.num_res_blocks):
            hs.append(self.down[i].block[j](hs[-1], temb))

specialise.py has run __init__, so how many of each there are is known. Here
the loops are unrolled, an `if` on the structure is decided, each module is
named by the attribute it has in the specialisation, and each item of the stack
becomes a local:

    hs[0] = self.conv_in(x)
    hs[1] = self.(down[0].block[0])(hs[0], temb)
    ...

What's left is checked like any other method."""

from __future__ import annotations

import ast
import copy
from collections.abc import Iterator
from dataclasses import dataclass
from typing import TYPE_CHECKING, Any

from .signatures import FrontendError
from .specialise import CHANGING, ListValue, Modules, Space, at, fold, load, number_of, truth

if TYPE_CHECKING:
    from .translate import Translator

MAX_STATEMENTS = 5000


@dataclass
class Lost:
    """What's known of a name whose value depends on what ran."""

    message: str


class Leave(Exception):
    """These lists are changed in a loop that stays one, so they're left to
    the translator, which knows lists that grow in a loop."""

    def __init__(self, names: set[str]):
        super().__init__(", ".join(names))
        self.names = names


class Unroller:
    def __init__(self, t: Translator, statics: dict[str, Any]):
        self.t, self.statics = t, statics
        self.left: set[str] = set()  # see Leave
        self.start()

    def start(self) -> None:
        self.env: dict[str, Any] = {}  # what's known of locals
        # those that no statement that's left assigns: the lists, and modules
        # and numbers that loops go over
        self.silent: set[str] = set()
        self.where: list[tuple[str, int]] = []  # the loops' variables
        self.maybe = 0  # inside what may not be evaluated
        self.used: set[str] = set()  # the locals made for lists' items
        self.count = 0

    def method(self, fn: ast.FunctionDef) -> ast.FunctionDef:
        if not fn.args.args and not fn.args.posonlyargs:
            return fn
        self.me = (fn.args.posonlyargs + fn.args.args)[0].arg
        self.changed = {
            n.func.value.id
            for n in ast.walk(fn)
            if isinstance(n, ast.Call)
            and isinstance(n.func, ast.Attribute)
            and isinstance(n.func.value, ast.Name)
            and n.func.attr in CHANGING
        }
        fn = copy.copy(fn)
        fn.args = copy.deepcopy(fn.args)
        for a in [*fn.args.posonlyargs, *fn.args.args, *fn.args.kwonlyargs]:
            if a.annotation is not None:
                a.annotation = self.annotation(a.annotation)
        if fn.returns is not None:
            fn.returns = self.annotation(fn.returns)
        body = fn.body
        while True:
            try:
                self.start()
                fn.body = self.block(body)
                return fn
            except Leave as leave:
                self.left |= leave.names

    def annotation(self, ann: ast.expr) -> ast.expr:
        """An annotation, where a size like {2**(self.levels - 1)} is a number."""
        outer = self

        class Sizes(ast.NodeTransformer):
            def visit_Constant(self, n: ast.Constant) -> ast.AST:
                if not isinstance(n.value, str) or "{" not in n.value:
                    return n
                out, rest = "", n.value
                while "{" in rest:
                    before, _, rest = rest.partition("{")
                    inside, close, rest = rest.partition("}")
                    size = inside
                    if close:
                        try:
                            v = outer.expr(ast.parse(inside.strip(), mode="eval").body)
                            number = number_of(v)
                            if type(number) is int and number >= 0:
                                out += f"{before}{number}"
                                continue
                        except (SyntaxError, FrontendError):
                            pass
                    out += before + "{" + size + close
                return at(ast.Constant(out + rest), n)

        return Sizes().visit(copy.deepcopy(ann))

    # ---- statements ----

    def block(self, stmts: list[ast.stmt]) -> list[ast.stmt]:
        out: list[ast.stmt] = []
        for s in stmts:
            self.count += 1
            if self.count > MAX_STATEMENTS:
                raise FrontendError("this is too long once its loops are unrolled", s)
            new = list(self.stmt(s))
            for x in new:
                if self.where and not hasattr(x, "iteration"):
                    x.iteration = ", ".join(f"{n}={i}" for n, i in self.where)
            out += new
            if new and isinstance(new[-1], (ast.Return, ast.Raise, ast.Break, ast.Continue)):
                break  # what follows doesn't run
        return out

    def stmt(self, s: ast.stmt) -> Iterator[ast.stmt]:
        if isinstance(s, ast.If):
            yield from self.branch(s)
        elif isinstance(s, ast.For):
            yield from self.loop(s)
        elif isinstance(s, ast.With):
            s = copy.copy(s)
            s.body = self.block(s.body)
            yield s
        elif isinstance(s, (ast.FunctionDef, ast.ClassDef)):
            yield s
        elif isinstance(s, ast.Expr) and self.pushed(s.value) is not None:
            name, how, args = self.pushed(s.value)
            items = self.env[name].items
            if how == "append" and len(args) == 1:
                yield from self.push(name, items, self.expr(args[0]), s)
            elif how == "extend" and len(args) == 1:
                more = self.value(args[0])
                if not isinstance(more, ListValue):
                    raise FrontendError(f"what `{self.t.text(args[0])}` has isn't known here", s)
                for x in list(more.items):
                    yield from self.push(name, items, x, s)
            else:
                raise FrontendError(f"`{self.t.text(s)}` isn't supported yet", s)
        elif self.popped(s):
            self.expr(s.value)  # which removes it
        elif isinstance(s, (ast.Assign, ast.AnnAssign)):
            targets = s.targets if isinstance(s, ast.Assign) else [s.target]
            if s.value is None:
                yield s
                return
            value = self.value(s.value)
            name = targets[0].id if len(targets) == 1 and isinstance(targets[0], ast.Name) else None
            if name in self.left and isinstance(value, ListValue):
                value = at(ast.List(list(value.items), ast.Load()), s.value)
            if isinstance(value, ListValue) and name is not None:
                self.unshared(name, value, s)
                items: list[Any] = []
                for x in value.items:
                    yield from self.push(name, items, x, s)
                value = ListValue(items)
            for t in targets:
                for n in ast.walk(t):
                    if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store):
                        self.forget(n.id)
            if isinstance(value, ListValue) and isinstance(targets[0], (ast.Tuple, ast.List)):
                # h, w = self.size
                if len(targets) == 1 and all(isinstance(x, ast.expr) for x in value.items):
                    if not any(isinstance(x, ast.Starred) for x in targets[0].elts):
                        value = at(ast.Tuple(list(value.items), ast.Load()), s.value)
            if not isinstance(value, ast.expr) or (name is not None and self.is_module(value)):
                # block = self.down[i].block, which only names what's known
                if name is None:
                    raise FrontendError(f"`{self.t.text(s)}` isn't supported yet", s)
                self.env[name] = value
                self.silent.add(name)
                return
            s = copy.copy(s)
            s.value = value
            if isinstance(s, ast.Assign):
                s.targets = [self.target(t) for t in targets]
            if name is not None and self.number(value):
                self.env[name] = value  # an int that loops may depend on
            yield s
        elif isinstance(s, (ast.While, ast.Try, ast.Delete)):
            raise FrontendError(f"`{self.t.text(s)}` isn't supported yet", s)
        else:
            s = copy.copy(s)
            if isinstance(s, ast.AugAssign):
                old = self.expr(load(s.target))
                if isinstance(self.value(load(s.target)), ListValue):
                    raise FrontendError(f"`{self.t.text(s)}` isn't supported yet: use `extend`", s)
            for k, v in ast.iter_fields(s):
                if isinstance(v, ast.expr):
                    setattr(s, k, self.target(v) if k == "target" else self.expr(v))
            if isinstance(s, ast.AugAssign) and isinstance(s.target, ast.Name):
                if s.target.id in self.silent:
                    # i += 1 of a loop's variable, whose value is written out
                    s = at(ast.Assign([s.target], ast.BinOp(old, s.op, s.value)), s)
                self.forget(s.target.id)
            yield s

    def number(self, e: ast.expr) -> bool:
        return type(number_of(e)) in (int, bool)

    def is_module(self, e: Any) -> bool:
        """Whether e is one of self's modules, by its attribute."""
        return isinstance(e, ast.Attribute) and getattr(e, "module", False)

    def forget(self, name: str) -> None:
        """name is assigned by a statement that's left."""
        self.env.pop(name, None)
        self.silent.discard(name)

    def lose(self, name: str, why: str) -> None:
        """What name is now isn't known. If a statement assigns it, that's for
        the translator."""
        if name in self.silent:
            self.env[name] = Lost(f"what `{name}` is isn't known here, after {why}")
        else:
            self.env.pop(name, None)

    def unshared(self, name: str, value: ListValue, s: ast.stmt) -> None:
        """Check that a list that's changed doesn't have a second name."""
        for n, v in self.env.items():
            if v is value and n != name and self.changed & {n, name}:
                raise FrontendError(
                    f"`{self.t.text(s)}` gives `{n}` a second name, which would change with it", s
                )

    def target(self, t: ast.expr) -> ast.expr:
        if isinstance(t, ast.Subscript):
            if isinstance(self.value(t.value), (ListValue, Modules)):
                raise FrontendError(f"assigning to `{self.t.text(t)}` isn't supported yet", t)
            t = copy.copy(t)
            t.value, t.slice = self.expr(t.value), self.expr(t.slice)
        return t

    def branch(self, s: ast.If) -> Iterator[ast.stmt]:
        test = self.expr(s.test)
        known = truth(test) if isinstance(test, ast.Constant) else None
        if known is not None:
            yield from self.block(s.body if known else s.orelse)
            return
        s = copy.copy(s)
        s.test = test
        before, silent = self.copied(), set(self.silent)
        s.body = self.block(s.body)
        after, self.env = self.env, before
        silent, self.silent = self.silent, silent
        s.orelse = self.block(s.orelse)
        # what's known after it is what both branches leave
        ends = [bool(b) and isinstance(b[-1], (ast.Return, ast.Raise)) for b in (s.body, s.orelse)]
        if ends[1]:
            self.env, self.silent = after, silent
        elif not ends[0]:
            either = self.silent | silent
            for n in dict.fromkeys([*self.env, *after]):
                old, new = self.env.get(n), after.get(n)
                if old is not None and new is not None and known_as(new) == known_as(old):
                    continue
                both = isinstance(old, ListValue) and isinstance(new, ListValue)
                if not both or len(new.items) != len(old.items):
                    self.silent = either
                    self.lose(n, "an `if` that changes it in one branch")
                    continue
                # a local for each item that differs, assigned in both branches
                for i, (x, y) in enumerate(zip(new.items, old.items)):
                    if known_as(x) != known_as(y):
                        if self.is_module(x) or self.is_module(y):
                            self.lose(n, "an `if` that changes it in one branch")
                            break
                        local = self.fresh(f"{n}[{i}]")
                        for body, v in ((s.body, x), (s.orelse, y)):
                            target = at(ast.Name(local, ast.Store()), s)
                            body.append(at(ast.Assign([target], v), s))
                        old.items[i] = at(ast.Name(local, ast.Load()), s)
            self.silent = either
        s.body = s.body or [at(ast.Pass(), s)]
        yield s

    def copied(self) -> dict[str, Any]:
        return {
            k: ListValue(list(v.items)) if isinstance(v, ListValue) else v
            for k, v in self.env.items()
        }

    def loop(self, s: ast.For) -> Iterator[ast.stmt]:
        over = self.over(s.iter)
        if over is None or s.orelse:
            # a loop that isn't about the structure stays one
            stored = {
                x.id
                for x in ast.walk(s)
                if isinstance(x, ast.Name) and isinstance(x.ctx, ast.Store)
            }
            inside = {n for n in self.env if isinstance(self.env[n], ListValue)}
            inside = {n for n in inside if n in stored or changes(s.body, n)}
            if inside - self.left:
                raise Leave(inside)
            s = copy.copy(s)
            s.iter = self.expr(s.iter)
            # nothing is known of what it assigns: at the start of an
            # iteration, or after the loop, which may not have run
            for n in stored:
                self.lose(n, "a loop that assigns it")
            s.body = self.block(s.body)
            s.orelse = self.block(s.orelse)
            for n in stored:
                self.lose(n, "a loop that assigns it")
            yield s
            return
        jumps = [n for x in s.body for n in ast.walk(x) if isinstance(n, (ast.Break, ast.Continue))]
        if jumps:
            raise FrontendError(
                "`break` and `continue` aren't supported in a loop over the modules of a known "
                "structure",
                jumps[0],
            )
        for n in {x.id for x in ast.walk(s.iter) if isinstance(x, ast.Name)}:
            if isinstance(self.env.get(n), ListValue) and changes(s.body, n):
                raise FrontendError(f"this loop changes `{n}`, which it goes over", s)
        for i, item in enumerate(over):
            named = {}
            self.bind(s.target, item, named, s)
            for n, v in named.items():
                self.forget(n)
                if isinstance(v, ast.expr) and not (self.number(v) or self.is_module(v)):
                    # an array of a list: the variable is a local like others
                    yield at(ast.Assign([at(ast.Name(n, ast.Store()), s)], v), s)
                else:
                    self.env[n] = v
                    self.silent.add(n)
            shown = next(iter(named), "iteration")
            number = number_of(named[shown]) if shown in named else None
            self.where.append((shown, i if number is None else number))
            try:
                yield from self.block(s.body)
            finally:
                self.where.pop()

    def bind(self, target: ast.expr, item: Any, out: dict[str, Any], s: ast.stmt) -> None:
        if isinstance(target, ast.Name):
            out[target.id] = item
            return
        items = item.items if isinstance(item, (ListValue, Modules)) else None
        if isinstance(target, (ast.Tuple, ast.List)) and items is not None:
            if len(items) == len(target.elts):
                for t, x in zip(target.elts, items):
                    self.bind(t, x, out, s)
                return
        raise FrontendError(f"`{self.t.text(s)}` isn't supported yet", s)

    def over(self, e: ast.expr) -> list[Any] | None:
        """What a loop goes over, if it's known."""
        if isinstance(e, ast.Call) and isinstance(e.func, ast.Name) and not e.keywords:
            f = e.func.id
            if f == "range":
                bounds = [number_of(self.expr(x)) for x in e.args]
                if not bounds or any(type(b) is not int for b in bounds):
                    return None
                return [at(ast.Constant(i), e) for i in range(*bounds)]
            parts = [self.over(x) for x in e.args]
            if None in parts or not parts:
                return None
            if f == "reversed" and len(parts) == 1:
                return parts[0][::-1]
            if f == "enumerate" and len(parts) == 1:
                return [ListValue([at(ast.Constant(i), e), x]) for i, x in enumerate(parts[0])]
            if f == "zip":
                return [ListValue(list(xs)) for xs in zip(*parts)]
            return None
        v = self.value(e)
        if isinstance(v, (ListValue, Modules)):
            return [self.named(x, e) for x in v.items]
        return None

    # ---- the stack ----

    def push(self, name: str, items: list[Any], x: Any, s: ast.stmt) -> Iterator[ast.stmt]:
        """Add x to a list: as a local, unless it's what's known already."""
        if not isinstance(x, ast.expr) or self.is_module(x) or self.number(x):
            items.append(x)
            return
        local = self.fresh(f"{name}[{len(items)}]")
        items.append(at(ast.Name(local, ast.Load()), x))
        yield at(ast.Assign([at(ast.Name(local, ast.Store()), s)], x), s)

    def fresh(self, local: str) -> str:
        """A name that no item had: an item keeps its value when another takes
        its place, as in xs = [xs[1], xs[0]]."""
        name, k = local, 1
        while name in self.used:
            k += 1
            name = f"{local}#{k}"
        self.used.add(name)
        return name

    def popped(self, s: ast.stmt) -> bool:
        """Whether s is hs.pop(), for a list that's known."""
        return (
            isinstance(s, ast.Expr)
            and isinstance(s.value, ast.Call)
            and isinstance(s.value.func, ast.Attribute)
            and s.value.func.attr == "pop"
            and isinstance(s.value.func.value, ast.Name)
            and isinstance(self.env.get(s.value.func.value.id), ListValue)
        )

    def pushed(self, e: ast.expr) -> tuple[str, str, list[ast.expr]] | None:
        """The name, method and arguments of hs.append(x)."""
        if isinstance(e, ast.Call) and isinstance(e.func, ast.Attribute) and not e.keywords:
            f = e.func
            if isinstance(f.value, ast.Name) and f.attr in ("append", "extend"):
                if isinstance(self.value(f.value), ListValue):
                    return f.value.id, f.attr, e.args
        return None

    # ---- expressions ----

    def expr(self, e: ast.expr) -> ast.expr:
        v = self.value(e)
        if isinstance(v, (Modules, Space)):
            raise FrontendError(f"`{self.t.text(e)}` can only be indexed, or looped over, here", e)
        if isinstance(v, ListValue):
            return at(ast.List(list(v.items), ast.Load()), e)
        return v

    def value(self, e: ast.expr) -> Any:
        """e, or what's known of it: a number, one of self's modules, or a
        list of them."""
        if isinstance(e, ast.Name):
            v = self.env.get(e.id)
            if isinstance(v, Lost):
                raise FrontendError(v.message, e)
            return e if v is None else self.named(v, e)
        if isinstance(e, ast.List):
            if any(isinstance(x, ast.Starred) for x in e.elts):
                items = []
                for x in e.elts:
                    v = self.value(x.value if isinstance(x, ast.Starred) else x)
                    if isinstance(x, ast.Starred) and not isinstance(v, ListValue):
                        return at(ast.List([self.expr(y) for y in e.elts], ast.Load()), e)
                    items += v.items if isinstance(x, ast.Starred) else [v]
                return ListValue(items)
            return ListValue([self.value(x) for x in e.elts])
        if isinstance(e, ast.Attribute):
            if isinstance(e.value, ast.Name) and e.value.id == self.me and e.attr in self.statics:
                return self.named(self.statics[e.attr], e)
            base = self.value(e.value)
            if isinstance(base, Space):
                if e.attr not in base.attrs:
                    raise FrontendError(f"`{self.t.text(e)}` isn't assigned in `__init__`", e)
                return self.named(base.attrs[e.attr], e)
            if isinstance(base, (Modules, ListValue)):
                raise FrontendError(f"`{self.t.text(e)}` isn't supported yet", e)
            return at(ast.Attribute(base, e.attr, e.ctx), e)
        if isinstance(e, ast.Subscript):
            base = self.value(e.value)
            if isinstance(base, (Modules, ListValue)):
                if isinstance(e.slice, ast.Slice):
                    parts = [
                        None if x is None else number_of(self.expr(x))
                        for x in (e.slice.lower, e.slice.upper, e.slice.step)
                    ]
                    given = [e.slice.lower, e.slice.upper, e.slice.step]
                    if any(p is None and x is not None for p, x in zip(parts, given)):
                        raise FrontendError(f"which items `{self.t.text(e)}` has isn't known", e)
                    return type(base)(base.items[slice(*parts)])
                i = number_of(self.expr(e.slice))
                if type(i) is not int:
                    raise FrontendError(f"which item `{self.t.text(e)}` is isn't known", e)
                if not -len(base.items) <= i < len(base.items):
                    raise FrontendError(
                        f"`{self.t.text(e)}` is out of range: `{self.t.text(e.value)}` has "
                        f"{len(base.items)} items here",
                        e,
                    )
                return self.named(base.items[i], e)
            return at(ast.Subscript(base, self.expr(e.slice), e.ctx), e)
        if isinstance(e, ast.Call):
            return self.call(e)
        if isinstance(e, ast.IfExp):
            test = self.expr(e.test)
            if isinstance(test, ast.Constant):
                return self.value(e.body if truth(test) else e.orelse)
            with_ = [self.unsure(x) for x in (e.body, e.orelse)]
            return at(ast.IfExp(test, *with_), e)
        if isinstance(e, ast.BoolOp):
            stop = isinstance(e.op, ast.Or)
            values: list[ast.expr] = []
            for x in e.values:
                v = self.unsure(x) if values else self.expr(x)
                if isinstance(v, ast.Constant):
                    if truth(v) is stop:
                        return v if not values else at(ast.BoolOp(e.op, [*values, v]), e)
                    if x is not e.values[-1]:
                        continue
                values.append(v)
            return values[0] if len(values) == 1 else at(ast.BoolOp(e.op, values), e)
        if isinstance(e, (ast.Lambda, ast.ListComp, ast.SetComp, ast.DictComp, ast.GeneratorExp)):
            return self.scoped(e)
        if isinstance(e, ast.Constant):
            return e
        if isinstance(e, ast.NamedExpr):
            self.forget(e.target.id)
            return at(ast.NamedExpr(e.target, self.expr(e.value)), e)
        e = copy.copy(e)
        for k, v in ast.iter_fields(e):
            if isinstance(v, ast.expr):
                setattr(e, k, self.expr(v))
            elif isinstance(v, list) and any(isinstance(x, ast.expr) for x in v):
                setattr(e, k, [self.expr(x) if isinstance(x, ast.expr) else x for x in v])
        return fold(e)

    def named(self, v: Any, e: ast.AST) -> Any:
        """A value that's known, where e is."""
        if not isinstance(v, ast.expr):
            return v
        new = at(copy.copy(v), e)
        if isinstance(v, ast.Attribute):
            new.value = at(ast.Name(self.me, ast.Load()), e)
            new.module = True
        return new

    def unsure(self, e: ast.expr) -> ast.expr:
        """An expression that may not be evaluated."""
        self.maybe += 1
        try:
            return self.expr(e)
        finally:
            self.maybe -= 1

    def scoped(self, e: ast.expr) -> Any:
        """A comprehension or lambda, whose variables are its own."""
        if isinstance(e, ast.ListComp) and len(e.generators) == 1 and not e.generators[0].ifs:
            over = self.over(e.generators[0].iter)
            if over is not None:
                items, saved = [], dict(self.env)
                for x in over:
                    named: dict[str, Any] = {}
                    self.bind(e.generators[0].target, x, named, e)
                    self.env.update(named)
                    items.append(self.expr(e.elt))
                self.env = saved
                return ListValue(items)
        own = {
            n.id if isinstance(n, ast.Name) else n.arg
            for n in ast.walk(e)
            if isinstance(n, ast.arg) or (isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store))
        }
        saved = self.env
        self.env = {n: v for n, v in saved.items() if n not in own}
        self.maybe += 1
        try:
            e = copy.copy(e)
            if not isinstance(e, ast.Lambda):
                e.generators = [copy.copy(g) for g in e.generators]
                for g in e.generators:
                    g.iter, g.ifs = self.expr(g.iter), [self.expr(x) for x in g.ifs]
            for k in ("body", "elt", "key", "value"):
                if isinstance(getattr(e, k, None), ast.expr):
                    setattr(e, k, self.expr(getattr(e, k)))
        finally:
            self.env = saved
            self.maybe -= 1
        return e

    def call(self, e: ast.Call) -> Any:
        f = e.func
        if isinstance(f, ast.Name) and f.id not in self.env and len(e.args) == 1:
            if f.id == "len" and not e.keywords:
                v = self.value(e.args[0])
                if isinstance(v, (Modules, ListValue)):
                    return at(ast.Constant(len(v.items)), e)
        if isinstance(f, ast.Attribute) and isinstance(f.value, ast.Name):
            if isinstance(self.env.get(f.value.id), ListValue):
                items = self.env[f.value.id].items
                if f.attr != "pop" or e.keywords or len(e.args) > 1:
                    raise FrontendError(f"`{self.t.text(e)}` isn't supported yet", e)
                if self.maybe:
                    raise FrontendError(f"whether `{self.t.text(e)}` runs isn't known", e)
                i = number_of(self.expr(e.args[0])) if e.args else -1
                if type(i) is not int or not -len(items) <= i < len(items):
                    raise FrontendError(
                        f"`{self.t.text(e)}` fails: `{f.value.id}` has {len(items)} items here", e
                    )
                if i not in (-1, len(items) - 1):
                    # the others are renamed, so they can't be assigned again
                    raise FrontendError("only the last item can be popped yet", e)
                return at(copy.copy(items.pop()), e)
        e = copy.copy(e)
        e.func = self.expr(f)
        e.args = [self.expr(x) for x in e.args]
        e.keywords = [at(ast.keyword(k.arg, self.expr(k.value)), k) for k in e.keywords]
        return fold(e)


def known_as(v: Any) -> Any:
    if isinstance(v, (ListValue, Modules)):
        return [known_as(x) for x in v.items]
    return ast.dump(v) if isinstance(v, ast.AST) else id(v)


def changes(stmts: list[ast.stmt], name: str) -> bool:
    """Whether statements call a method that changes the list name."""
    return any(
        isinstance(n, ast.Call)
        and isinstance(n.func, ast.Attribute)
        and n.func.attr in CHANGING
        and isinstance(n.func.value, ast.Name)
        and n.func.value.id == name
        for s in stmts
        for n in ast.walk(s)
    )
