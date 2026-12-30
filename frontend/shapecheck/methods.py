"""Calls to a module's methods that say no shapes, like most networks' forward.

    class Net(nn.Module):
        def forward(self, x):
            return self.out(torch.flatten(self.conv(x), 1))

    Net()(images)

As for a function without annotations (see calls.py), a call shows what the method takes.
So its body is translated where it's called, before the statement that has the call, with
the network that it's called on as its self. What the network's layers take is known from
its constructor there.
"""

from __future__ import annotations

import ast
import copy
from typing import Any

from . import calls, gather, ir, toplevel, training
from .ir import Json
from .signatures import FrontendError, last_name

MAX_DEPTH = 8
MAX_STATEMENTS = 3000  # that all calls in a file together may add


class InMode(ast.NodeTransformer):
    """self.training isn't known: both of what it selects are checked."""

    def __init__(self, own: str):
        self.own = own

    def visit_Attribute(self, n: ast.Attribute) -> ast.AST:
        if n.attr == "training" and isinstance(n.value, ast.Name) and n.value.id == self.own:
            new = ast.copy_location(ast.Constant(True), n)
            new.flag = "self.training"
            return new
        return self.generic_visit(n)


class Methods:
    """The part of the translator that follows them."""

    def start_methods(self) -> None:
        self.open_methods: dict[str, ast.FunctionDef] = {}  # those without annotations
        self.within: list[str] = []  # those being followed
        self.added = 0
        self.sites = 0
        # the calls that this statement has, and what they give
        self.gave: list[tuple[list, tuple, Json]] = []

    def follow_method(self, key: str, inst: Any, args: list, keywords: dict, e: ast.AST) -> Json:
        """What a call gives, once the method's body is in self.before. It may be a
        function's, if inst is None."""
        fn = self.open_methods.get(key)
        why = None if fn is None else self.not_followed(key, fn)
        if fn is None or why:
            why = f": {why}" if why else ""
            message = f"`{key}` has no annotations, so calls to it can't be checked{why}"
            raise FrontendError(message, e)
        if inst is not None and f"{inst.cls.name}.__init__" in self.broken:
            raise FrontendError(f"what `{inst.cls.name}.__init__` makes isn't known", e)
        if inst is not None:
            self.ran.add(inst.cls.name)
        call = (id(e), key, repr([a if isinstance(a, tuple) else id(a) for a in args]))
        for before, same, result in self.gave:
            if before is self.before and same == call:
                return result  # an argument that's looked at again
        names = calls.results(fn)
        plain = calls.without_returns(fn, names)
        if isinstance(plain, str):
            raise FrontendError(f"`{key}` can't be followed: {plain}", e)
        self.sites += 1
        mark = f"@@{key.replace('.', '_')}:{e.lineno}.{self.sites}"
        own = None if inst is None else fn.args.args[0].arg
        changed = {x for s in fn.body for x in toplevel.stored(s)}
        if own in changed:
            raise FrontendError(f"`{key}` assigns `{own}`", e)
        first, values = self.given_to(key, fn, args, keywords, mark, changed, e)
        inside = {p.arg for p in calls.params_of(fn)} | changed | set(names)
        if self.skipped is None:
            # what's a global in it may not be one here
            body = ast.Module(fn.body, [])
            clash = {n.id for n in ast.walk(body) if isinstance(n, ast.Name)} - inside
            clash &= self.locals.keys() | self.module_locals.keys() | self.config_locals.keys()
            if clash:
                raise FrontendError(f"`{min(clash)}` in `{key}` isn't the one here", e)
        marked = calls.Marked(inside, mark, values)
        stmts = [marked.visit(copy.deepcopy(s)) for s in plain]
        body = calls.Decided().visit(ast.Module(stmts, []))
        stmts = body.body
        if own is not None:  # after what's decided, which self.training isn't
            stmts = InMode(own + mark).visit(body).body
        parts = [ast.copy_location(ast.Name(x + mark, ast.Load()), e) for x in names]
        for p in parts:  # so that they're read
            stmts.append(ast.copy_location(ast.Expr(p), e))
            stmts[-1].result = True
        self.added += sum(isinstance(n, ast.stmt) for s in stmts for n in ast.walk(s))
        outer, n, statement = self.before, len(self.before), self.statement
        self.masks = {}
        if own is not None:
            self.module_locals[own + mark] = inst
        self.know(ast.FunctionDef("forward", fn.args, stmts, [], None))
        self.within.append(key)
        out: list[Json] = []
        try:
            ends = self.statements([*first, *stmts], out)
            if ends:
                raise FrontendError(f"`{key}` always raises an error here", e)
            for p in parts:
                if p.id in self.unknown:
                    raise FrontendError(f"what `{key}` gives isn't known", e)
            self.before = outer
            outer += out
            terms = [self.term(p) for p in parts]
        except BaseException:
            del outer[n:]
            raise
        finally:
            self.before, self.statement, self.masks = outer, statement, {}
            self.within.pop()
        result = terms[0] if names == ["the result"] else ir.Tuple(terms)
        self.gave = [g for g in self.gave if g[0] is outer] + [(outer, call, result)]
        cls, dot, name = key.rpartition(".")
        self.followed.functions[f"{self.specialised.get(cls, cls)}{dot}{name}"] = fn
        return result

    def not_followed(self, key: str, fn: ast.FunctionDef) -> str | None:
        if self.before is None or self.in_init:
            return "it's in a part of an expression that may not run"
        if key in self.within or len(self.within) >= MAX_DEPTH:
            return "it calls itself"
        if self.added > MAX_STATEMENTS:
            return "there are too many calls to follow"
        if "." in key and not fn.args.args:
            return "it has no `self`"
        return calls.refusal(fn, self.is_transparent)

    def given_to(
        self, key: str, fn: ast.FunctionDef, args: list, keywords: dict, mark: str,
        changed: set[str], e: ast.AST,
    ) -> tuple[list[ast.stmt], dict[str, ast.expr]]:  # fmt: skip
        """Statements that give the parameters what the call does, and those that are
        just another name of something."""
        terms = {}
        exprs: list[ast.expr] = []
        for i, a in enumerate(args):
            if isinstance(a, tuple):  # it's translated already
                name = f"{a[0]} {i}{mark}"
                terms[name] = a[1]
                a = ast.copy_location(ast.Name(name, ast.Load()), e)
            exprs.append(a)
        call = ast.Call(e, exprs, [ast.keyword(k, v) for k, v in keywords.items()])
        method = copy.copy(fn)
        method.args = copy.copy(fn.args)
        if "." in key:
            method.args.args = fn.args.args[1:]
        given = calls.arguments(method, call)
        if given is None:
            raise FrontendError(f"this call doesn't give `{key}` the arguments that it takes", e)
        for name, t in terms.items():
            self.before.append(ir.At(e.lineno, self.text(e), ir.Let(self.assign(name), t)))
        first: list[ast.stmt] = []
        values: dict[str, ast.expr] = {}
        for p, value in given.items():
            if p not in changed and isinstance(value, (ast.Name, ast.Constant)):
                values[p] = value
            elif p not in changed and self.is_only_read(fn, p, value):
                # root([a, f(b)]): the list is written where it's used
                parts = []
                for i, x in enumerate(value.elts):
                    if not isinstance(x, (ast.Name, ast.Constant)):
                        name = ast.copy_location(ast.Name(f"{p}[{i}]{mark}", ast.Store()), x)
                        first.append(ast.copy_location(ast.Assign([name], x), e))
                        first[-1].shown = self.text(e)
                        x = ast.copy_location(ast.Name(name.id, ast.Load()), x)
                    parts.append(x)
                values[p] = ast.copy_location(type(value)(parts, ast.Load()), value)
            else:
                target = ast.copy_location(ast.Name(p + mark, ast.Store()), e)
                first.append(ast.copy_location(ast.Assign([target], value), e))
                first[-1].shown = self.text(e)
        return first, values

    def is_only_read(self, fn: ast.FunctionDef, p: str, value: ast.expr) -> bool:
        """Whether a list that's written out as an argument is never changed: the function
        only gives it to others, like torch.cat, or reads its items."""
        if not isinstance(value, (ast.List, ast.Tuple)) or not value.elts:
            return False
        if any(isinstance(x, ast.Starred) for x in value.elts):
            return False
        uses = [n for s in fn.body for n in ast.walk(s) if isinstance(n, ast.Name) and n.id == p]
        fine = set()
        for n in (n for s in fn.body for n in ast.walk(s)):
            if isinstance(n, ast.Call):
                fine |= {
                    id(a) for a in n.args if self.qualname(n.func) or last_name(n.func) == "len"
                }
            elif isinstance(n, ast.Subscript) and isinstance(n.ctx, ast.Load):
                fine.add(id(n.value))
        return all(id(n) in fine for n in uses)

    def know(self, fn: ast.FunctionDef) -> None:
        """What's known of a function's names before it's translated."""
        from .translate import LIST_FUNCTIONS, appended_names

        self.gone_over = self.gone_over | training.only_gone_over(fn)
        self.empty = self.empty | gather.always_empty(
            fn, lambda e: self.qualname(e) in LIST_FUNCTIONS
        )
        self.growing = self.growing | appended_names(fn.body)
        self.own_names = self.own_names | {x for s in fn.body for x in toplevel.stored(s)}
