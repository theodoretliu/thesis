"""Scripts that run a function, and take arguments.

    def main():
        parser = argparse.ArgumentParser()
        parser.add_argument("--dim", type=int, default=64)
        args = parser.parse_args()
        net = Net(args.dim)

    if __name__ == "__main__":
        main()

A function that the top level only calls once, as its last statement, is read as
the code of the top level, so it's checked as leniently (see toplevel.py).

What a script's arguments are isn't known, and with some it's bound to fail: a
number of heads that doesn't divide the width. So it's checked as it runs when none
are given: args.dim is the argument's default. But both branches of an `if` on a
flag are checked.
"""

from __future__ import annotations

import ast
import copy
from collections.abc import Callable
from dataclasses import dataclass, field

from . import toplevel

Qualname = Callable[[ast.expr], "str | None"]


# ---- main() ----


def main_inlined(tree: ast.Module) -> tuple[ast.Module, set[str]]:
    """The program with the body of `main` in place of `main()`, if that's the last
    statement of the top level and nothing else uses `main`. And the names that are its own."""
    body, inside = tree.body, None
    last = body[-1] if body else None
    if isinstance(last, ast.If) and toplevel.is_main(last.test) and not last.orelse:
        inside, last = last, last.body[-1]
    if not (isinstance(last, ast.Expr) and isinstance(last.value, ast.Call)):
        return tree, set()
    call = last.value
    if not isinstance(call.func, ast.Name) or toplevel.dynamic(tree):
        return tree, set()
    name = call.func.id
    defs = [s for s in body if isinstance(s, ast.FunctionDef) and s.name == name]
    uses = [n for n in ast.walk(tree) if isinstance(n, ast.Name) and n.id == name]
    if len(defs) != 1 or len(uses) != 1 or defs[0].decorator_list:
        return tree, set()
    fn = defs[0]
    given = arguments_of(fn, call)
    if given is None or not plain(fn):
        return tree, set()
    # what the function assigns are its own names, so they can't be ones that the
    # rest of the file's code reads
    own = {x for s in fn.body for x in toplevel.stored(s)}
    if own & {s.name for s in body if isinstance(s, toplevel.DEFINITIONS[2:])}:
        return tree, set()
    start = []
    for p, value in given.items():
        if not (isinstance(value, ast.Name) and value.id == p):
            start.append(ast.copy_location(ast.Assign([ast.Name(p, ast.Store())], value), last))
            ast.copy_location(start[-1].targets[0], last)
    code = start + [copy.deepcopy(s) for s in fn.body]
    new = copy.copy(tree)
    new.body = [s for s in body if s is not fn]
    if inside is None:
        new.body = new.body[:-1] + code
    else:
        block = copy.copy(inside)
        block.body = inside.body[:-1] + code
        new.body = new.body[:-1] + [block]
    return new, own | given.keys()


def arguments_of(fn: ast.FunctionDef, call: ast.Call) -> dict[str, ast.expr] | None:
    """What a call gives each parameter, if it's that simple."""
    a = fn.args
    if a.vararg or a.kwarg or a.kwonlyargs or a.posonlyargs:
        return None
    params = [p.arg for p in a.args]
    if any(isinstance(x, ast.Starred) for x in call.args) or len(call.args) > len(params):
        return None
    out = dict(zip(params, call.args))
    for k in call.keywords:
        if k.arg not in params or k.arg in out:
            return None
        out[k.arg] = k.value
    defaults = dict(zip(params[len(params) - len(a.defaults) :], a.defaults))
    for p in params:
        if p not in out:
            if p not in defaults:
                return None
            out[p] = defaults[p]
    if any(p.annotation is not None for p in a.args):
        return None  # it's checked for any arguments of these types
    # each is evaluated before any is assigned
    if any(toplevel.names(v) & out.keys() - {p} for p, v in out.items()):
        return None
    return out


def plain(fn: ast.FunctionDef) -> bool:
    """Whether a function's body means the same outside of it: it doesn't return
    early, and it isn't a generator."""
    for i, s in enumerate(fn.body):
        for n in ast.walk(s):
            if isinstance(n, (ast.Yield, ast.YieldFrom, ast.Await, ast.Global, ast.Nonlocal)):
                return False
            if isinstance(n, ast.Return) and not (n is s and i == len(fn.body) - 1):
                return False
    end = fn.body[-1]
    return not isinstance(end, ast.Return) or (end.value is None and len(fn.body) > 1)


# ---- argparse ----


@dataclass
class Parser:
    """An argparse.ArgumentParser: each argument's default, or UNKNOWN if it has
    none, it's None, or it can't be read."""

    defaults: dict[str, object] = field(default_factory=dict)
    flags: set[str] = field(default_factory=set)
    # whether these are all of its arguments
    complete: bool = True

    def unclear(self) -> None:
        self.defaults.update(dict.fromkeys(self.defaults, UNKNOWN))
        self.complete = False


@dataclass
class Namespace:
    parser: Parser


UNKNOWN = None
TYPES: dict[str | None, Callable] = {"int": int, "float": float, "str": str, None: str}


class Reader:
    """What straight-line code does with parsers."""

    def __init__(self, tree: ast.Module, qualname: Qualname, known: dict[str, object]):
        self.qualname, self.known = qualname, known
        self.functions = {s.name: s for s in tree.body if isinstance(s, ast.FunctionDef)}
        self.found: dict[str, Parser | Namespace] = {}
        self.handled: list[ast.stmt] = []
        self.depth = 0

    def read(self, stmts: list[ast.stmt]) -> Parser | Namespace | None:
        """Follow the statements, and give what they return."""
        for s in stmts:
            if isinstance(s, ast.Return):
                return None if s.value is None else self.value(s.value)
            target = s.targets[0] if isinstance(s, ast.Assign) and len(s.targets) == 1 else None
            if isinstance(target, ast.Tuple) and target.elts and self.known_args(s.value):
                target = target.elts[0]  # args, rest = parser.parse_known_args()
            if isinstance(target, ast.Name):
                x = self.value(s.value)
                if x is not None:
                    self.found[target.id] = x
                    self.handled.append(s)
                    continue
            if isinstance(s, ast.Expr) and self.method(s.value):
                self.handled.append(s)
                continue
            for n in toplevel.stored(s) | self.changed(s):
                x = self.found.pop(n, None)
                if isinstance(x, Parser):
                    x.unclear()
        return None

    def changed(self, s: ast.stmt) -> set[str]:
        """The parsers that s may do something else with."""
        return {
            n for n in toplevel.names(s) if isinstance(self.found.get(n), Parser)
        } - self.only_reads(s)

    def only_reads(self, s: ast.stmt) -> set[str]:
        ok = {"print_help", "print_usage", "format_help"}
        if isinstance(s, ast.Expr) and isinstance(s.value, ast.Call):
            f = s.value.func
            if isinstance(f, ast.Attribute) and f.attr in ok and isinstance(f.value, ast.Name):
                return {f.value.id}
        return set()

    def known_args(self, e: ast.expr) -> bool:
        return (
            isinstance(e, ast.Call)
            and isinstance(e.func, ast.Attribute)
            and e.func.attr == "parse_known_args"
        )

    def value(self, e: ast.expr) -> Parser | Namespace | None:
        """The parser or the arguments that e is, if it's either."""
        if isinstance(e, ast.Name):
            return self.found.get(e.id)
        if not isinstance(e, ast.Call):
            return None
        f = e.func
        if self.qualname(f) == "argparse.ArgumentParser":
            return None if any(k.arg in (None, "parents") for k in e.keywords) else Parser()
        if isinstance(f, ast.Name) and f.id in self.functions and self.depth < 3:
            # args = parse_args()
            fn = self.functions[f.id]
            if e.args or e.keywords or fn.decorator_list or not self.simple(fn):
                return None
            found, self.found, self.depth = self.found, {}, self.depth + 1
            handled, self.handled = self.handled, []
            try:
                return self.read(fn.body)
            finally:
                self.found, self.handled, self.depth = found, handled, self.depth - 1
        if not isinstance(f, ast.Attribute):
            return None
        on = self.value(f.value)
        if not isinstance(on, Parser):
            return None
        if f.attr in ("parse_args", "parse_known_args"):
            # an empty list is as good as none
            given = [*e.args, *(k.value for k in e.keywords)]
            if any(ast.unparse(x) not in ("[]", "None", "sys.argv[1:]") for x in given):
                return None
            return Namespace(copy.deepcopy(on))
        if f.attr in ("add_argument_group", "add_mutually_exclusive_group"):
            return on
        return None

    def simple(self, fn: ast.FunctionDef) -> bool:
        """Whether a function returns only at its end, if it does."""
        returns = [n for s in fn.body for n in ast.walk(s) if isinstance(n, ast.Return)]
        return len(returns) == 1 and returns[0] is fn.body[-1]

    def method(self, e: ast.expr) -> bool:
        """Whether e is parser.add_argument(...) or the like, which is then noted."""
        if not (isinstance(e, ast.Call) and isinstance(e.func, ast.Attribute)):
            return False
        on = self.value(e.func.value)
        if not isinstance(on, Parser):
            return False
        if e.func.attr == "set_defaults":
            for k in e.keywords:
                if k.arg is None:
                    on.unclear()
                    continue
                x = toplevel.value(k.value, self.known)
                on.defaults[k.arg] = UNKNOWN if x is None else x
                on.flags.discard(k.arg)
            return True
        if e.func.attr != "add_argument":
            return False
        self.argument(on, e)
        return True

    def argument(self, on: Parser, e: ast.Call) -> None:
        options = {k.arg: k.value for k in e.keywords}
        names = [a.value for a in e.args if isinstance(a, ast.Constant)]
        if None in options or len(names) != len(e.args) or not all(type(n) is str for n in names):
            # it may be any of them
            on.unclear()
            return
        dest = options.get("dest")
        if isinstance(dest, ast.Constant):
            name = dest.value
        else:
            long = [n for n in names if n.startswith("--")] or names
            if not long or dest is not None:
                on.unclear()
                return
            name = long[0].lstrip("-").replace("-", "_")
        again = name in on.defaults
        on.flags.discard(name)
        on.defaults[name] = UNKNOWN
        if again:
            return  # the first one's default is used
        action = options.get("action")
        if isinstance(action, ast.Constant) and action.value in ("store_true", "store_false"):
            if "default" not in options:
                on.defaults[name] = action.value == "store_false"
                on.flags.add(name)
            return
        if "default" not in options:
            return
        default = toplevel.value(options["default"], self.known)
        if isinstance(default, bool) and action is None:
            on.flags.add(name)
        if type(default) is str:
            # only a string is converted
            to = options.get("type")
            convert = TYPES.get(to.id if isinstance(to, ast.Name) else "" if to else None)
            try:
                default = None if convert is None else convert(default)
            except ValueError:
                default = None
        if default is not None:
            on.defaults[name] = default


def resolved(
    tree: ast.Module, qualname: Qualname, known: dict[str, object], local: set[str]
) -> tuple[ast.Module, int | None, list[ast.Attribute]]:
    """The program with each argument's default in place of args.name, where args is
    given once, at the top level. And the line that it's given on, if it is, and
    where it reads arguments that there aren't. local are the names that only the
    code of the top level sees."""
    if toplevel.dynamic_names(tree):
        return tree, None, []
    stmts: list[ast.stmt] = []
    for s in tree.body:
        if isinstance(s, ast.If) and toplevel.is_main(s.test):
            stmts += s.body
        elif not isinstance(s, toplevel.DEFINITIONS):
            stmts.append(s)
    reader = Reader(tree, qualname, known)
    reader.read(stmts)
    args = {n: x.parser for n, x in reader.found.items() if isinstance(x, Namespace)}
    times: dict[str, int] = {}
    for s in stmts:
        for n in ast.walk(s):
            if isinstance(n, ast.Name) and not toplevel.is_load(n):
                times[n.id] = times.get(n.id, 0) + 1
    # args.name = ..., on anything but self
    changed = {
        n.attr
        for n in ast.walk(tree)
        if isinstance(n, ast.Attribute)
        and not isinstance(n.ctx, ast.Load)
        and not (isinstance(n.value, ast.Name) and n.value.id == "self")
    }
    values = {
        a: {k: v for k, v in p.defaults.items() if k not in changed}
        for a, p in args.items()
        if times.get(a) == 1
    }
    if not reader.handled:
        return tree, None, []
    flags = {a: args[a].flags for a in values}
    new = copy.copy(tree)
    handled = {id(s) for s in reader.handled}
    whole = {a for a in values if args[a].complete}
    replace = Replace(values, flags)
    new.body = []
    for s in tree.body:
        if isinstance(s, ast.If) and toplevel.is_main(s.test):
            s = copy.copy(s)
            s.body = [quiet(x) if id(x) in handled else x for x in s.body]
        elif id(s) in handled:
            s = quiet(s)
        own = local if isinstance(s, toplevel.DEFINITIONS) else set()
        new.body.append(replace.without(own).visit(copy.deepcopy(s)))
    lines = [s.lineno for s in reader.handled if isinstance(s, ast.Assign)]
    used = any(v is not UNKNOWN for known in values.values() for v in known.values())
    missing = [
        n
        for n in replace.other
        if n.value.id in whole and n.attr not in changed and not n.attr.startswith("_")
    ]
    for n in missing:
        n.missing = f"`{n.value.id}` has no argument `{n.attr}`"
    return new, max(lines) if used else None, missing


def quiet(s: ast.stmt) -> ast.stmt:
    """A statement that's understood, so that no note says it's skipped."""
    s = copy.copy(s)
    s.understood = True
    return s


class Replace(ast.NodeTransformer):
    def __init__(self, values: dict[str, dict[str, object]], flags: dict[str, set[str]]):
        self.values, self.flags = values, flags
        self.other: list[ast.Attribute] = []  # args.name, where there's no such argument

    def without(self, own: set[str]) -> Replace:
        new = Replace({a: v for a, v in self.values.items() if a not in own}, self.flags)
        new.other = self.other
        return new

    def visit_Try(self, n: ast.Try) -> ast.AST:
        n_other = len(self.other)
        n = self.generic_visit(n)
        del self.other[n_other:]  # it may be there to catch that
        return n

    def visit_Attribute(self, n: ast.Attribute) -> ast.AST:
        if isinstance(n.value, ast.Name) and isinstance(n.ctx, ast.Load):
            known = self.values.get(n.value.id, {})
            if n.attr in known and known[n.attr] is UNKNOWN:
                n.flag = ast.unparse(n)
            elif n.attr not in known and n.value.id in self.values:
                self.other.append(n)
            elif n.attr in known:
                new = ast.copy_location(ast.Constant(known[n.attr]), n)
                if n.attr in self.flags[n.value.id]:
                    new.flag = ast.unparse(n)
                return new
        return self.generic_visit(n)

    def visit_Compare(self, n: ast.Compare) -> ast.AST:
        n = self.generic_visit(n)
        if hasattr(n.left, "flag") and isinstance(n.left, ast.Attribute):
            if ast.unparse(n).endswith(("is None", "is not None")) and len(n.ops) == 1:
                n.flag = ast.unparse(n)
        return n

    def visit_FunctionDef(self, n: ast.FunctionDef) -> ast.AST:
        a = n.args
        params = [*a.posonlyargs, *a.args, *a.kwonlyargs, a.vararg, a.kwarg]
        own = {x for s in n.body for x in toplevel.stored(s)} | {p.arg for p in params if p}
        inner = self.without(own)
        n.body = [inner.visit(s) for s in n.body]
        a.defaults = [self.visit(d) for d in a.defaults]
        a.kw_defaults = [d and self.visit(d) for d in a.kw_defaults]
        return n

    def visit_ClassDef(self, n: ast.ClassDef) -> ast.AST:
        own = {
            x for s in n.body if not isinstance(s, toplevel.DEFINITIONS) for x in toplevel.stored(s)
        }
        inner = self.without(own)
        n.body = [(self if isinstance(s, ast.FunctionDef) else inner).visit(s) for s in n.body]
        return n
