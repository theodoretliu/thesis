"""Statements of `try`, rewritten into ones that the translator has.

    try:                                       if <not known>:
        y = f(x)                                   y = f(x)
    except KeyError:            is             else:
        y = x                                      y = x

A handler that raises again leaves nothing to check after it, so then it's what's in the
`try`, one statement after another, and so it is where nothing after it can tell whether
it was stopped. A `finally` comes after, and before each `return`.

What a `try` was stopped in the middle of isn't known. So one is left as it is, with why,
if its handler, or what follows it, reads a name that may have some value from halfway.
So is one with a handler that may catch what a wrong shape raises.
"""

from __future__ import annotations

import ast
import copy
from collections import Counter
from collections.abc import Iterator

from .signatures import last_name as last

# exceptions that none of the mistakes that are found here raises
UNRELATED = {"KeyboardInterrupt", "SystemExit", "GeneratorExit", "StopIteration", "EOFError"}
UNRELATED |= {"ImportError", "ModuleNotFoundError", "PackageNotFoundError", "OSError", "IOError"}
UNRELATED |= {"FileNotFoundError", "FileExistsError", "PermissionError", "TimeoutError"}
UNRELATED |= {"ConnectionError", "JSONDecodeError", "UnicodeDecodeError", "KeyError"}
UNRELATED |= {"ZeroDivisionError", "OverflowError", "MemoryError", "OutOfMemoryError"}
UNRELATED |= {"CalledProcessError", "Empty", "Full"}
SCOPES = (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef, ast.Lambda)
LOOPS = (ast.For, ast.AsyncFor, ast.While)
LEAVES = (ast.Return, ast.Raise)  # so that nothing after it runs
GROWS = {"append", "extend", "insert", "pop", "remove", "clear", "update", "add", "setdefault"}


def caught(h: ast.ExceptHandler) -> set[str]:
    """The names of the exceptions that a handler is for."""
    if h.type is None:
        return {"BaseException"}
    types = h.type.elts if isinstance(h.type, ast.Tuple) else [h.type]
    return {last(t) or "?" for t in types}


def reraises(h: ast.ExceptHandler) -> bool:
    """Whether a handler always ends with an exception."""
    return isinstance(h.body[-1], ast.Raise) and not any(True for _ in leaving(h.body))


def inside(stmts: list[ast.stmt]) -> Iterator[tuple[ast.AST, int]]:
    """What's in some statements, and in how many loops, without what's in the
    functions and classes that they define."""
    todo: list[tuple[ast.AST, int]] = [(s, 0) for s in stmts]
    while todo:
        n, loops = todo.pop()
        yield n, loops
        if not isinstance(n, SCOPES):
            within = loops + isinstance(n, (*LOOPS, ast.comprehension))
            todo += [(c, within) for c in ast.iter_child_nodes(n)]


def leaving(stmts: list[ast.stmt]) -> Iterator[ast.stmt]:
    """The statements that leave them for some place other than their end."""
    for n, loops in inside(stmts):
        if isinstance(n, ast.Return) or isinstance(n, (ast.Break, ast.Continue)) and not loops:
            yield n


def values(stmts: list[ast.stmt]) -> Counter:
    """How many values each name may get in some statements. In a loop that's 2."""
    out: Counter = Counter()
    for n, loops in inside(stmts):
        name = None
        if isinstance(n, ast.Name) and not isinstance(n.ctx, ast.Load):
            name = n.id
        elif isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
            name = n.name
        elif isinstance(n, ast.Call) and isinstance(n.func, ast.Attribute):
            of = n.func.value
            name = of.id if n.func.attr in GROWS and isinstance(of, ast.Name) else None
        elif isinstance(n, ast.Subscript) and not isinstance(n.ctx, ast.Load):
            name = n.value.id if isinstance(n.value, ast.Name) else None
        if name is not None:
            out[name] += 2 if loops else 1
    return out


def reads(nodes: list[ast.AST]) -> Counter:
    return Counter(
        n.id
        for s in nodes
        for n in ast.walk(s)
        if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Load)
    )


def only_says(s: ast.stmt) -> bool:
    """Whether a statement does nothing to arrays: print(f"stopped at {step}")."""
    if isinstance(s, ast.Pass):
        return True
    if not isinstance(s, ast.Expr):
        return False
    if isinstance(s.value, ast.Constant):
        return True
    said = (ast.Constant, ast.Name, ast.JoinedStr, ast.FormattedValue)
    if not isinstance(s.value, ast.Call):
        return False
    f, args = s.value.func, [*s.value.args, *(k.value for k in s.value.keywords)]
    base = last(f.value) if isinstance(f, ast.Attribute) else None
    says = isinstance(f, ast.Name) and f.id == "print" or base in ("logger", "logging", "log")
    parts = [n for a in args for n in ast.walk(a) if isinstance(n, ast.expr)]
    return says and all(isinstance(n, said) for n in parts)


class Tries:
    def __init__(self) -> None:
        self.returned = 0  # how many results were given a name

    def scope(self, node: ast.AST) -> None:
        """Rewrites those of a module or a function, and of what's in it."""
        for n in ast.walk(node):
            if isinstance(n, SCOPES) and n is not node and hasattr(n, "name"):
                if not hasattr(n, "tried"):
                    n.tried = True
                    self.scope(n)
        self.blocks(node, node)

    def blocks(self, n: ast.AST, scope: ast.AST) -> None:
        for field in ("body", "orelse", "finalbody", "handlers"):
            stmts = getattr(n, field, None)
            if not isinstance(stmts, list):
                continue
            out: list = []
            for s in stmts:
                if isinstance(s, SCOPES):
                    out.append(s)
                    continue
                self.blocks(s, scope)
                out += self.plain(s, scope) if isinstance(s, ast.Try) else [s]
            setattr(n, field, out)

    def plain(self, s: ast.Try, scope: ast.AST) -> list[ast.stmt]:
        why = self.why_not(s, scope)
        if why is not None:
            s.why = why
            return [s]
        for block in (s.body, s.orelse, *(h.body for h in s.handlers)):
            if s.finalbody:
                block[:] = self.before_leaving(block, s.finalbody)
        all_of_it = [*s.body, *s.orelse]
        handled = self.handled(s)
        if any(True for _ in leaving(all_of_it)) or any(handled) or self.told(s, scope):
            for h in reversed(handled):
                all_of_it = [self.either(s, all_of_it, h or [ast.copy_location(ast.Pass(), s)])]
        return [*all_of_it, *s.finalbody]

    def handled(self, s: ast.Try) -> list[list[ast.stmt]]:
        """What the handlers do, of those that do more than raise again."""
        all_of_them = [(h, [x for x in h.body if not only_says(x)]) for h in s.handlers]
        return [body for h, body in all_of_them if not reraises(h) or len(body) > 1]

    def told(self, s: ast.Try, scope: ast.AST) -> bool:
        """Whether something after it may read what it sets."""
        return bool(values(s.body).keys() & self.elsewhere(s, scope).keys())

    def elsewhere(self, s: ast.Try, scope: ast.AST) -> Counter:
        """The names that are read outside of what's in it, by its handlers too."""
        said = [x for h in s.handlers for x in h.body if only_says(x) or isinstance(x, ast.Raise)]
        out = reads([scope])
        out.subtract(reads([*s.body, *s.orelse, *said]))
        return +out

    def why_not(self, s: ast.Try, scope: ast.AST) -> str | None:
        """Why one can't be rewritten."""
        if any(isinstance(n, (ast.Import, ast.ImportFrom)) for n, _ in inside(s.body)):
            return "one with an import"
        for h in s.handlers:
            if not reraises(h) and not caught(h) <= UNRELATED:
                of = "" if h.type is None else f" {ast.unparse(h.type)}"
                return f"`except{of}` may catch what a wrong shape raises, so it"
        handled = self.handled(s)
        got = values(s.body)
        names = {h.name for h in s.handlers if h.name}
        does = [x for h in handled for x in h if not isinstance(x, ast.Raise)]
        seen = reads(does).keys() & (got.keys() | names)
        # it runs whatever happened, so also in the middle of a handler
        others = values([*s.body, *s.orelse, *(x for h in s.handlers for x in h.body)])
        seen |= reads([x for x in s.finalbody if not only_says(x)]).keys() & others.keys()
        if not seen and any(not h or not isinstance(h[-1], LEAVES) for h in handled):
            seen = {x for x, n in got.items() if n > 1} & self.elsewhere(s, scope).keys()
        if seen:
            return f"`{min(seen)}` may have a value from the middle of it, so it"
        return None

    def either(self, s: ast.Try, one: list[ast.stmt], other: list[ast.stmt]) -> ast.If:
        test = ast.copy_location(ast.Compare(ast.Constant("a"), [ast.Eq()], [ast.Constant("b")]), s)
        new = ast.fix_missing_locations(ast.copy_location(ast.If(test, one, other), s))
        test.stopped = True
        new.shown = "try: ..."
        return new

    def before_leaving(
        self, stmts: list[ast.stmt], last_: list[ast.stmt], loops: int = 0
    ) -> list[ast.stmt]:
        """Statements with others before each that leaves them."""
        out: list[ast.stmt] = []
        for s in stmts:
            if isinstance(s, ast.Return):
                if s.value is not None and not isinstance(s.value, (ast.Name, ast.Constant)):
                    self.returned += 1
                    name = f"returned_{self.returned}_"
                    given = ast.Assign([ast.Name(name, ast.Store())], s.value)
                    given.shown = ast.unparse(s)
                    out.append(ast.fix_missing_locations(ast.copy_location(given, s)))
                    s.value = ast.copy_location(ast.Name(name, ast.Load()), s.value)
                out += copy.deepcopy(last_)
            elif isinstance(s, (ast.Break, ast.Continue)) and not loops:
                out += copy.deepcopy(last_)
            elif not isinstance(s, SCOPES):
                within = loops + isinstance(s, LOOPS)
                for field in ("body", "orelse"):
                    if isinstance(getattr(s, field, None), list):
                        setattr(s, field, self.before_leaving(getattr(s, field), last_, within))
            out.append(s)
        return out


def without_tries(tree: ast.Module) -> None:
    if any(isinstance(n, ast.Try) for n in ast.walk(tree)):
        Tries().scope(tree)
