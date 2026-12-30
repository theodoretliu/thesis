"""Lists that collect something of each batch, to be joined afterwards.

    outs = []
    for i in range(0, len(x), 32):
        outs.append(net(x[i : i + 32]))
    y = torch.cat(outs)

The last batch may be smaller, and the checker's lists hold arrays of one shape. So for
such a list, what it holds of an item is a shape [mark, *rest]. The mark is 1 if the item
has as many rows as its batch, 2 if it has one row, and else 3. If all are marked 1, together
they have as many rows as the data, and if all are marked 2, as many as there are batches.

That's only so for a list that nothing else is done with: it starts empty, a loop after
that appends to it in one place, and then it's only given to len and torch.cat.
"""

from __future__ import annotations

import ast
import re
from collections.abc import Callable, Iterable, Iterator
from dataclasses import dataclass

from .ir import Json


@dataclass
class Gathered:
    """A list in the loop that fills it, and after it."""

    size: Json  # the rows of the batch, in the loop
    total: Json | None  # the rows of all of them, or None if some may be left out


def mark(f: ast.FunctionDef, joins: Callable[[ast.expr], bool]) -> None:
    """Note on each loop of a function which such lists it fills, as a dict from their
    names to whether every iteration appends to them."""
    for stmts in blocks(f.body):
        for i, s in enumerate(stmts):
            name = empty_list(s)
            if name is None:
                continue
            uses = [j for j, x in enumerate(stmts) if j > i and mentions([x], name)]
            loop = stmts[uses[0]] if uses else None
            if isinstance(loop, (ast.Assign, ast.Expr, ast.Return)):
                # nothing was added to it before this
                for n in ast.walk(loop):
                    if isinstance(n, ast.Call) and n.args and is_name(n.args[0], name):
                        n.args[0].empty = joins(n.func)
            if not isinstance(loop, ast.For):
                continue
            append = only_append(loop, name)
            if append is None:
                continue
            after, replaced = [], False
            for j in uses[1:]:
                after.append(stmts[j])
                if assigns(stmts[j], name):
                    replaced = isinstance(stmts[j], ast.Assign)
                    break
            first = next(j for j, x in enumerate(stmts) if empty_list(x) == name)
            if not replaced and mentions(stmts[first:], name) != mentions(f.body, name):
                continue  # it's used outside this block
            if any(assigns(x, name) for x in after[: -1 if replaced else None]):
                continue
            if all(only_joined(x, name, joins) for x in after):
                always = append in loop.body and not any(
                    isinstance(n, (ast.Break, ast.Continue)) for x in loop.body for n in ast.walk(x)
                )
                loop.gathers = {**getattr(loop, "gathers", {}), name: always}


def always_empty(f: ast.FunctionDef, joins: Callable[[ast.expr], bool]) -> set[str]:
    """The names that are only ever assigned [], and only given to len and torch.cat."""
    made = [x for stmts in blocks(f.body) for s in stmts if (x := empty_list(s))]
    return {
        x
        for x in set(made)
        if made.count(x) == sum(is_name(n, x) and isinstance(n.ctx, ast.Store) for n in ast.walk(f))
        and all(a.arg != x for a in ast.walk(f) if isinstance(a, ast.arg))
        and all(only_joined(s, x, joins) for s in f.body)
    }


def said(message: str) -> str:
    """An error about an item of such a list, whose mark isn't what the item has."""

    found = re.search(
        r"it has arrays of shape \[(.*)\], and this is array of shape \[(.*)\]", message
    )
    if found is None:
        return message
    before, now = (re.sub(r"^[123]\b", "rows", x) for x in found.groups())
    if before == now:
        return message[: found.start()] + (
            "here some have as many rows as their batch and some don't, which isn't supported"
        )
    return message[: found.start()] + (
        f"it has arrays of shape [{before}], and this is array of shape [{now}] "
        "(only their rows may differ)"
    )


def blocks(stmts: list[ast.stmt]) -> Iterator[list[ast.stmt]]:
    yield stmts
    for s in stmts:
        for k in ("body", "orelse", "finalbody"):
            inner = getattr(s, k, None)
            if isinstance(inner, list) and inner:
                yield from blocks(inner)


def empty_list(s: ast.stmt) -> str | None:
    """The x of x = []."""
    if isinstance(s, ast.Assign) and len(s.targets) == 1 and isinstance(s.targets[0], ast.Name):
        if isinstance(s.value, ast.List) and not s.value.elts:
            return s.targets[0].id
    return None


def mentions(stmts: Iterable[ast.stmt], name: str) -> int:
    return sum(isinstance(n, ast.Name) and n.id == name for s in stmts for n in ast.walk(s))


def assigns(s: ast.stmt, name: str) -> bool:
    return any(
        isinstance(n, ast.Name) and n.id == name and not isinstance(n.ctx, ast.Load)
        for n in ast.walk(s)
    )


def only_append(loop: ast.For, name: str) -> ast.stmt | None:
    """The one statement of a loop that a list is in, if it's name.append(...)."""
    found = [n for x in loop.body for n in ast.walk(x) if is_append(n, name)]
    return found[0] if len(found) == 1 and mentions([loop], name) == 1 else None


def is_append(s: ast.AST, name: str) -> bool:
    return (
        isinstance(s, ast.Expr)
        and isinstance(s.value, ast.Call)
        and isinstance(s.value.func, ast.Attribute)
        and s.value.func.attr == "append"
        and isinstance(s.value.func.value, ast.Name)
        and s.value.func.value.id == name
        and len(s.value.args) == 1
        and not s.value.keywords
    )


def only_joined(s: ast.stmt, name: str, joins: Callable[[ast.expr], bool]) -> bool:
    """Whether every use of the list in s is torch.cat(name), along dim 0, or len(name)."""
    fine = 0
    for n in ast.walk(s):
        if isinstance(n, ast.Call) and n.args and is_name(n.args[0], name):
            if is_name(n.func, "len") and len(n.args) == 1:
                fine += 1
            elif joins(n.func):
                dims = [*n.args[1:], *(k.value for k in n.keywords if k.arg == "dim")]
                plain = len(dims) == len(n.args) - 1 + len(n.keywords)
                fine += plain and all(isinstance(d, ast.Constant) and d.value == 0 for d in dims)
    loads = sum(is_name(n, name) and isinstance(n.ctx, ast.Load) for n in ast.walk(s))
    return fine == loads


def is_name(e: ast.AST, name: str) -> bool:
    return isinstance(e, ast.Name) and e.id == name
