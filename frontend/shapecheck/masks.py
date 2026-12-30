"""x[mask] and y[mask] have the same number of rows, as long as the mask is the same.

    F.cross_entropy(logits[mask], labels[mask])
    x[mask] = y[mask]

The checker has a new dim for each x[mask]: how many of the mask are true isn't known.
So where a mask is used again, the first use is preceded by a hidden local that has the
positions where it's true, and each x[mask] is x's rows at those. It's kept while
nothing that the mask is made of is assigned or written into, by any name.
"""

from __future__ import annotations

import ast
from collections import Counter
from collections.abc import Iterable
from dataclasses import replace

from . import ir
from .dtypes import BOOLS
from .ir import Json
from .signatures import last_name
from .values import targets_of, written

# what a mask may be made with, since these give the same whenever they're called
PURE = set(
    "isnan isinf isfinite logical_and logical_or logical_not logical_xor eq ne lt le gt ge "
    "isin isclose bool view reshape flatten squeeze unsqueeze long int float abs sum any all "
    "argmax argmin max min size dim numel detach cpu transpose permute contiguous".split()
)
EVERY = [None, None, None]  # x[:]
ARRAYS = ("Ints", "List", "Mask")  # the items of an index that are arrays


def said(name: str, t: Json) -> Json:
    """A signature with a name for how many are true."""
    if isinstance(t, list):
        return [said(name, x) for x in t]
    if isinstance(t, tuple):
        return tuple(said(name, x) for x in t)
    if isinstance(t, dict):
        return {k: said(name, x) for k, x in t.items()}
    return name if t == "how_many" else t


def writers(functions: dict[str, ast.FunctionDef]) -> set[str]:
    """The functions that write into an array they're given, by their last names."""
    out: set[str] = set()
    while True:
        more = {
            fn.name
            for fn in functions.values()
            if fn.name not in out
            and {a.arg for a in ast.walk(fn.args) if isinstance(a, ast.arg)}
            & written(fn.body, (), fn.body, out)
        }
        if not more:
            return out
        out |= more


class Masks:
    """The part of Translator that knows which masks are the same."""

    def masks_in(self, fn: ast.FunctionDef) -> None:
        """What to know of a function before it's translated."""
        self.masks: dict[str, tuple[frozenset[str], str]] = {}  # -> what it's of, the positions
        self.masks_made: set[str] = set()
        self.masks_body = fn.body
        self.mask_uses = Counter(
            ast.unparse(i)
            for n in ast.walk(fn)
            if isinstance(n, ast.Subscript)
            for i in (n.slice.elts if isinstance(n.slice, ast.Tuple) else [n.slice])
            if not isinstance(i, (ast.Slice, ast.Constant))
        )
        self.statement: tuple[ast.stmt, list[Json]] | None = None
        if self.writers is None:
            self.writers = writers({n: f.node for n, f in self.functions.items()})

    def changed(self, stmts: Iterable[ast.AST], assigned: Iterable[str] = ()) -> None:
        """Forget the masks that these may change."""
        if self.masks:
            self.lose(written(self.masks_body, (), stmts, self.writers) | set(assigned))

    def lose(self, names: set[str]) -> None:
        self.masks = {k: m for k, m in self.masks.items() if not m[0] & names}

    def pure(self, e: ast.expr) -> bool:
        """Whether e gives the same each time, if its names are the same."""
        for n in ast.walk(e):
            if isinstance(n, ast.Call):
                q = self.qualname(n.func)
                if q is None and not isinstance(n.func, ast.Attribute):
                    return False
                if last_name(n.func) not in PURE or not (q or "torch.").startswith("torch."):
                    return False
            elif isinstance(n, ast.Name):
                if not self.is_local(n.id) and n.id not in self.aliases:
                    return False
            elif isinstance(n, ast.Attribute):
                if n.attr not in PURE | {"shape", "T", "mT"} and self.qualname(n) is None:
                    return False
            elif isinstance(n, (ast.NamedExpr, ast.Lambda, ast.comprehension, ast.IfExp)):
                return False
        return True

    def places(self, mask: ast.expr, always: bool = False) -> Json | None:
        """The positions where a mask is true, if it's known that they're those that
        another use of it has, or may have."""
        key = ast.unparse(mask)
        if key in self.masks:
            name = self.masks[key][1]
            return ir.Var(name) if name in self.locals else None
        if not always and self.mask_uses[key] < 2 or not self.pure(mask):
            return None
        if self.statement is None or self.before is None:
            return None
        s, before = self.statement
        if before is not self.before:
            return None  # this may not run, or not first
        of = frozenset(n.id for n in ast.walk(mask) if isinstance(n, ast.Name))
        # something in the same statement may write into it before the mask is used
        calls = [n for n in ast.walk(s) if isinstance(n, (ast.Call, ast.NamedExpr))]
        if len(targets_of(s)) > 1:
            calls.append(s)
        if of & written(self.masks_body, (), calls, self.writers):
            return None
        if any(isinstance(n, ast.NamedExpr) for n in calls):
            return None
        # one mask that has changed has two counts, so messages say which
        again = f" (line {mask.lineno})" if key in self.masks_made else ""
        self.masks_made.add(key)
        t = self.mask_helper("mask_places", key, [self.term(mask)], mask, again)
        name = self.named(f"where {key}", t, mask)
        self.masks[key] = (of, name)
        return ir.Var(name)

    def mask_helper(self, name: str, key: str, args: list[Json], e: ast.AST, again="") -> Json:
        """A call to one of the stubs for masks, where how many are true has a name."""
        callee = self.stubs.functions[f"builtins.{name}"]
        shown = {
            "mask_places": f"`{key}`{again}",
            "masked_rows": f"indexing with `{key}`",
            "masked_second": f"indexing dim 1 with `{key}`",
            "masked_last": f"indexing the last dims with `{key}`",
        }[name]
        count = f"count of {key}{again}"
        overloads = [replace(ov, sig=said(count, ov.sig)) for ov in callee.overloads]
        named = [(x, t) for x, t in zip(("mask", "the array", "where"), args)]
        return self.stub_call(replace(callee, name=shown, overloads=overloads), named, {}, e)

    def masked(self, e: ast.Subscript, items: list[ast.expr], out: list[Json]) -> Json | None:
        """x[mask], x[mask, i], x[:, mask] and x[..., mask], if it's one with places.
        out is what the checker is given for the items."""
        at = [i for i, x in enumerate(out) if x and x[0] == "Mask"]
        if len(at) != 1:
            return None
        n, mask, rest = at[0], items[at[0]], out[at[0] + 1 :]
        if out[:n] == []:
            helper = "masked_rows"
        elif out[:n] == [EVERY]:
            helper = "masked_second"
        elif out[:n] == [ir.Rest()] and not rest:
            helper = "masked_last"
        else:
            return None
        where = self.places(mask)
        if where is None:
            return None
        x = self.term(e.value)
        t = self.mask_helper(helper, ast.unparse(mask), [self.term(mask), x, where], e)
        if not rest:
            return t
        # arrays among the other items go along with the rows that were taken
        along = any(x and x[0] in ARRAYS for x in rest)
        return ir.Slice(t, [*out[:n], ir.IntsItem(where) if along else EVERY, *rest])

    def set_masked(self, target: ast.Subscript, value: ast.expr) -> Json | None:
        """x[mask] = value, for an array."""
        number = value.operand if isinstance(value, ast.UnaryOp) else value
        if isinstance(number, ast.Constant) or self.dtype(target.slice) != BOOLS:
            return None
        given = self.term(value)  # which comes first
        where = self.places(target.slice, always=True)
        if where is None:
            return None
        args = [self.term(target.slice), self.term(target.value), where]
        rows = self.mask_helper("masked_rows", ast.unparse(target.slice), args, target)
        callee = self.stubs.functions["operator.setitem"]
        return self.stub_call(callee, [("target", rows), ("value", given)], {}, target)
