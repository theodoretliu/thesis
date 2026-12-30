"""What the values in an array are, where the shape of x[i] depends on it.

An array of ints picks positions, and each of its dims is one of the result's. An
array of bools takes as many of x's dims as it has, and leaves one, whose size is
how many are true. The checker's types are shapes, so this finds out from the code
which an array is: from annotations, from functions that always return one or the
other (argmax, a comparison), and from those that keep what they're given (view).

The answer is INTS, BOOLS, NUMBER for a Python int, a tuple of answers for a tuple,
or None if it can't tell, which is what it says of anything it doesn't know. torch
takes an array of uint8 for a mask, so one is never INTS."""

from __future__ import annotations

import ast
from typing import Union

from .signatures import FrontendError, optional_inner

INTS = "ints"
BOOLS = "bools"
NUMBER = "number"

Kind = Union[str, tuple, None]

# jaxtyping's names. Integer and UInt may be uint8
ANNOTATIONS = {
    "Int": INTS, "Int8": INTS, "Int16": INTS, "Int32": INTS, "Int64": INTS, "Bool": BOOLS,
}  # fmt: skip
DTYPES = {
    "torch.long": INTS, "torch.int64": INTS, "torch.int": INTS, "torch.int32": INTS,
    "torch.short": INTS, "torch.int16": INTS, "torch.int8": INTS, "torch.bool": BOOLS,
}  # fmt: skip

# functions and methods by what they return, whatever they're given
ALWAYS = {
    **dict.fromkeys(
        ["argmax", "argmin", "argsort", "count_nonzero", "multinomial", "nonzero", "long", "int"]
        + ["bincount", "randperm", "tril_indices", "triu_indices", "searchsorted", "bucketize"],
        INTS,
    ),
    **dict.fromkeys(
        ["eq", "ne", "lt", "le", "gt", "ge", "isnan", "isinf", "isfinite", "isin", "bool"]
        + ["any", "all", "logical_and", "logical_or", "logical_not", "logical_xor"],
        BOOLS,
    ),
}
# those that return the values of their first array, moved, repeated or left out
KEEPS = set(
    """view reshape transpose swapaxes permute movedim unsqueeze squeeze flatten unflatten expand
    expand_as view_as broadcast_to repeat repeat_interleave tile contiguous clone detach cpu cuda
    roll flip select narrow index_select gather take_along_dim t tril triu masked_fill diagonal
    abs zeros_like ones_like unfold diag diag_embed diff scatter scatter_add masked_scatter
    index_add index_copy index_fill masked_select""".split()
)
# those whose bools are counted, so they return ints
SUMS = {"sum", "cumsum", "prod", "cumprod"}
# those that return the values of two arrays, or of an array and a number
JOINS = {"maximum", "minimum", "where", "add", "sub", "mul", "remainder", "fmod"}
# those that take a dtype, and what they make without one
MAKES = {"zeros", "ones", "empty", "full", "arange", "tensor", "randint"}
# those of a dim, which return the values and where they are
WITH_INDICES = {"topk", "sort", "max", "min", "median", "kthvalue", "mode"}
WITH_INDICES |= {"nanmedian", "cummax", "cummin"}
# those that return several arrays with the values of the first
PARTS = {"split", "chunk", "unbind", "tensor_split"}


class Every(tuple):
    """A tuple of any length whose items are all self[0]."""


def of_annotation(ann: ast.expr | None) -> Kind:
    if isinstance(ann, ast.Name) and ann.id == "int":
        return NUMBER
    inner = None if ann is None else optional_inner(ann)
    if inner is not None:
        return of_annotation(inner)
    if not isinstance(ann, ast.Subscript):
        return None
    name = _last(ann.value)
    if name in ("tuple", "Tuple") and isinstance(ann.slice, ast.Tuple):
        return tuple(of_annotation(x) for x in ann.slice.elts)
    return ANNOTATIONS.get(name)


def clash(value: Kind, wanted: Kind) -> bool:
    """Whether an array of ints is given for one of bools, or the reverse."""
    return {value, wanted} == {INTS, BOOLS}


def joined(a: Kind, b: Kind) -> Kind:
    """What arithmetic on a and b gives, or where(c, a, b)."""
    if isinstance(a, tuple) or isinstance(b, tuple) or a is None or b is None:
        return None
    if a == b:
        return a
    return INTS  # with bools or a number, or bools and a number


class Dtypes:
    """Mixed into the Translator, whose dtypes are those of its locals."""

    def kept_dtypes(self, loop: ast.For, assigned: set[str]) -> dict[str, Kind]:
        """The dtypes that names have in each iteration: those the body doesn't assign,
        and the arrays of ints or bools that each assignment leaves one of the same."""
        nodes = [n for s in loop.body for n in ast.walk(s)]
        values: dict[str, list[ast.expr | None]] = {}  # None is something else
        plain: set[int] = set()  # the targets of plain assignments
        for n in nodes:
            target = value = None
            if isinstance(n, ast.Assign) and len(n.targets) == 1:
                target, value = n.targets[0], n.value
            elif isinstance(n, ast.AugAssign) and isinstance(n.target, ast.Name):
                target = n.target
                old = ast.copy_location(ast.Name(target.id, ast.Load()), target)
                value = ast.copy_location(ast.BinOp(old, n.op, n.value), n)
            if isinstance(target, ast.Name):
                plain.add(id(target))
                values.setdefault(target.id, []).append(value)
        for n in nodes:
            if isinstance(n, ast.Name) and isinstance(n.ctx, ast.Store) and id(n) not in plain:
                values.setdefault(n.id, []).append(None)
        targets = {n.id for n in ast.walk(loop.target) if isinstance(n, ast.Name)}
        before = self.dtypes
        kept = {
            n: k
            for n, k in before.items()
            if n not in targets and (n not in assigned or k in (INTS, BOOLS))
        }
        try:
            while True:
                self.dtypes = kept
                lost = {
                    n
                    for n in assigned & kept.keys()
                    if any(v is None or self.dtype(v) != kept[n] for v in values.get(n, [None]))
                }
                if not lost:
                    break
                kept = {n: k for n, k in kept.items() if n not in lost}
        finally:
            self.dtypes = before
        return {n: k for n, k in before.items() if n in kept or n in targets - assigned}

    def dtype(self, e: ast.AST | None) -> Kind:
        if isinstance(e, ast.Constant):
            return NUMBER if type(e.value) is int else None
        if isinstance(e, ast.Name):
            return self.dtypes.get(e.id) if self.is_local(e.id) else None
        if isinstance(e, ast.Tuple):
            return tuple(self.dtype(x) for x in e.elts)
        if isinstance(e, ast.Compare):
            sides = [self.dtype(x) for x in [e.left, *e.comparators]]
            numbers = all(k == NUMBER for k in sides)
            compares = (ast.Lt, ast.LtE, ast.Gt, ast.GtE, ast.Eq, ast.NotEq)
            one = len(e.ops) == 1 and isinstance(e.ops[0], compares)
            return BOOLS if one and not numbers else None
        if isinstance(e, ast.UnaryOp):
            k = self.dtype(e.operand)
            if isinstance(e.op, ast.Invert):
                return k
            return k if k in (INTS, NUMBER) and not isinstance(e.op, ast.Not) else None
        if isinstance(e, ast.BinOp):
            a, b = self.dtype(e.left), self.dtype(e.right)
            bitwise = (ast.BitAnd, ast.BitOr, ast.BitXor)
            if isinstance(e.op, (ast.Add, ast.Sub, ast.Mult, *bitwise)):
                return joined(a, b)
            if isinstance(e.op, (ast.FloorDiv, ast.Mod)):
                return joined(a, b) if BOOLS not in (a, b) else None
            return None
        if isinstance(e, ast.IfExp):
            a, b = self.dtype(e.body), self.dtype(e.orelse)
            return a if a == b else None
        if isinstance(e, ast.Subscript):
            return self._item(self.dtype(e.value), e)
        if isinstance(e, ast.Attribute):
            return self._attribute_dtype(e)
        if isinstance(e, ast.Call):
            return self._call_dtype(e)
        return None

    def _item(self, k: Kind, e: ast.Subscript) -> Kind:
        if not isinstance(k, tuple):
            return k if k != NUMBER else None
        if isinstance(e.slice, ast.Slice):
            return k if isinstance(k, Every) else None
        if isinstance(k, Every):
            return k[0]
        i = e.slice
        if isinstance(i, ast.UnaryOp) and isinstance(i.op, ast.USub):
            n = i.operand.value if isinstance(i.operand, ast.Constant) else None
            n = -n if type(n) is int else None
        else:
            n = i.value if isinstance(i, ast.Constant) and type(i.value) is int else None
        return k[n] if n is not None and -len(k) <= n < len(k) else None

    def part(self, e: ast.Attribute) -> ast.Subscript | None:
        """x.max(dim=1).values as x.max(dim=1)[0], and .indices as [1]."""
        if e.attr not in ("values", "indices") or not isinstance(e.value, (ast.Call, ast.Name)):
            return None
        k = self.dtype(e.value)
        if not isinstance(k, tuple) or isinstance(k, Every) or len(k) != 2:
            return None
        i = ast.Constant(int(e.attr == "indices"))
        return ast.copy_location(ast.Subscript(e.value, ast.copy_location(i, e), ast.Load()), e)

    def _attribute_dtype(self, e: ast.Attribute) -> Kind:
        cfg = self.config_value(e.value)
        if cfg is not None:
            return NUMBER if cfg.cls.kinds.get(e.attr) == "int" else None
        base = self.instance(e.value)
        if base is not None:
            cls = base.cls
            if e.attr in cls.readable:
                return NUMBER
            if e.attr in cls.attrs:
                return cls.attr_dtypes.get(e.attr)
            if not cls.user or e.attr not in cls.fields:
                return None
            key = (cls.name, e.attr, base.own)
            if key not in self.field_dtypes:
                self.field_dtypes[key] = None  # what it is where it's defined by itself
                try:
                    value = self.field(base, e.attr, e)
                    k = self.as_instance(cls, lambda: self.dtype(value), base.own)
                except FrontendError:
                    return None  # which using it reports
                self.field_dtypes[key] = k
            return self.field_dtypes[key]
        if self.qualname(e) is not None:
            return None
        if e.attr == "shape":
            return Every([NUMBER])
        part = self.part(e)
        if part is not None:
            return self.dtype(part)
        if e.attr == "ndim":
            return NUMBER
        return self.dtype(e.value) if e.attr in ("T", "mT") else None

    def _call_dtype(self, e: ast.Call) -> Kind:
        f = e.func
        if isinstance(f, ast.Name):
            if self.is_builtin(f, "len") or self.is_builtin(f, "int"):
                return NUMBER
            if self.is_builtin(f, "min") or self.is_builtin(f, "max"):
                numbers = e.args and all(self.dtype(x) == NUMBER for x in e.args)
                return NUMBER if numbers else None
            if not self.is_local(f.id) and f.id in self.functions:
                return of_annotation(self.functions[f.id].node.returns)
        inst = self.instance(f)
        name = "forward"
        if inst is None and isinstance(f, ast.Attribute):
            inst, name = self.instance(f.value), f.attr
        if inst is not None:
            g = self.functions.get(f"{inst.cls.name}.{name}")
            return None if g is None else of_annotation(g.node.returns)
        q = self.qualname(f)
        if q is not None:
            module, _, name = q.rpartition(".")
            if q in ("einops.rearrange", "einops.repeat"):
                return self.dtype(e.args[0]) if e.args else None
            if q == "torch.nn.functional.pad":
                return self.dtype(e.args[0]) if e.args else None
            if module != "torch":
                return INTS if q == "torch.nn.functional.one_hot" else None
            return self._torch_dtype(name, list(e.args), e)
        if isinstance(f, ast.Attribute):
            name = f.attr
            if name == "size":
                return NUMBER if e.args or e.keywords else Every([NUMBER])
            if name in ("dim", "numel", "nelement"):
                return NUMBER
            if name.endswith("_") and not name.endswith("__"):
                return self.dtype(f.value)  # written into x
            if name == "to":
                return self._to(f.value, e)
            return self._torch_dtype(name, [f.value, *e.args], e)
        return None

    def _named(self, d: ast.expr) -> Kind:
        """What a dtype is, e.g. torch.long or x.dtype."""
        if isinstance(d, ast.Attribute) and d.attr == "dtype" and self.qualname(d) is None:
            return self.dtype(d.value)
        return DTYPES.get(self.qualname(d) or "")

    def _to(self, x: ast.expr, e: ast.Call) -> Kind:
        keywords = {k.arg: k.value for k in e.keywords}
        given = [*e.args, *(v for n, v in keywords.items() if n in ("dtype", "other"))]
        k = self.dtype(x)
        for a in given:
            kind = self.value_kind(a) or ""
            if kind.endswith("dtype"):
                return self._named(a)
            if not (kind.endswith("device") or isinstance(a, ast.Constant)):
                return self.dtype(a)  # another array's
        return k

    def _torch_dtype(self, name: str, args: list[ast.expr], e: ast.Call) -> Kind:
        """What torch.name(*args) returns, or args[0].name(...)."""
        keywords = {k.arg: k.value for k in e.keywords}
        given = keywords.get("dtype")
        if given is not None and not self.static_none(given):
            return self._named(given)
        if name == "nonzero" and "as_tuple" in keywords:
            return Every([INTS])
        if name in ALWAYS:
            return ALWAYS[name]
        if name in MAKES:
            return self._made_dtype(name, args, keywords)
        first = args[0] if args else keywords.get("input", keywords.get("tensors"))
        if name == "meshgrid":
            items = first.elts if isinstance(first, (ast.List, ast.Tuple)) else args
            kinds = {self.dtype(x) for x in items}
            return Every(kinds) if len(kinds) == 1 else None
        if name in ("cat", "concat", "concatenate", "stack"):
            if isinstance(first, (ast.List, ast.Tuple)):
                kinds = {self.dtype(x) for x in first.elts}
                return kinds.pop() if len(kinds) == 1 else None
            k = self.dtype(first)
            return k[0] if isinstance(k, tuple) and len(set(k)) == 1 else None
        k = self.dtype(first)
        if name in JOINS:
            both = args[1:] if name == "where" else args
            both = both + [keywords[n] for n in ("input", "other") if n in keywords]
            if len(both) != 2:
                return None
            k = joined(self.dtype(both[0]), self.dtype(both[1]))
            return INTS if k == NUMBER else k
        if name in ("max", "min", "median") and "dim" not in keywords:
            if len(args) == 1:
                return k  # of all of them
            other = self.dtype(args[1])
            if other != NUMBER:
                return joined(k, other)  # max(x, y)
        if name in WITH_INDICES:
            return (k, INTS)
        if k is None or isinstance(k, tuple):
            return None
        if name in KEEPS:
            return k
        if name in PARTS:
            return Every([k])
        if name in SUMS:
            return INTS
        if name in ("clamp", "clip"):
            bounds = args[1:] + [keywords[n] for n in ("min", "max") if n in keywords]
            bounds = [b for b in bounds if not self.static_none(b)]
            same = all(self.dtype(b) in (INTS, NUMBER) for b in bounds)
            return INTS if k == INTS and same else None
        return None

    def _made_dtype(self, name: str, args: list[ast.expr], keywords: dict) -> Kind:
        if name == "randint":
            return INTS
        if name == "arange":
            args = args + [keywords[n] for n in ("start", "end", "step") if n in keywords]
        elif name == "full":
            args = args[1:2] or [keywords.get("fill_value")]
        elif name == "tensor":
            args = args or [keywords.get("data")]
        else:
            return None  # floats
        return INTS if args and all(self._numbers(x) for x in args) else None

    def _numbers(self, e: ast.expr | None) -> bool:
        if isinstance(e, (ast.List, ast.Tuple)):
            return bool(e.elts) and all(self._numbers(x) for x in e.elts)
        return self.dtype(e) == NUMBER


def _last(e: ast.expr) -> str | None:
    return e.attr if isinstance(e, ast.Attribute) else e.id if isinstance(e, ast.Name) else None
