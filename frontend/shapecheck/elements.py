"""What an array's elements are: which dtypes it may have, for kinds.py.

A set of dtypes, or None where nothing's known. An operation is an error only if
PyTorch refuses each dtype in the set. Which functions refuse which, and what they
give, is in stubs/names.json: scripts/names.py finds out by calling them."""

from __future__ import annotations

import ast
from typing import Optional

from .signatures import last_name as last

Elements = Optional[frozenset]  # of names, like int64

BOOL = frozenset({"bool"})
INTS = frozenset({"uint8", "int8", "int16", "int32", "int64"})
FLOATS = frozenset({"float16", "bfloat16", "float32", "float64"})
COMPLEX = frozenset({"complex32", "complex64", "complex128"})
LONG = frozenset({"int64"})
DEFAULT = frozenset({"float32"})

ALIASES = {
    "long": "int64", "int": "int32", "short": "int16", "half": "float16", "float": "float32",
    "double": "float64", "cfloat": "complex64", "cdouble": "complex128", "chalf": "complex32",
}  # fmt: skip
SIZES = {
    "bool": 1, "uint8": 8, "int8": 8, "int16": 16, "int32": 32, "int64": 64, "float16": 16,
    "bfloat16": 16, "float32": 32, "float64": 64, "complex32": 32, "complex64": 64,
    "complex128": 128,
}  # fmt: skip
# methods that convert to a dtype
CONVERTS = {
    **{x: ALIASES[x] for x in ("long", "int", "short", "half", "float", "double", "cfloat")},
    "bool": "bool", "bfloat16": "bfloat16", "char": "int8", "byte": "uint8",
}  # fmt: skip
ANNOTATIONS = {
    "Float": FLOATS, "Int": INTS - {"uint8"}, "Integer": INTS, "UInt": frozenset({"uint8"}),
    "Bool": BOOL, "Inexact": FLOATS | COMPLEX, "Complex": COMPLEX, "Real": FLOATS | INTS,
    **{
        x: frozenset({x.lower()})
        for x in ("Float16", "Float32", "Float64", "BFloat16", "Int8", "Int16", "Int32", "Int64")
    },
    "UInt8": frozenset({"uint8"}),
}  # fmt: skip

# what makes an array of the default dtype, without a dtype; and of int64
MAKES = {"zeros", "ones", "empty", "eye", "rand", "randn", "linspace", "logspace", "hann_window"}
MAKES_LONG = {"randint", "randperm", "tril_indices", "triu_indices"}
# operations on two arrays, or an array and a number, that convert both to one dtype
JOINS = {"add", "sub", "subtract", "mul", "multiply", "maximum", "minimum", "fmod", "remainder"}
JOINS |= {"max", "min", "pow", "outer", "mse_loss", "smooth_l1_loss", "l1_loss", "rsub"}
DIVIDES = {"div", "divide", "true_divide", "atan2"}
COMPARES = {"eq", "ne", "lt", "le", "gt", "ge", "isclose", "logical_and", "logical_or"}
# those that don't: both must have the same
PRODUCTS = {"matmul", "mm", "bmm", "mv", "dot", "vdot"}
# those that keep what's in their first array, whatever else they're given
KEEPS = set(
    """view reshape permute transpose expand expand_as view_as reshape_as repeat tile flip roll
    unsqueeze squeeze flatten unflatten narrow select index_select gather take_along_dim
    repeat_interleave broadcast_to swapaxes swapdims movedim contiguous clone detach cpu cuda t
    tril triu diagonal unfold masked_fill masked_select scatter scatter_add index_add index_fill
    requires_grad_ rot90 zeros_like ones_like empty_like full_like rand_like randn_like pad
    clamp_min clamp_max""".split()
)
# an argument that must have one of some dtypes: where it is, not counting self, and its name
WANTS = {
    "gather": (1, "index", frozenset({"int32", "int64"})),
    "index_select": (1, "index", frozenset({"int32", "int64"})),
    "take_along_dim": (0, "indices", LONG),
    "scatter": (1, "index", frozenset({"int32", "int64"})),
    "scatter_": (1, "index", frozenset({"int32", "int64"})),
    "scatter_add": (1, "index", frozenset({"int32", "int64"})),
    "masked_fill": (0, "mask", BOOL),
    "masked_fill_": (0, "mask", BOOL),
    "masked_select": (0, "mask", BOOL),
}
FUNCTIONS_WANT = {
    "torch.nn.functional.one_hot": (0, "input", LONG),
    "torch.nn.functional.embedding": (0, "input", frozenset({"int32", "int64"})),
    "torch.nn.functional.nll_loss": (1, "target", LONG | {"uint8"}),
    # floats too, if it's the probability of each class
    "torch.nn.functional.cross_entropy": (1, "target", LONG | {"uint8"} | FLOATS),
    "torch.nn.functional.binary_cross_entropy_with_logits": (1, "target", FLOATS),
    "torch.nn.functional.binary_cross_entropy": (1, "target", FLOATS),
    "torch.where": (0, "condition", BOOL | {"uint8"}),
}
NETWORKS_WANT = {
    "torch.nn.Embedding": (0, "input", frozenset({"int32", "int64"})),
    "torch.nn.EmbeddingBag": (0, "input", frozenset({"int32", "int64"})),
    "torch.nn.NLLLoss": FUNCTIONS_WANT["torch.nn.functional.nll_loss"],
    "torch.nn.CrossEntropyLoss": FUNCTIONS_WANT["torch.nn.functional.cross_entropy"],
    "torch.nn.BCEWithLogitsLoss": (1, "target", FLOATS),
    "torch.nn.BCELoss": (1, "target", FLOATS),
}
# networks whose input must have the dtype of their weights
WEIGHTED = {"Linear", "Conv1d", "Conv2d", "Conv3d", "ConvTranspose1d", "ConvTranspose2d"}
WEIGHTED |= {"LSTM", "GRU", "RNN", "PReLU", "Bilinear"}
# and those that take any floats, or only their own
NORMALISES = {"LayerNorm", "GroupNorm", "BatchNorm1d", "BatchNorm2d", "BatchNorm3d", "RMSNorm"}


def named(x: str) -> str:
    """A dtype by its one name: long is int64."""
    return ALIASES.get(x, x)


def rank(x: str) -> int:
    return 0 if x == "bool" else 1 if x in INTS else 2 if x in FLOATS else 3


def said(xs: frozenset) -> str:
    if len(xs) == 1:
        return "bools" if xs == BOOL else next(iter(xs))
    if xs <= FLOATS:
        return "floats"
    if xs <= INTS:
        return "ints"
    return " or ".join(sorted(xs)) if len(xs) < 4 else "numbers"


def promoted(a: str, b: str) -> set[str]:
    """The dtypes that x + y may have. An array with no dims counts for less
    than one with dims, so between two floats it may be either."""
    if a == b:
        return {a}
    if rank(a) != rank(b):
        if 3 in (rank(a), rank(b)):
            return set(COMPLEX)
        return {a if rank(a) > rank(b) else b}
    wider = {a, b}
    if SIZES[a] == SIZES[b]:
        wider |= {"float32"} if rank(a) == 2 else {"int16"}
    return wider


def with_number(a: str, number: object) -> set[str]:
    """x + 1, x + 0.5, or x + n where n may be an int or a float."""
    if number is None:
        return with_number(a, 1) | with_number(a, 0.5)
    r = 0 if isinstance(number, bool) else 1 if isinstance(number, int) else 2
    return {a if rank(a) >= r else ("int64", "float32")[r - 1]}


def joined(a: Elements, b: Elements) -> Elements:
    if a is None or b is None:
        return None
    return frozenset().union(*(promoted(x, y) for x in a for y in b))


def rounds(e: ast.Call) -> bool:
    """Whether it's torch.div(a, b, rounding_mode="floor"), which keeps ints."""
    return any(
        k.arg == "rounding_mode" and not (isinstance(k.value, ast.Constant) and not k.value.value)
        for k in e.keywords
    )


def divided(a: Elements) -> Elements:
    """What / gives, of what both sides are converted to."""
    return None if a is None else frozenset(x if rank(x) > 1 else "float32" for x in a)


class Table:
    """What each function of one array gives for each dtype. A row has a letter
    for bool, int32, int64, float32 and float64, with ! for an error and ? where
    it isn't sure."""

    LETTERS = {"b": "bool", "i": "int32", "l": "int64", "f": "float32", "d": "float64"}

    def __init__(self, rows: dict[str, str]) -> None:
        self.rows = {name: row for row, names in rows.items() for name in names.split()}

    def one(self, row: str, x: str) -> str | None:
        """What it gives for a dtype: the name of one, ! or ?."""
        order = list(self.LETTERS.values())
        if x in order:
            r = row[order.index(x)]
            return self.LETTERS.get(r, r)
        # like the two of its kind that were tried, if they're alike
        pair = row[1:3] if x in INTS else row[3:5] if x in FLOATS else "??"
        same = "il" if x in INTS else "fd"
        if pair == same:
            return x
        return self.LETTERS.get(pair[0], pair[0]) if pair[0] == pair[1] else "?"

    def gives(self, q: str, of: Elements) -> tuple[bool, Elements]:
        """Whether a function can take an array, and what it gives."""
        row = self.rows.get(q)
        if row is None or of is None:
            # some give the same for all
            known = set(row or "?") - {"!"}
            same = known.pop() if len(known) == 1 else "?"
            return True, None if same == "?" else frozenset({self.LETTERS[same]})
        out = {self.one(row, x) for x in of}
        if out == {"!"}:
            return False, None
        return True, None if "?" in out else frozenset(out - {"!"})


# networks that do what a function does
SAME_AS = {
    "ReLU": "relu", "ReLU6": "relu6", "GELU": "gelu", "SiLU": "silu", "ELU": "elu", "Mish": "mish",
    "LeakyReLU": "leaky_relu", "Softplus": "softplus", "Softmax": "softmax", "SELU": "selu",
    "LogSoftmax": "log_softmax", "Hardswish": "hardswish", "Hardsigmoid": "hardsigmoid",
}  # fmt: skip
UNCHANGED = {"Identity", "Flatten", "Unflatten", "Dropout", "Dropout1d", "Dropout2d", "Dropout3d"}
# methods that need a gradient
GRADIENTS = {"backward", "requires_grad_"}
# those that give an array and the places of its elements, if they're given a dim
WITH_PLACES = {"max", "min", "median", "nanmedian"}
PLACES = {"topk", "sort", "kthvalue", "mode", "cummax", "cummin"}


class Dtypes:
    """The part of kinds.Flow that's about dtypes."""

    default: Elements = DEFAULT  # what torch.zeros gives. None if the file sets it
    mixed = False  # whether the file uses autocast, which converts what it's given
    converts = False  # whether it may convert a network's weights

    def refuse(self, e, x, of: frozenset, what: str) -> None:
        self.wrong(e, f"{what}, and {self.shown(x)} is an array of {said(of)}")

    # ---- calls ----

    def dtype(self, e, env) -> Elements:
        """The dtype that an expression names, like torch.long or x.dtype."""
        k = self.quietly(e, env)
        if k is None:
            return None
        if k.tag == "object" and k.name == "torch.dtype":
            return k.of
        if k.tag == "class" and k.name in ("int", "float", "bool"):
            return frozenset({{"int": "int64", "float": "float64", "bool": "bool"}[k.name]})
        return None

    def elements(self, q: str, e, env, own=None) -> Elements:
        """What's in the array that a call of PyTorch's gives. own is the kind of
        x in x.sum()."""
        name = q.rpartition(".")[2]
        method = own is not None
        named_args = {k.arg: k.value for k in e.keywords}
        if "out" in named_args or None in named_args:
            return None
        args = list(e.args)
        if any(type(a).__name__ == "Starred" for a in args):
            args = args[: [type(a).__name__ for a in args].index("Starred")]
        exprs = [e.func.value, *args] if method else args
        if not exprs and "input" in named_args:
            exprs = [named_args["input"]]
        kinds = [self.quietly(a, env) for a in exprs]
        first = kinds[0].of if kinds and kinds[0] is not None and kinds[0].tag == "array" else None
        if method and name in CONVERTS:
            return frozenset({CONVERTS[name]})
        if method and name in ("to", "type", "view"):  # x.view(torch.uint8)
            return self.converted(first, e, args, named_args, env)
        if "dtype" in named_args:
            return self.dtype(named_args["dtype"], env)
        if not method and name in MAKES:
            return self.default
        if not method and name in MAKES_LONG:
            return LONG
        if not method and name in ("arange", "full", "tensor", "as_tensor"):
            return self.literal(name, exprs, kinds, named_args)
        if name == "cross_entropy":
            target = args[1] if len(args) > 1 else named_args.get("target")
            self.of_target(e, target, env)
        if name == "one_hot":
            self.wanted_dtypes(q, name, method, e, args, named_args, env)
            return LONG
        if not self.wanted_dtypes(q, name, method, e, args, named_args, env):
            return None
        if method and name in GRADIENTS and first is not None and not first & (FLOATS | COMPLEX):
            self.refuse(e, exprs[0], first, "only floats have gradients")
            return None
        if name in KEEPS:
            return first
        if name in COMPARES:
            return BOOL
        if name in ("cat", "concat", "stack", "hstack", "vstack") and args:
            return self.of_items(args[0], env)
        if name == "where" and len(kinds) == 3:
            return self.both(kinds[1], kinds[2])
        if name == "embedding" and len(kinds) > 1:
            return kinds[1].of if kinds[1] is not None and kinds[1].tag == "array" else None
        second = kinds[1] if len(kinds) > 1 else None
        if (name in PRODUCTS or name == "linear") and second is not None:
            return self.product(e, exprs[0], kinds[0], exprs[1], second, f"`{name}`")
        if name in JOINS | DIVIDES and len(kinds) > 1 and "loss" not in name:
            if name in ("sub", "subtract", "rsub") and self.subtracts_bools(e, exprs, kinds):
                return None
            both = self.both(kinds[0], second)
            return divided(both) if name in DIVIDES and not rounds(e) else both
        if name in ("mse_loss", "l1_loss", "smooth_l1_loss") and len(kinds) > 1:
            return self.loss(e, name, exprs, kinds)
        if name == "einsum":
            arrays = [(x, k) for x, k in zip(exprs, kinds) if k is None or k.tag == "array"]
            if len(arrays) != 2:
                return None
            return self.product(e, *arrays[0], *arrays[1], "`einsum`")
        if name == "cross_entropy" and first is not None and not first & FLOATS:
            self.refuse(e, exprs[0], first, "`cross_entropy` takes logits, which are floats")
            return None
        if name in ("cross_entropy", "nll_loss", "scaled_dot_product_attention"):
            return first
        if name.startswith("clamp") or name == "clip":
            return first if first is not None and first <= FLOATS else None
        works, gives = self.table.gives(q, first)
        if not works:
            self.refuse(e, exprs[0], first, f"`{name}` takes {self.accepted(q)}")
        others = any(k is None or k.tag == "array" for k in kinds[1:])
        return None if others and gives is not None and len(gives) > 1 else gives

    def loss(self, e, name: str, exprs, kinds) -> Elements:
        """The mean of a difference, of which one must be floats."""
        out = self.both(*kinds[:2])
        if name == "l1_loss" and self.subtracts_bools(e, exprs, kinds):
            return None
        if out is not None and not out & (FLOATS | COMPLEX):
            self.refuse(e, exprs[0], out, f"`{name}` takes floats")
            return None
        return out

    def of_target(self, e, target, env) -> None:
        """Notes whether a cross_entropy's target is the probability of each
        class, which is so if it's of floats, for the translator."""
        k = None if target is None else self.quietly(target, env)
        if k is not None and k.tag == "array" and k.of is not None:
            at = (e.lineno, e.col_offset)
            self.probabilities[at] = k.of <= FLOATS and self.probabilities.get(at, True)

    def accepted(self, q: str) -> str:
        row = self.table.rows[q]
        parts = [x for x, at in (("bools", [0]), ("ints", [1, 2]), ("floats", [3, 4]))
                 if any(row[i] != "!" for i in at)]  # fmt: skip
        return "an array of " + " or ".join(parts)

    def converted(self, first: Elements, e, args, named_args, env) -> Elements:
        """x.to(...)"""
        if "other" in named_args:
            return None
        if "dtype" in named_args:
            return self.dtype(named_args["dtype"], env)
        for a in args:
            k = self.quietly(a, env)
            if k is None:
                if len(args) > 1 and last(e.func) == "view":
                    continue  # only sizes
                # a device, by most names it's given
                if type(a).__name__ == "Name" and "device" in a.id:
                    continue
                if type(a).__name__ == "Attribute" and "device" in a.attr:
                    continue
                return None
            if k.tag == "array":
                return k.of
            if k.tag in ("number", "shape", "tuple", "list"):
                continue
            if k.tag == "class" or k.tag == "object" and k.name == "torch.dtype":
                return self.dtype(a, env)
            if k.tag == "string" and (k.of is None or "Tensor" in k.of):
                return None
        return first

    def literal(self, name: str, exprs, kinds, named_args) -> Elements:
        """torch.arange(10), torch.full(size, 0.5) and torch.tensor([1, 2])."""
        if name == "full":
            exprs, kinds = exprs[1:2], kinds[1:2]
            if not exprs:
                return None
        if name == "arange" and {"start", "end", "step"} & named_args.keys():
            return None
        values: list = []
        for x, k in zip(exprs[:1] if name.endswith("tensor") else exprs, kinds):
            if name.endswith("tensor") and k is not None and k.tag == "array":
                return k.of
            values += constants(x) if k is None or k.of is None else [k.of]
        if not values or None in values or any(isinstance(v, (tuple, str)) for v in values):
            return LONG | DEFAULT if name == "arange" and self.default else None
        if any(isinstance(v, float) for v in values):
            return self.default
        if name != "arange" and all(isinstance(v, bool) for v in values):
            return BOOL
        return LONG

    def wanted_dtypes(self, q: str, name: str, method: bool, e, args, named_args, env) -> bool:
        """Whether an index, a mask or a target has a dtype that it may have."""
        want = FUNCTIONS_WANT.get(q)
        if want is None and name in WANTS:
            place, arg, right = WANTS[name]
            want = (place if method else place + 1, arg, right)
        return want is None or self.has_dtype(want, name, e, args, named_args, env)

    def has_dtype(self, want, name: str, e, args, named_args, env) -> bool:
        place, arg, right = want
        x = args[place] if place < len(args) else named_args.get(arg)
        k = None if x is None else self.quietly(x, env)
        if k is None or k.tag != "array" or k.of is None or k.of & right:
            return True
        takes = "int64" if "int64" in right else "bools" if "bool" in right else said(right)
        self.refuse(e, x, k.of, f"`{name}` takes {takes} for `{arg}`")
        return False

    def of_items(self, e, env) -> Elements:
        if type(e).__name__ in ("ListComp", "GeneratorExp"):
            k = self.comprehension(e, env)
            return k.of if k is not None and k.tag == "array" else None
        if type(e).__name__ not in ("List", "Tuple") or not e.elts:
            return None
        kinds = [self.quietly(x, env) for x in e.elts]
        if any(k is None or k.tag != "array" for k in kinds):
            return None
        out = kinds[0].of
        for k in kinds[1:]:
            out = joined(out, k.of)
        return out

    # ---- operators ----

    def both(self, a, b) -> Elements:
        """What two arrays, or an array and a number, are converted to."""
        if a is None or b is None or "array" not in (a.tag, b.tag):
            return None
        if a.tag == b.tag:
            return joined(a.of, b.of)
        x, n = (a, b) if a.tag == "array" else (b, a)
        if n.tag != "number" or x.of is None:
            return None
        return frozenset().union(*(with_number(d, n.of) for d in x.of))

    def subtracts_bools(self, e, exprs, kinds) -> bool:
        for x, k in zip(exprs[:2], kinds):
            if k is not None and k.tag == "array" and k.of == BOOL:
                self.refuse(e, x, k.of, "`-` doesn't take bools (`~x` is the opposite of a mask)")
                return True
        return False

    def product(self, e, x, a, y, b, what: str) -> Elements:
        """x @ y, whose arrays must have the same dtype."""
        if a is None or b is None or {a.tag, b.tag} != {"array"} or None in (a.of, b.of):
            return None
        if not a.of & b.of:
            if not self.mixed:
                self.wrong(
                    e,
                    f"{what} takes arrays of one dtype: {self.shown(x)} is an array of "
                    f"{said(a.of)}, and {self.shown(y)} of {said(b.of)}",
                )
            return None
        return a.of & b.of

    def arithmetic(self, e, symbol: str, left, a, right, b) -> Elements:
        """x + y, where one is an array and the other is too or is a number."""
        if symbol == "@":
            return self.product(e, left, a, right, b, "`@`")
        if symbol == "-" and self.subtracts_bools(e, [left, right], [a, b]):
            return None
        out = self.both(a, b)
        if symbol in ("&", "|", "^", "<<", ">>"):
            for x, k in ((left, a), (right, b)):
                if k.tag == "array" and k.of is not None and k.of <= FLOATS:
                    self.refuse(e, x, k.of, f"`{symbol}` takes bools or ints")
                    return None
        out = divided(out) if symbol == "/" else out
        if type(e).__name__ == "AugAssign" and a.tag == "array":
            if out and a.of and min(map(rank, out)) > max(map(rank, a.of)):
                self.wrong(
                    e,
                    f"`{symbol}=` can't change {self.shown(left)}, an array of {said(a.of)}, "
                    f"to one of {said(out)}",
                )
            return a.of
        return out

    # ---- networks ----

    def through(self, net, x: Elements) -> tuple[str | None, Elements]:
        """What a network of torch.nn refuses about an input of some dtypes, if
        it does, and the dtypes of what it gives."""
        short = net.name.rpartition(".")[2]
        if short == "Sequential":
            for part in net.of or ():
                if part is None or part.tag != "network" or part.node is not None:
                    return None, None
                why, x = self.through(part, x)
                if why is not None:
                    return why, None
            return None, x if net.of else None
        if short in UNCHANGED:
            return None, x
        if short in ("Embedding", "EmbeddingBag"):
            right = NETWORKS_WANT[net.name][2]
            if x is not None and not x & right:
                return f"an `{short}` takes int64", None
            return None, None if self.converts or self.mixed else self.default
        if short in SAME_AS:
            q = f"torch.nn.functional.{SAME_AS[short]}"
            works, out = self.table.gives(q, x)
            article = "an" if short[0] in "AEIO" else "a"
            return None if works else f"{article} `{short}` takes {self.accepted(q)}", out
        if short in WEIGHTED | NORMALISES and x is not None:
            article = "an" if short[:2] in ("LS", "RN", "RM") else "a"
            if not x & (FLOATS | COMPLEX):
                return f"{article} `{short}` takes floats", None
            known = self.default == DEFAULT and not (self.converts or self.mixed)
            if short in WEIGHTED and known and not x & (DEFAULT | COMPLEX):
                return f"the weights of {article} `{short}` are float32", None
            return None, x
        return None, None


def constants(e) -> list:
    """The numbers in a list that's written out. None is anything else."""
    kind = type(e).__name__
    if kind in ("List", "Tuple"):
        return [v for x in e.elts for v in constants(x)]
    if kind == "UnaryOp" and type(e.op).__name__ == "USub":
        return constants(e.operand)
    if kind == "Constant" and isinstance(e.value, (int, float)):
        return [e.value]
    return [None]
