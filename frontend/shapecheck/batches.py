"""Datasets and loaders: torch.utils.data's TensorDataset and DataLoader.

    data = TensorDataset(images, labels)
    for x, y in DataLoader(data, batch_size=64, shuffle=True):

A dataset is the arrays that its items are taken from, and a loader is a dataset
with a batch size. The arrays are given names of their own when it's made, since the
code may give theirs to others later. Each batch has the size asked for, except that
the last has what's left: its size is only known if it divides the dataset's, or with
drop_last=True. So code that relies on the size of a batch is an error if the last
one could be smaller.

What a loader gives for another kind of dataset, like torchvision's, isn't known.
"""

from __future__ import annotations

import ast
import copy
from dataclasses import dataclass, replace

from . import ir, training
from .dtypes import NUMBER
from .ir import Json
from .signatures import FrontendError, Mistake

DATA = "torch.utils.data."
LOADER = (
    "dataset! batch_size shuffle sampler batch_sampler num_workers collate_fn pin_memory "
    "drop_last timeout worker_init_fn multiprocessing_context generator prefetch_factor* "
    "persistent_workers* pin_memory_device* in_order*"
).split()
CONSTRUCTORS = {
    DATA + "DataLoader": LOADER,
    DATA + "Subset": ["dataset!", "indices!"],
    DATA + "random_split": ["dataset!", "lengths!", "generator"],
}
# progress bars, which give what they're given
BARS = {"tqdm.tqdm", "tqdm.auto.tqdm", "tqdm.notebook.tqdm", "tqdm.std.tqdm"}

SHOWN = {
    "data_batch": " (whose last batch may be smaller)",
    "data_batches": " of a DataLoader",
    "data_full_batches": " of a DataLoader with drop_last",
    "data_lengths": " (the lengths)",
    "data_like": " (the other arrays)",
    "data_some": " (a part)",
}


@dataclass(frozen=True)
class Data:
    """A dataset, or a loader if it has a size."""

    arrays: tuple[str, ...]  # their names
    size: str | None = None
    full: bool = False  # whether every batch has that size
    alone: bool = False  # it's one array, and an item isn't a tuple


class Batches:
    """The part of Translator that knows datasets and loaders."""

    def helper(self, name: str, shown: str, args: list[Json], e: ast.AST) -> Json:
        """A call to one of the stubs for datasets, shown as the user's call."""
        shown += SHOWN.get(name, "")  # each stub needs a name of its own
        callee = replace(self.stubs.functions[f"builtins.{name}"], name=shown)
        named = [("the dataset" if i == 0 else "x", a) for i, a in enumerate(args)]
        return self.stub_call(callee, named, {}, e)

    def named(self, what: str, t: Json, e: ast.expr, kind=None) -> str:
        """Give a term a name that the code can't use."""
        if self.before is None:
            raise FrontendError(f"a dataset can't be made here: `{ast.unparse(e)}`", e)
        name = f"({what})"
        while name in self.taken:
            name = name[:-1] + "')"
        self.taken.add(name)
        self.before.append(ir.At(e.lineno, self.text(e), ir.Let(name, t)))
        self.locals[name] = name
        self.dtypes[name] = kind
        return name

    def progress(self, e: ast.expr) -> ast.expr:
        """What tqdm(xs, ...) goes over."""
        while isinstance(e, ast.Call) and self.qualname(e.func) in BARS and e.args:
            e = e.args[0]
        return e

    def dataset(self, e: ast.expr) -> Data | None:
        """The dataset or loader that e is, if it's one. A call that makes one
        is checked."""
        e = self.progress(e)
        if isinstance(e, ast.Name):
            return self.data.get(e.id)
        if isinstance(e, ast.Attribute) and e.attr == "dataset":
            on = self.dataset(e.value)
            return None if on is None or on.size is None else Data(on.arrays, alone=on.alone)
        if not isinstance(e, ast.Call):
            return None
        q = self.qualname(e.func)
        if q == DATA + "TensorDataset":
            return self.tensor_dataset(e)
        if q not in CONSTRUCTORS or q.endswith("random_split"):
            return None
        given = self.data_arguments(q, e)
        data = self.dataset(given["dataset"])
        if q.endswith("Subset"):
            return None if data is None else self.each(data, "data_some", [], e)
        if data is None:
            data = self.array_dataset(given["dataset"])
        if data is None or data.size is not None:
            raise FrontendError(
                f"what `{ast.unparse(given['dataset'])}` gives isn't known: only a "
                "`TensorDataset` is supported",
                e,
            )
        return self.loader(data, given, e)

    def data_arguments(self, q: str, e: ast.Call) -> dict[str, ast.expr]:
        given, problem = training.arguments(CONSTRUCTORS[q], e)
        if problem:
            wrong = FrontendError if "aren't supported" in problem else Mistake
            raise wrong(f"`{q}` doesn't take these arguments: {problem}", e)
        return given

    def array_dataset(self, e: ast.expr) -> Data | None:
        """An array that's given as a dataset, whose items are its rows."""
        if not (isinstance(e, ast.Name) and e.id in self.locals):
            return None
        if self.list_local(e) is not None:
            return None
        return Data((self.named("the data", self.term(e), e, self.dtype(e)),), alone=True)

    def tensor_dataset(self, e: ast.Call) -> Data:
        if e.keywords or not e.args or any(isinstance(a, ast.Starred) for a in e.args):
            raise FrontendError("a `TensorDataset` is only supported of arrays", e)
        names: list[str] = []
        for i, a in enumerate(e.args):
            t = self.term(a)
            if names:
                t = self.helper("data_with", f"{DATA}TensorDataset", [ir.Var(names[0]), t], e)
            names.append(self.named(f"array {i} of the data", t, e, self.dtype(a)))
        return Data(tuple(names))

    def loader(self, data: Data, given: dict[str, ast.expr], e: ast.Call) -> Data:
        for option in ("batch_sampler", "collate_fn"):
            if option in given and not is_constant(given[option], None):
                raise FrontendError(f"a `DataLoader` with a `{option}` isn't supported", e)
        size = given.get("batch_size", ast.Constant(1))
        if is_constant(size, None):
            raise FrontendError("a `DataLoader` without a batch size isn't supported", e)
        t = self.helper("data_size", f"{DATA}DataLoader", [self.term(size)], e)
        name = self.named("the batch size", t, e, NUMBER)
        sampler = given.get("sampler")
        if sampler is not None and not is_constant(sampler, None):
            data = self.each(data, "data_some", [], e)  # it may leave some out
        full = is_constant(given.get("drop_last"), True)
        return replace(data, size=name, full=full)

    def each(self, data: Data, helper: str, args: list[Json], e: ast.expr) -> Data:
        """The dataset whose arrays are what a helper makes of data's."""
        first = None
        names = []
        for i, a in enumerate(data.arrays):
            if first is None:
                t = self.helper(helper, ast.unparse(e.func), [ir.Var(a), *args], e)
            else:
                t = self.helper("data_like", ast.unparse(e.func), [ir.Var(first), ir.Var(a)], e)
            names.append(self.named(f"array {i} of the data", t, e, self.dtypes.get(a)))
            first = first or names[0]
        return Data(tuple(names), alone=data.alone)

    def random_split(self, e: ast.expr, n: int) -> list[Data] | None:
        """The parts that random_split(data, [900, 100]) gives."""
        q = self.qualname(e.func) if isinstance(e, ast.Call) else None
        if q != DATA + "random_split":
            return None
        given = self.data_arguments(q, e)
        data, lengths = self.dataset(given["dataset"]), given["lengths"]
        if data is None or data.size is not None:
            return None
        written = isinstance(lengths, (ast.List, ast.Tuple))
        if not written or any(isinstance(x, ast.Starred) for x in lengths.elts):
            return [self.each(data, "data_some", [], e) for _ in range(n)]
        if len(lengths.elts) != n:
            raise Mistake(f"`random_split` gives {len(lengths.elts)} parts here, not {n}", e)
        if not all(self.is_whole(x) for x in lengths.elts):
            # fractions, or they may be
            return [self.each(data, "data_some", [], e) for _ in range(n)]
        terms = [self.term(x) for x in lengths.elts]
        total = terms[0]
        for t in terms[1:]:
            args = [("a", total), ("b", t)]
            total = self.stub_call(self.stubs.functions["operator.add"], args, {}, e)
        check = self.helper("data_lengths", q, [ir.Var(data.arrays[0]), total], e)
        self.named("the lengths", check, e)
        return [self.each(data, "data_part", [t], e) for t in terms]

    def is_whole(self, e: ast.expr) -> bool:
        """Whether e is known to be an int, and not a float."""
        if isinstance(e, ast.Constant):
            return type(e.value) is int
        if isinstance(e, ast.BinOp) and isinstance(
            e.op, (ast.Add, ast.Sub, ast.Mult, ast.FloorDiv)
        ):
            return self.is_whole(e.left) and self.is_whole(e.right)
        if isinstance(e, ast.Call):
            return self.is_builtin(e.func, "len") or self.is_builtin(e.func, "int")
        return isinstance(e, ast.Name) and self.dtypes.get(e.id) == NUMBER

    def data_length(self, data: Data, e: ast.expr) -> Json:
        """len(data): how many items, or batches."""
        first = ir.Var(data.arrays[0])
        if data.size is None:
            return self.stub_call(self.stubs.functions["builtins.len"], [("x", first)], {}, e)
        helper = "data_full_batches" if data.full else "data_batches"
        return self.helper(helper, "len", [first, ir.Var(data.size)], e)

    def batch(self, data: Data, targets: list[ast.expr], e: ast.AST) -> list[Json]:
        """The statements that give targets one of a loader's batches."""
        count = len(data.arrays)
        if data.alone != (len(targets) == 1 and not isinstance(targets[0], ast.Tuple)):
            what = "an array" if data.alone else "a list of arrays"
            raise FrontendError(f"each batch is {what} here: `{self.text(e)}`", e)
        if not data.alone:
            targets = targets[0].elts
        if not all(isinstance(t, ast.Name) for t in targets):
            raise FrontendError("a batch can only be unpacked into names", e)
        if len(targets) != count:
            arrays = f"{count} array{'s' * (count != 1)}"
            raise Mistake(f"each batch has {arrays}, and {len(targets)} are expected here", e)
        out, first = [], None
        for t, a in zip(targets, data.arrays):
            if first is None:
                helper = "data_full_batch" if data.full else "data_batch"
                value = self.helper(helper, "the DataLoader", [ir.Var(a), ir.Var(data.size)], e)
                first = "(the batch)"
                out.append(ir.At(e.lineno, self.text(e), ir.Let(first, value)))
                value = ir.Var(first)
            else:
                value = self.helper("data_like", "the DataLoader", [ir.Var(first), ir.Var(a)], e)
            out.append(ir.At(e.lineno, self.text(e), ir.Let(self.assign(t.id), value)))
            self.dtypes[t.id] = self.dtypes.get(a)
        return out

    def next_batch(self, e: ast.expr) -> Data | None:
        """The loader of next(iter(loader))."""
        for f in ("next", "iter"):
            if not (isinstance(e, ast.Call) and self.is_builtin(e.func, f)):
                return None
            if len(e.args) != 1 or e.keywords:
                return None
            e = e.args[0]
        data = self.dataset(e)
        return None if data is None or data.size is None else data


def is_constant(e: ast.expr | None, value: object) -> bool:
    return isinstance(e, ast.Constant) and e.value is value


def unpacked(s: ast.For, name: str, count: int) -> tuple[ast.Tuple, list[ast.stmt]] | None:
    """The target and the body of `for batch in loader:`, as if each batch were
    unpacked there: batch[0] and `x, y = batch` are of the arrays. None if the
    body uses batch in another way."""
    names = [f"{name}[{i}]" for i in range(count)]

    class Parts(ast.NodeTransformer):
        whole = False

        def visit_Subscript(self, n: ast.Subscript) -> ast.AST:
            if isinstance(n.value, ast.Name) and n.value.id == name:
                i = n.slice
                if (
                    isinstance(n.ctx, ast.Load)
                    and isinstance(i, ast.Constant)
                    and type(i.value) is int
                    and i.value < count
                ):
                    return ast.copy_location(ast.Name(names[i.value], ast.Load()), n)
            return self.generic_visit(n)

        def visit_Assign(self, n: ast.Assign) -> ast.AST:
            if isinstance(n.value, ast.Name) and n.value.id == name:
                target = n.targets[0]
                if (
                    len(n.targets) == 1
                    and isinstance(target, (ast.Tuple, ast.List))
                    and len(target.elts) == count
                ):
                    parts = [ast.copy_location(ast.Name(x, ast.Load()), n) for x in names]
                    n.value = ast.copy_location(ast.Tuple(parts, ast.Load()), n)
            return self.generic_visit(n)

        def visit_Name(self, n: ast.Name) -> ast.AST:
            self.whole = self.whole or n.id == name
            return n

    parts = Parts()
    body = [parts.visit(copy.deepcopy(x)) for x in s.body]
    if parts.whole:
        return None
    elts = [ast.copy_location(ast.Name(x, ast.Store()), s.target) for x in names]
    return ast.copy_location(ast.Tuple(elts, ast.Store()), s.target), body
