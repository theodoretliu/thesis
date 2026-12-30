"""torchvision's datasets, whose items have shapes that are known.

    transform = transforms.Compose([transforms.ToTensor(), transforms.Normalize((0.5,), (0.5,))])
    train = datasets.MNIST("data", train=True, transform=transform)
    for images, labels in DataLoader(train, batch_size=64): ...

MNIST's images are 1x28x28, and its transforms say what becomes of them. So the call is
rewritten to make one of a dataset class that's added to the file, and checked like one
that the file defines (see datasets.py):

    class MNIST(torch.utils.data.Dataset):
        def __len__(self): return 60000
        def __getitem__(self, i: int) -> tuple[Float[Tensor, "1 28 28"], int]: ...

What isn't known is left as it is. The arguments of a loader are often in a dict,
DataLoader(train, **options), which is put in the call.
"""

from __future__ import annotations

import ast
import copy
import re
from collections.abc import Iterator
from dataclasses import dataclass, replace

DATASETS = "torchvision.datasets."
TRANSFORMS = "torchvision.transforms."
LOADERS = ("torch.utils.data.DataLoader", "torch.utils.data.dataloader.DataLoader")
COMMON = ["root", "train", "transform", "target_transform", "download"]
MNIST = ((1, 28, 28), (60000, 10000), COMMON)
CIFAR = ((3, 32, 32), (50000, 10000), COMMON)
# the shape of an image, how many there are to train and to test with, and the parameters
KNOWN = {
    "MNIST": MNIST,
    "FashionMNIST": MNIST,
    "KMNIST": MNIST,
    "CIFAR10": CIFAR,
    "CIFAR100": CIFAR,
    "ImageFolder": ((3, None, None), None, ["root", "transform", "target_transform"]),
    "FakeData": (
        None,
        None,
        ["size", "image_size", "num_classes", "transform", "target_transform", "random_offset"],
    ),
}
# those that give an image of the size they're given
KEEP = {
    "ColorJitter", "GaussianBlur", "RandomAffine", "RandomErasing", "RandomGrayscale",
    "RandomHorizontalFlip", "RandomInvert", "RandomPerspective", "RandomVerticalFlip",
}  # fmt: skip
TENSORS_ONLY = {"Normalize", "RandomErasing"}
# what a loader takes that says nothing of its batches
HARMLESS = {
    "multiprocessing_context", "num_workers", "persistent_workers", "pin_memory",
    "pin_memory_device", "prefetch_factor", "shuffle", "timeout", "worker_init_fn",
}  # fmt: skip
PREFIX = "(torchvision) "


class Unknown(Exception):
    pass


@dataclass(frozen=True)
class Image:
    channels: int
    height: int | None
    width: int | None
    tensor: bool = False


class Scope:
    """The statements of the file's top level, or of a function in it."""

    def __init__(self, node: ast.Module | ast.FunctionDef, outer: Scope | None):
        self.node, self.outer = node, outer
        self.values: dict[str, list[ast.expr | None]] = {}
        a = node.args if isinstance(node, ast.FunctionDef) else None
        for p in [] if a is None else [*a.posonlyargs, *a.args, *a.kwonlyargs, a.vararg, a.kwarg]:
            if p is not None:
                self.values[p.arg] = [None]
        plain = set()
        for n in within(node):
            if isinstance(n, ast.Assign) and len(n.targets) == 1:
                if isinstance(n.targets[0], ast.Name):
                    plain.add(id(n.targets[0]))
                    self.values.setdefault(n.targets[0].id, []).append(n.value)
        for n in within(node):
            if isinstance(n, ast.Name) and is_store(n) and id(n) not in plain:
                self.values.setdefault(n.id, []).append(None)

    def value(self, e: ast.expr) -> ast.expr:
        """What a name that's assigned once is, or anything else itself."""
        scope: Scope | None = self
        for _ in range(8):
            if not isinstance(e, ast.Name):
                return e
            while scope is not None and e.id not in scope.values:
                scope = scope.outer
            if scope is None or len(scope.values[e.id]) != 1 or scope.values[e.id][0] is None:
                raise Unknown
            e = scope.values[e.id][0]
        raise Unknown

    def number(self, e: ast.expr | None) -> int:
        e = None if e is None else self.value(e)
        if isinstance(e, ast.Constant) and type(e.value) is int and e.value > 0:
            return e.value
        raise Unknown

    def items(self, e: ast.expr | None) -> list[ast.expr]:
        e = None if e is None else self.value(e)
        if isinstance(e, ast.BinOp) and isinstance(e.op, ast.Mult):  # (0.5,) * 3
            n = self.number(e.right)
            if n > 8:
                raise Unknown
            return self.items(e.left) * n
        if not isinstance(e, (ast.Tuple, ast.List)):
            raise Unknown
        if any(isinstance(x, ast.Starred) for x in e.elts):
            raise Unknown
        return e.elts


def within(node: ast.AST) -> Iterator[ast.AST]:
    """What's in a scope, without the functions and classes in it."""
    for n in ast.iter_child_nodes(node):
        yield n
        if not isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef, ast.Lambda)):
            yield from within(n)


def is_store(n: ast.Name) -> bool:
    return not isinstance(n.ctx, ast.Load)


class Vision:
    def __init__(self, tree: ast.Module):
        self.tree = tree
        self.names: dict[str, str] = {}
        self.made: dict[tuple, ast.ClassDef] = {}
        self.wrong: list[tuple[ast.expr, str]] = []
        for n in ast.walk(tree):
            if isinstance(n, ast.Import):
                for a in n.names:
                    root = a.name.split(".")[0]
                    self.names[a.asname or root] = a.name if a.asname else root
            elif isinstance(n, ast.ImportFrom) and n.module and not n.level:
                for a in n.names:
                    self.names[a.asname or a.name] = f"{n.module}.{a.name}"

    def qualname(self, e: ast.expr) -> str:
        parts = []
        while isinstance(e, ast.Attribute):
            parts.append(e.attr)
            e = e.value
        if not isinstance(e, ast.Name) or e.id not in self.names:
            return ""
        return ".".join([self.names[e.id], *reversed(parts)])

    # ---- datasets ----

    def dataset(self, e: ast.Call, scope: Scope) -> ast.Call | None:
        name = self.qualname(e.func)
        if not name.startswith(DATASETS) or name[len(DATASETS) :] not in KNOWN:
            return None
        name = name[len(DATASETS) :]
        shape, counts, params = KNOWN[name]
        given = arguments(e, params)
        if given.get("target_transform") is not None:
            raise Unknown
        count = None
        if name == "FakeData":
            shape = (3, 224, 224)
            if "image_size" in given:
                shape = tuple(scope.number(x) for x in scope.items(given["image_size"]))
            if len(shape) != 3:
                raise Unknown
            count = scope.number(given["size"]) if "size" in given else 1000
        elif counts is not None:
            train = given.get("train", ast.Constant(True))
            if isinstance(train, ast.Constant) and isinstance(train.value, bool):
                count = counts[0 if train.value else 1]
        if "transform" not in given:
            raise Unknown
        image = self.after(given["transform"], Image(*shape), scope)
        if not image.tensor or image.height is None or image.width is None:
            raise Unknown  # a loader can't stack them
        key = (name, image, count)
        if key not in self.made:
            self.made[key] = self.class_for(f"{PREFIX}{name} {len(self.made) + 1}", image, count)
        made = ast.copy_location(ast.Name(self.made[key].name, ast.Load()), e)
        call = ast.copy_location(ast.Call(made, [], []), e)
        call.shown = ast.unparse(e)
        return call

    def class_for(self, name: str, image: Image, count: int | None) -> ast.ClassDef:
        shape = f"{image.channels} {image.height} {image.width}"
        length = "" if count is None else f"    def __len__(self): return {count}\n"
        made = ast.parse(
            f"class New(torch.utils.data.Dataset):\n{length}"
            f"    def __getitem__(self, i: int) -> "
            f"tuple[jaxtyping.Float[torch.Tensor, '{shape}'], int]:\n"
            f"        return torch.zeros({shape.replace(' ', ', ')}), 0\n"
        ).body[0]
        made.name = name
        for f in made.body:
            f.added = True
        return made

    # ---- transforms ----

    def after(self, e: ast.expr, image: Image, scope: Scope) -> Image:
        """What a transform makes of an image."""
        e = scope.value(e)
        name = self.qualname(e.func) if isinstance(e, ast.Call) else ""
        if not name.startswith(TRANSFORMS):
            raise Unknown
        name = name[len(TRANSFORMS) :]
        if name == "Compose":
            for x in scope.items(arguments(e, ["transforms"]).get("transforms")):
                image = self.after(x, image, scope)
            return image
        if name in TENSORS_ONLY and not image.tensor:
            raise Unknown
        if name == "RandomRotation":
            arguments(e, ["degrees", "interpolation"])  # with expand, it may grow
            return image
        if name in KEEP:
            return image
        if name == "ToTensor" and not image.tensor:
            return replace(image, tensor=True)
        if name == "Normalize":
            given = arguments(e, ["mean", "std", "inplace"])
            for what in ("mean", "std"):
                n = len(scope.items(given.get(what)))
                if n not in (1, image.channels):
                    self.wrong.append(
                        (
                            e,
                            f"`{ast.unparse(e)}` has {n} numbers for `{what}`, and the images "
                            f"have {image.channels} channel{'s' * (image.channels != 1)}",
                        )
                    )
                    raise Unknown
            return image
        if name == "Grayscale":
            given = arguments(e, ["num_output_channels"])
            n = given.get("num_output_channels")
            return replace(image, channels=1 if n is None else scope.number(n))
        if name == "Pad":
            given = arguments(e, ["padding", "fill", "padding_mode"])
            by = 2 * scope.number(given.get("padding"))
            height, width = (None if n is None else n + by for n in (image.height, image.width))
            return replace(image, height=height, width=width)
        if name in ("Resize", "CenterCrop", "RandomCrop", "RandomResizedCrop"):
            return self.sized(name, e, image, scope)
        raise Unknown

    def sized(self, name: str, e: ast.Call, image: Image, scope: Scope) -> Image:
        rest = {
            "Resize": ["interpolation", "max_size", "antialias"],
            "CenterCrop": [],
            "RandomCrop": ["padding", "pad_if_needed", "fill", "padding_mode"],
            "RandomResizedCrop": ["scale", "ratio", "interpolation", "antialias"],
        }[name]
        given = arguments(e, ["size", *rest])
        if "max_size" in given:
            raise Unknown
        size = scope.value(given["size"]) if "size" in given else None
        if isinstance(size, (ast.Tuple, ast.List)) and len(size.elts) == 2:
            height, width = (scope.number(x) for x in scope.items(size))
        else:
            height = width = scope.number(size)
            if name == "Resize":  # that's the shorter side
                if image.height is None or image.width is None:
                    return replace(image, height=None, width=None)
                short = min(image.height, image.width)
                height, width = (int(height * n / short) for n in (image.height, image.width))
        if name == "RandomCrop" and "padding" not in given and "pad_if_needed" not in given:
            for has, wants in [(image.height, height), (image.width, width)]:
                if has is None or has < wants:
                    raise Unknown  # it may be too small
        return replace(image, height=height, width=width)

    # ---- loaders ----

    def loader(self, e: ast.Call, scope: Scope) -> None:
        """Puts the arguments that DataLoader(data, **options) has in dicts in the call."""
        if self.qualname(e.func) not in LOADERS:
            return
        for k in [k for k in e.keywords if k.arg is None]:
            always, sometimes = self.options(k.value, scope)
            if sometimes - HARMLESS or always.keys() & {x.arg for x in e.keywords}:
                raise Unknown
            new = [
                ast.copy_location(ast.keyword(name, copy.deepcopy(value)), k)
                for name, value in always.items()
                if name not in sometimes
            ]
            i = e.keywords.index(k)
            e.keywords[i : i + 1] = new

    def options(self, e: ast.expr, scope: Scope) -> tuple[dict[str, ast.expr], set[str]]:
        """What a dict always has, and the keys that it may be given or have changed."""
        if isinstance(e, ast.Dict):
            out = {}
            for k, v in zip(e.keys, e.values):
                if not isinstance(k, ast.Constant) or not isinstance(k.value, str):
                    raise Unknown
                out[k.value] = v
            return out, set()
        if isinstance(e, ast.IfExp):
            (a, x), (b, y) = self.options(e.body, scope), self.options(e.orelse, scope)
            same = {k: v for k, v in a.items() if k in b and ast.dump(v) == ast.dump(b[k])}
            return same, x | y | ((a.keys() | b.keys()) - same.keys())
        if not isinstance(e, ast.Name) or e.id not in scope.values:
            raise Unknown
        values = scope.values[e.id]
        if None in values:
            raise Unknown
        always, sometimes = self.options(values[0], scope)
        for v in values[1:]:
            also, maybe = self.options(v, scope)
            sometimes |= also.keys() | maybe | always.keys()
        reads = 0
        for n in within(scope.node):
            if isinstance(n, ast.keyword) and n.arg is None and is_name(n.value, e.id):
                reads += 1
            elif isinstance(n, ast.Call) and is_update(n, e.id):
                reads += 1
                also, maybe = self.options(n.args[0], scope) if n.args else ({}, set())
                sometimes |= also.keys() | maybe | {k.arg or "" for k in n.keywords}
            elif isinstance(n, ast.Subscript) and is_name(n.value, e.id):
                if not isinstance(n.slice, ast.Constant):
                    raise Unknown
                reads += 1
                if not isinstance(n.ctx, ast.Load):
                    sometimes.add(n.slice.value)
            elif isinstance(n, ast.Call) and any(is_name(a, e.id) for a in n.args):
                if not (isinstance(n.func, ast.Attribute) and n.func.attr == "update"):
                    raise Unknown
                reads += 1
        if reads != sum(is_name(n, e.id) and not is_store(n) for n in ast.walk(scope.node)):
            raise Unknown  # something else may change it
        return always, sometimes

    # ---- the file ----

    def rewrite(self) -> None:
        self.scope(self.tree, None)
        if not self.made:
            return
        at = 0
        while at < len(self.tree.body) and (
            isinstance(s := self.tree.body[at], ast.Expr)
            and isinstance(s.value, ast.Constant)
            or isinstance(s, ast.ImportFrom)
            and s.module == "__future__"
        ):
            at += 1
        new = [*ast.parse("import torch.utils.data\nimport jaxtyping").body, *self.made.values()]
        line = self.tree.body[at].lineno
        for n in (n for s in new for n in ast.walk(s)):
            if hasattr(n, "lineno"):
                n.lineno = n.end_lineno = line
        self.tree.body[at:at] = new

    def scope(self, node: ast.Module | ast.FunctionDef, outer: Scope | None) -> None:
        scope = Scope(node, outer)
        used = set()
        for n in list(within(node)):
            if isinstance(n, ast.Call):
                try:
                    before = {x.id for x in ast.walk(n) if isinstance(x, ast.Name)}
                    self.loader(n, scope)
                    new = self.dataset(n, scope)
                except Unknown:
                    continue
                if new is not None:
                    n.func, n.args, n.keywords, n.shown = new.func, [], [], new.shown
                used |= before - {x.id for x in ast.walk(n) if isinstance(x, ast.Name)}
        self.drop(node, used & scope.values.keys())
        for n in within(node):
            if isinstance(n, ast.FunctionDef):
                self.scope(n, scope)

    def drop(self, node: ast.AST, names: set[str]) -> None:
        """Drops what's only there for what was rewritten."""
        while True:
            read = [n.id for n in ast.walk(node) if isinstance(n, ast.Name) and not is_store(n)]
            updates = [n for n in ast.walk(node) if isinstance(n, ast.Expr)]
            for name in names:
                mine = [s for s in updates if is_update(s.value, name)]
                if read.count(name) == len(mine):
                    break
            else:
                return
            names = names - {name}
            for s in ast.walk(node):
                for field in ("body", "orelse", "finalbody"):
                    stmts = getattr(s, field, None)
                    if not isinstance(stmts, list):
                        continue
                    for i, x in enumerate(stmts):
                        if x in mine or (
                            isinstance(x, ast.Assign)
                            and len(x.targets) == 1
                            and is_name(x.targets[0], name)
                        ):
                            stmts[i] = ast.copy_location(ast.Pass(), x)
                            inner = {n.id for n in ast.walk(x) if isinstance(n, ast.Name)}
                            names |= {
                                n
                                for n in inner - {name}
                                if n not in self.names and self.only_options(node, n)
                            }

    def only_options(self, node: ast.AST, name: str) -> bool:
        """Whether a name is only given dicts or transforms, that it's safe to drop."""
        values = [
            s.value
            for s in ast.walk(node)
            if isinstance(s, ast.Assign) and any(is_name(t, name) for t in s.targets)
        ]
        return bool(values) and all(
            isinstance(v, ast.Dict)
            or (isinstance(v, ast.Call) and self.qualname(v.func).startswith(TRANSFORMS))
            for v in values
        )


def is_name(e: ast.AST, name: str) -> bool:
    return isinstance(e, ast.Name) and e.id == name


def is_update(e: ast.expr, name: str) -> bool:
    return (
        isinstance(e, ast.Call)
        and isinstance(e.func, ast.Attribute)
        and e.func.attr == "update"
        and is_name(e.func.value, name)
    )


def arguments(e: ast.Call, params: list[str]) -> dict[str, ast.expr]:
    """What a call gives each parameter, but for None."""
    if any(isinstance(a, ast.Starred) for a in e.args) or len(e.args) > len(params):
        raise Unknown
    given = dict(zip(params, e.args))
    for k in e.keywords:
        if k.arg not in params or k.arg in given:
            raise Unknown
        given[k.arg] = k.value
    none = {k for k, v in given.items() if isinstance(v, ast.Constant) and v.value is None}
    return {k: v for k, v in given.items() if k not in none}


def said(message: str) -> str:
    """A message without the marks of the classes that are added."""
    return re.sub(r"\(torchvision\) (\w+) \d+", r"\1", message)


def with_datasets(tree: ast.Module) -> list[tuple[ast.expr, str]]:
    """Rewrites the file, and gives what's wrong with its transforms."""
    v = Vision(tree)
    if any(x.split(".")[0] in ("torchvision", "torch") for x in v.names.values()):
        v.rewrite()
    return v.wrong
