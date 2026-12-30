"""Dataset classes: subclasses of torch.utils.data.Dataset.

    class Blocks(Dataset):
        def __init__(self, data: Int[Tensor, "n"], size: int):
            self.data, self.size = data, size

        def __len__(self):
            return len(self.data) - self.size

        def __getitem__(self, i: int) -> Int[Tensor, "size"]:
            return self.data[i : i + self.size]

They're checked like modules, whose instances are known by the ints that __init__ is
given. A dataset is given arrays too, so the class is rewritten to take their sizes:

    class Blocks(Dataset):
        data: Int[Tensor, "data_n"]

        def __init__(self, data: Int[Tensor, "data_n"], size: int, *, data_n: int): ...

    Blocks(tokens, 8, data_n=tokens.size(0))

__getitem__ is only checked for the indices that a dataset must take, those from 0 to
len(self). A loader gives it all of them.
"""

from __future__ import annotations

import ast
import copy
import re
from collections.abc import Callable
from dataclasses import dataclass, field

from .shapes import tokens

DATASET = "torch.utils.data.Dataset"
# methods that keep an array's shape
KEEP_SHAPE = {
    "bool", "clone", "contiguous", "cpu", "cuda", "detach", "double", "float", "half", "int",
    "long", "to",
}  # fmt: skip


@dataclass
class Dataset:
    """What's read off a dataset class."""

    node: ast.ClassDef
    length: ast.expr | None  # what __len__ returns, an expression over self
    self_name: str = "self"  # __len__'s name for it
    # the sizes of arrays that __init__ takes: name -> the parameter and the dim
    sizes: dict[str, tuple[str, int]] = field(default_factory=dict)


def is_dataset(node: ast.ClassDef, qualname: Callable[[ast.expr], str | None]) -> bool:
    if len(node.bases) != 1 or node.keywords:
        return False
    base = node.bases[0]
    base = base.value if isinstance(base, ast.Subscript) else base  # Dataset[T]
    return qualname(base) in (DATASET, "torch.utils.data.dataset.Dataset")


def states_items(node: ast.ClassDef) -> bool:
    """Whether __getitem__'s return type gives shapes."""
    fn = method(node, "__getitem__")
    return fn is not None and any(shape_of(n) is not None for n in ast.walk(fn.returns or fn.args))


def method(node: ast.ClassDef, name: str) -> ast.FunctionDef | None:
    found = [s for s in node.body if isinstance(s, ast.FunctionDef) and s.name == name]
    return found[0] if len(found) == 1 and not found[0].decorator_list else None


def shape_of(ann: ast.AST | None) -> str | None:
    """The shape in Float[Tensor, "n d"]."""
    if not isinstance(ann, ast.Subscript) or not isinstance(ann.slice, ast.Tuple):
        return None
    parts = ann.slice.elts
    if len(parts) != 2 or not isinstance(parts[1], ast.Constant):
        return None
    return parts[1].value if isinstance(parts[1].value, str) else None


def strings(ann: ast.AST | None) -> list[ast.Constant]:
    return [
        n.slice.elts[1]
        for n in (ast.walk(ann) if ann is not None else ())
        if shape_of(n) is not None
    ]


def rename(anns: list[ast.AST | None], names: dict[str, str]) -> None:
    """Rename dims in annotations."""
    for ann in anns:
        for s in strings(ann):
            s.value = re.sub(r"[A-Za-z_]\w*", lambda m: names.get(m[0], m[0]), s.value)


def params_of(fn: ast.FunctionDef) -> list[ast.arg]:
    return [*fn.args.posonlyargs, *fn.args.args, *fn.args.kwonlyargs]


def rewritten(node: ast.ClassDef) -> tuple[ast.ClassDef, Dataset]:
    node = copy.deepcopy(node)
    data = Dataset(node, None)
    size = method(node, "__len__")
    if size is not None and size.args.args:
        body = [s for s in size.body if not isinstance(s, ast.Expr)]
        if len(body) == 1 and isinstance(body[0], ast.Return):
            data.length, data.self_name = body[0].value, size.args.args[0].arg
            # it's read where a loader is made
            node.body.remove(size)
    init = method(node, "__init__")
    if init is not None and init.args.args:
        take_sizes(node, init, data)
    get = method(node, "__getitem__")
    if get is not None and data.length is not None and len(get.args.args) == 2:
        me, i = (a.arg for a in get.args.args)
        end = replaced(data.length, data.self_name, ast.Name(me, ast.Load()))
        test = ast.Compare(
            ast.Constant(0), [ast.LtE(), ast.Lt()], [ast.Name(i, ast.Load()), end]
        )  # fmt: skip
        within = ast.Assert(test)
        for n in ast.walk(within):
            ast.copy_location(n, get)
        within.shown = f"0 <= {i} < {ast.unparse(end)}"
        get.body.insert(0, within)
    return node, data


def take_sizes(node: ast.ClassDef, init: ast.FunctionDef, data: Dataset) -> None:
    me, *params = params_of(init)
    taken = {n for s in ast.walk(node) for n in words(s)}
    ints = {p.arg for p in params if isinstance(p.annotation, ast.Name)}
    names: dict[str, str] = {}
    arrays = {}
    for p in params:
        shape = shape_of(p.annotation)
        dims = None if shape is None else tokens(shape)
        if dims is None or not all(re.fullmatch(r"\w+", d) for d in dims):
            continue
        arrays[p.arg] = p
        for i, d in enumerate(dims):
            if d.isdigit() or d == "_" or d in ints or d in names:
                continue
            new = f"{p.arg}_{d}"
            while new in taken:
                new += "_"
            names[d] = new
            data.sizes[new] = (p.arg, i)
    if not arrays:
        return
    others = [s for s in ast.walk(init) if isinstance(s, ast.AnnAssign)]
    rename([p.annotation for p in params] + [s.annotation for s in others], names)
    for new in data.sizes:
        arg = ast.copy_location(ast.arg(new, ast.Name("int", ast.Load())), init)
        ast.copy_location(arg.annotation, init)
        init.args.kwonlyargs.append(arg)
        init.args.kw_defaults.append(None)
    declared = {s.target.id for s in node.body if isinstance(s, ast.AnnAssign) and is_name(s)}
    rename([s.annotation for s in node.body if isinstance(s, ast.AnnAssign)], names)
    for name, value in kept(init, me.arg).items():
        p = arrays.get(value)
        if p is None or name in declared:
            continue
        ann = copy.deepcopy(p.annotation)
        s = ast.AnnAssign(ast.Name(name, ast.Store()), ann, None, 1)
        for n in ast.walk(s):
            ast.copy_location(n, p)
        node.body.insert(0, s)
    # a dim that only a method's results have is the array's
    for m in node.body:
        if isinstance(m, ast.FunctionDef) and m is not init:
            own = {w for p in params_of(m) for s in strings(p.annotation) for w in words(s)}
            inner = [s.annotation for s in ast.walk(m) if isinstance(s, ast.AnnAssign)]
            rename([m.returns, *inner], {k: v for k, v in names.items() if k not in own})


def is_name(s: ast.AnnAssign) -> bool:
    return isinstance(s.target, ast.Name)


def words(n: ast.AST) -> list[str]:
    if isinstance(n, ast.Constant) and isinstance(n.value, str):
        return re.findall(r"[A-Za-z_]\w*", n.value)
    if isinstance(n, ast.arg):
        return [n.arg]
    return [n.id] if isinstance(n, ast.Name) else [n.attr] if isinstance(n, ast.Attribute) else []


def kept(init: ast.FunctionDef, me: str) -> dict[str, str]:
    """The attributes that __init__ sets once, to an array it's given: self.x = x, or
    x.float() and the like. Attribute -> parameter."""
    out: dict[str, str] = {}
    set_twice = set()
    assigned = {n.id for n in ast.walk(init) if isinstance(n, ast.Name) and is_store(n)}
    for s in ast.walk(init):
        if not isinstance(s, ast.Attribute) or not is_store(s):
            continue
        if isinstance(s.value, ast.Name) and s.value.id == me:
            if s.attr in out or s.attr in set_twice:
                set_twice.add(s.attr)
            out[s.attr] = ""
    for s in init.body:
        for target, value in pairs(s):
            if isinstance(target, ast.Attribute) and target.attr in out:
                while (
                    isinstance(value, ast.Call)
                    and isinstance(value.func, ast.Attribute)
                    and value.func.attr in KEEP_SHAPE
                ):
                    value = value.func.value
                if isinstance(value, ast.Name) and value.id not in assigned:
                    out[target.attr] = value.id
    return {k: v for k, v in out.items() if v and k not in set_twice}


def pairs(s: ast.stmt) -> list[tuple[ast.expr, ast.expr]]:
    if not isinstance(s, ast.Assign) or len(s.targets) != 1:
        return []
    target, value = s.targets[0], s.value
    if isinstance(target, ast.Tuple) and isinstance(value, ast.Tuple):
        return list(zip(target.elts, value.elts)) if len(target.elts) == len(value.elts) else []
    return [(target, value)]


def is_store(n: ast.Name | ast.Attribute) -> bool:
    return not isinstance(n.ctx, ast.Load)


def replaced(e: ast.expr, name: str, by: ast.expr) -> ast.expr:
    """e with an expression in place of a name."""

    class Put(ast.NodeTransformer):
        def visit_Name(self, n: ast.Name) -> ast.AST:
            return copy.deepcopy(by) if n.id == name else n

    return Put().visit(copy.deepcopy(e))


def program(
    tree: ast.Module, qualname: Callable[[ast.expr], str | None]
) -> tuple[ast.Module, dict[str, Dataset]]:
    """The program with its dataset classes rewritten, and the calls that make one
    given the sizes. And what's known of each class."""
    found: dict[str, Dataset] = {}
    body = []
    for s in tree.body:
        if isinstance(s, ast.ClassDef) and is_dataset(s, qualname) and states_items(s):
            s, found[s.name] = rewritten(s)
        body.append(s)
    if not found:
        return tree, found

    class Sizes(ast.NodeTransformer):
        def visit_Call(self, n: ast.Call) -> ast.AST:
            n = self.generic_visit(n)
            data = found.get(n.func.id) if isinstance(n.func, ast.Name) else None
            init = None if data is None else method(data.node, "__init__")
            if init is None or any(isinstance(a, ast.Starred) for a in n.args):
                return n
            names = [a.arg for a in [*init.args.posonlyargs, *init.args.args][1:]]
            given = {**dict(zip(names, n.args)), **{k.arg: k.value for k in n.keywords}}
            shown = ast.unparse(n)
            for size, (p, i) in data.sizes.items():
                if p in given:
                    array = copy.deepcopy(given[p])
                    call = ast.Call(ast.Attribute(array, "size", ast.Load()), [ast.Constant(i)], [])
                    for x in ast.walk(call):
                        ast.copy_location(x, given[p])
                    n.keywords.append(ast.keyword(size, call))
                    n.shown = shown
            return n

    new = copy.copy(tree)
    new.body = [Sizes().visit(copy.deepcopy(s)) for s in body]
    return new, found
