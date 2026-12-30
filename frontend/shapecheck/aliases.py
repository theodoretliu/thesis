"""Other names that PyTorch has for the same thing, replaced before a file is translated.

    torch.concat(xs) is torch.cat(xs), and x.swapaxes(0, 1) is x.transpose(0, 1)

So the stubs, and what the translator knows about a function, only need one name. What
doesn't matter for a shape goes too, like rounding_mode, where it's written out.
"""

from __future__ import annotations

import ast

RENAMED = {
    "swapaxes": "transpose", "swapdims": "transpose", "concat": "cat", "concatenate": "cat",
    "clip": "clamp", "greater": "gt", "greater_equal": "ge", "less": "lt", "less_equal": "le",
    "not_equal": "ne", "multiply": "mul", "divide": "div", "true_divide": "div",
    "subtract": "sub", "absolute": "abs", "negative": "neg",
}  # fmt: skip
# keyword arguments that have no effect on a shape
DROPPED = {"std": ("unbiased", "correction"), "var": ("unbiased", "correction")}
DROPPED |= {"add": ("alpha",), "sub": ("alpha",)}


class Renaming(ast.NodeTransformer):
    def __init__(self, tree: ast.Module) -> None:
        self.imports: dict[str, str] = {}
        self.own: set[str] = set()  # methods that classes in the file have
        self.cls: ast.ClassDef | None = None  # the one that it's in
        for n in ast.walk(tree):
            if isinstance(n, ast.Import):
                for a in n.names:
                    self.imports[a.asname or a.name.split(".")[0]] = (
                        a.name if a.asname else a.name.split(".")[0]
                    )
            elif isinstance(n, ast.ImportFrom) and n.module and not n.level:
                for a in n.names:
                    self.imports[a.asname or a.name] = f"{n.module}.{a.name}"
            elif isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef)):
                self.own.add(n.name)

    def qualname(self, e: ast.expr) -> str | None:
        if isinstance(e, ast.Name):
            return self.imports.get(e.id)
        if isinstance(e, ast.Attribute):
            base = self.qualname(e.value)
            return base and f"{base}.{e.attr}"
        return None

    def visit_ClassDef(self, c: ast.ClassDef) -> ast.ClassDef:
        outer, self.cls = self.cls, c
        self.generic_visit(c)
        self.cls = outer
        return c

    def inherited(self, e: ast.Call) -> ast.Call:
        """super(Net, self) as super(), and nn.Module.__init__(self) as super().__init__()."""
        f, args = e.func, [a.id if isinstance(a, ast.Name) else None for a in e.args]
        if isinstance(f, ast.Name) and f.id == "super" and args == [self.cls.name, "self"]:
            e.args = []
        elif isinstance(f, ast.Attribute) and f.attr == "__init__" and args[:1] == ["self"]:
            if [ast.dump(b) for b in self.cls.bases] == [ast.dump(f.value)]:
                f.value = ast.copy_location(ast.Call(ast.Name("super", ast.Load()), [], []), e)
                ast.fix_missing_locations(f.value)
                e.args = e.args[1:]
        return e

    def visit_BinOp(self, e: ast.BinOp) -> ast.expr:
        """(x,) * 2 is (x, x)."""
        self.generic_visit(e)
        items, n = e.left, e.right
        if not isinstance(e.op, ast.Mult) or not isinstance(items, (ast.Tuple, ast.List)):
            return e
        if not isinstance(n, ast.Constant) or type(n.value) is not int or not 0 < n.value <= 8:
            return e
        if all(isinstance(x, (ast.Name, ast.Call, ast.Subscript)) for x in items.elts):
            return ast.copy_location(type(items)(items.elts * n.value, items.ctx), e)
        return e

    def visit_Subscript(self, e: ast.Subscript) -> ast.expr:
        """x.size()[:-1] is x.shape[:-1]."""
        self.generic_visit(e)
        f = e.value.func if isinstance(e.value, ast.Call) else None
        if isinstance(f, ast.Attribute) and f.attr == "size" and "size" not in self.own:
            if isinstance(e.slice, ast.Slice) and not e.value.args and not e.value.keywords:
                e.value = ast.copy_location(ast.Attribute(f.value, "shape", ast.Load()), e.value)
        return e

    def visit_Call(self, e: ast.Call) -> ast.expr:
        self.generic_visit(e)
        if self.cls is not None:
            e = self.inherited(e)
        f = e.func
        if not isinstance(f, ast.Attribute):
            return e
        q = self.qualname(f)
        if q == "torch.accelerator.current_accelerator" and self.imports.get("torch") == "torch":
            made = ast.parse('torch.device("cuda")', mode="eval").body
            for n in ast.walk(made):
                ast.copy_location(n, e)
            return made
        if q == "torch.nn.functional.interpolate":
            return smaller(e)
        if q is not None and q != f"torch.{f.attr}" or q is None and f.attr in self.own:
            return e
        written = f.attr.endswith("_") and not f.attr.endswith("__")
        name = f.attr[:-1] if written else f.attr
        name = RENAMED.get(name, name)
        f.attr = name + "_" * written
        # the arguments after the array
        args = e.args if q is None else e.args[1:]
        array = f.value if q is None else e.args[0] if e.args else None
        given = {k.arg: k.value for k in e.keywords}
        if name in DROPPED:
            plain = (ast.Constant, ast.Name, ast.Attribute, ast.UnaryOp)
            e.keywords = [
                k
                for k in e.keywords
                if k.arg not in DROPPED[name] or not isinstance(k.value, plain)
            ]
        if written or array is None:
            return e
        if name == "div" and "rounding_mode" in given and len(args) == 1 and len(given) == 1:
            if isinstance(given["rounding_mode"], ast.Constant):
                rounded = given["rounding_mode"].value is not None
                op = ast.FloorDiv() if rounded else ast.Div()
                return ast.copy_location(ast.BinOp(array, op, args[0]), e)
        if name == "t" and not args and not given:
            return ast.copy_location(ast.Attribute(array, "T", ast.Load()), e)
        if name == "broadcast_to" and args and not given:
            method = ast.copy_location(ast.Attribute(array, "expand", ast.Load()), f)
            return ast.copy_location(ast.Call(method, args, []), e)
        if name == "type" and q is None and len(args) == 1 and not given:
            if not isinstance(args[0], ast.Constant):  # "torch.FloatTensor"
                f.attr = "to"
        if name in ("clamp_min", "clamp_max") and len(args) == 1 and not given:
            method = ast.copy_location(ast.Attribute(array, "clamp", ast.Load()), f)
            return ast.copy_location(ast.Call(method, [], [ast.keyword(name[-3:], args[0])]), e)
        if name == "as_tensor" and q and isinstance(array, (ast.List, ast.Tuple, ast.ListComp)):
            f.attr = "tensor"
        return e


def smaller(e: ast.Call) -> ast.Call:
    """F.interpolate(x, scale_factor=0.5) as one with the size it gives. The stub takes a
    scale_factor of 1 or more."""
    image = e.args[0] if len(e.args) == 1 else None
    if isinstance(image, ast.Name):
        for i, k in enumerate(e.keywords):
            by = k.value.value if isinstance(k.value, ast.Constant) else None
            if k.arg == "scale_factor" and by in (0.5, 0.25, 0.125):
                x, n = image.id, int(1 / by)
                size = ast.parse(f"({x}.shape[-2] // {n}, {x}.shape[-1] // {n})", mode="eval").body
                for part in ast.walk(size):
                    ast.copy_location(part, k.value)
                e.keywords[i] = ast.copy_location(ast.keyword("size", size), k)
    return e


def without_aliases(tree: ast.Module) -> None:
    Renaming(tree).visit(tree)
