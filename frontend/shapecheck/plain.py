"""Files that say no shapes: scripts as people write them, without jaxtyping.

Nobody asked for their functions to be checked, so one that isn't supported is a note,
and not an error. A mistake is still one.
"""

from __future__ import annotations

import ast


def is_shapeless(tree: ast.Module) -> bool:
    """Whether a file has no annotation like Float[Tensor, "n d"], and doesn't import
    jaxtyping."""
    for n in ast.walk(tree):
        if isinstance(n, ast.Subscript) and isinstance(n.slice, ast.Tuple):
            shape = n.slice.elts[-1]
            if isinstance(shape, ast.Constant) and isinstance(shape.value, str):
                return False
    names = [a.name for n in ast.walk(tree) if isinstance(n, ast.Import) for a in n.names]
    names += [n.module or "" for n in ast.walk(tree) if isinstance(n, ast.ImportFrom)]
    return not any(x.split(".")[0] == "jaxtyping" for x in names)


def without_hints(tree: ast.Module) -> None:
    """Drops what functions say of their parameters and results, like `x: Tensor`, which
    isn't a shape, so that each is checked where it's called with some. A constructor
    keeps its own: they say which of its parameters are numbers."""
    for f in ast.walk(tree):
        if isinstance(f, ast.FunctionDef) and f.name != "__init__" and not hasattr(f, "added"):
            f.returns = None
            a = f.args
            for x in [*a.posonlyargs, *a.args, *a.kwonlyargs, a.vararg, a.kwarg]:
                if x is not None:
                    x.annotation = None
