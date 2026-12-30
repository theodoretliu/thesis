"""Writes frontend/stubs/names.json: which names PyTorch, NumPy and math have, for
shapecheck/kinds.py. Run it with a Python that has both libraries:

    python scripts/names.py

Names that start with _ are left out, and so is what depends on the machine, like
torch.distributed. The checker says nothing about modules that aren't in the file."""

import ast
import importlib
import inspect
import json
import pkgutil
import platform
import textwrap
import types
import warnings
from pathlib import Path

import numpy
import torch

MODULES = """torch torch.nn torch.nn.functional torch.nn.init torch.nn.utils torch.nn.utils.rnn
torch.nn.parameter torch.optim torch.optim.lr_scheduler torch.linalg torch.fft torch.special
torch.utils.data torch.utils.checkpoint torch.cuda torch.amp torch.autograd torch.distributions
torch.random numpy numpy.linalg numpy.random numpy.fft math time""".split()
OBJECTS = """torch.utils.data.DataLoader torch.utils.data.TensorDataset torch.utils.data.Subset
torch.utils.data.ConcatDataset torch.device torch.Generator""".split()
# in later versions of Python than this one
LATER = {"math": ["fma", "integer", "isnormal", "issubnormal", "signbit", "fmax", "fmin"]}
USES = {"__call__": "call", "__getitem__": "index", "__len__": "len", "__iter__": "loop"}


def public(names):
    return sorted({n for n in names if not n.startswith("_")})


def members(name):
    """A module's names, by whether each is a module, a class, a function or a value."""
    module = importlib.import_module(name)
    out = {"module": set(), "class": set(), "function": set(), "value": set()}
    for n in public(dir(module)):
        x = getattr(module, n)
        kind = (
            "module" if isinstance(x, types.ModuleType)
            else "class" if isinstance(x, type)
            else "function" if callable(x)
            else "value"
        )  # fmt: skip
        out[kind].add(n)
    known = set().union(*out.values())
    submodules = {x.name for x in pkgutil.iter_modules(getattr(module, "__path__", []))}
    out["module"] |= {n for n in submodules - known if not n.startswith("_")}
    # those it only makes when they're asked for, and those it had once
    late = [*getattr(module, "_deprecated_attrs", []), *LATER.get(name, [])]
    if name == "numpy":
        from numpy import _expired_attrs_2_0 as expired

        late += [*expired.__expired_attributes__, *numpy.__former_attrs__]
        late += "in1d trapz product cumproduct sometrue alltrue row_stack bool8".split()
        late += "float96 float128 complex192 complex256".split()  # on some machines
    out["value"] |= set(late) - known
    return {k: " ".join(sorted(v)) for k, v in out.items() if v}


# what one array is given to, with an index or a dim if there must be one
CALLS = [lambda f, x: f(x), lambda f, x: f(x, 1), lambda f, x: f(x, dim=1), lambda f, x: f(x, x)]
TRIED = [torch.bool, torch.int32, torch.int64, torch.float32, torch.float64]
# what's left out of the dtypes: what works on a GPU, or changes with a setting
UNSURE = ["histc", "histogram", "histogramdd", "nextafter", "dropout", "alpha_dropout", "lobpcg"]
UNSURE += ["feature_alpha_dropout", "dropout1d", "dropout2d", "dropout3d", "cross_entropy"]
UNSURE += ["normal", "poisson", "bernoulli", "exit"]
STATE = "set_ save load seed from_file share cuda compile import fork threads register storage"
STATE += " backward resize vmap typename get_ is_"


def dtypes():
    """What each function of one array gives for each dtype, by calling it: a
    letter for each that's tried, with ! for an error (see shapecheck/elements.py)."""
    letters = dict(zip(TRIED, "bilfd"))
    rows = {}
    for prefix, owner in [
        ("torch", torch),
        ("torch.Tensor", torch.Tensor),
        ("torch.nn.functional", torch.nn.functional),
        ("torch.linalg", torch.linalg),
    ]:
        for n in public(dir(owner)):
            f = getattr(owner, n)
            if not callable(f) or isinstance(f, type) or n.endswith("_"):
                continue
            if n in UNSURE or any(s in n for s in STATE.split()):
                continue
            for call in CALLS:
                row = ""
                for d in TRIED:
                    try:
                        out = call(f, (torch.rand(4, 4) * 3 + 1).to(d))
                    except Exception as e:
                        # a kernel that's missing here may be there on a GPU. what's
                        # defined for no ints is defined for floats only
                        row += "?" if "not implemented for" in str(e) and d == torch.bool else "!"
                        if "pool" in n and row[-1] == "!":
                            row = row[:-1] + "?"
                        continue
                    row += letters.get(out.dtype, "?") if isinstance(out, torch.Tensor) else "x"
                if row.startswith("?!!"):
                    row = "!" + row[1:]
                if row[3] in "!x":
                    continue
                rows.setdefault(row, []).append(f"{prefix}.{n}")
                break
    return {row: " ".join(sorted(fs)) for row, fs in rows.items() if set(row) != {"?"}}


def set_by(cls):
    """The attributes of self that a class's methods assign or register."""
    out = set()
    for c in cls.__mro__[:-1]:
        out |= {*getattr(c, "__annotations__", {}), *getattr(c, "__constants__", [])}
        try:
            tree = ast.parse(textwrap.dedent(inspect.getsource(c)))
        except (OSError, TypeError):
            continue
        for n in ast.walk(tree):
            if isinstance(n, ast.Attribute) and isinstance(n.ctx, ast.Store):
                out.add(n.attr)
            if isinstance(n, ast.Constant) and isinstance(n.value, str) and n.value.isidentifier():
                out.add(n.value)
    return out


def described(cls, common=()):
    names = public({*dir(cls), *set_by(cls)} - set(common))
    can = [use for method, use in USES.items() if any(method in vars(c) for c in cls.__mro__)]
    return {"names": " ".join(names), "can": " ".join(can)}


def main():
    warnings.simplefilter("ignore")
    module = public({*dir(torch.nn.Module), *set_by(torch.nn.Module)})
    tensor = public(dir(torch.Tensor))
    methods = {n for n in tensor if callable(getattr(torch.Tensor, n))}
    networks = {
        f"torch.nn.{n}": described(c, module)
        for n, c in sorted(vars(torch.nn).items())
        if isinstance(c, type) and issubclass(c, torch.nn.Module)
    }
    optimizers = {
        f"torch.optim.{n}": described(c)
        for n, c in sorted(vars(torch.optim).items())
        if isinstance(c, type) and issubclass(c, torch.optim.Optimizer)
    }
    objects = {}
    for q in OBJECTS:
        parent, _, n = q.rpartition(".")
        objects[q] = described(getattr(importlib.import_module(parent), n))
    data = {
        "versions": {
            "torch": ".".join(torch.__version__.split(".")[:2]),
            "numpy": ".".join(numpy.__version__.split(".")[:2]),
            "math": ".".join(platform.python_version_tuple()[:2]),
        },
        "modules": {m: members(m) for m in MODULES},
        "array": {
            "method": " ".join(sorted(methods)),
            "value": " ".join(sorted(set(tensor) - methods)),
        },
        "dtypes": dtypes(),
        "network": " ".join(module),
        "networks": networks,
        "objects": {**objects, **optimizers},
    }
    path = Path(__file__).resolve().parent.parent / "frontend" / "stubs" / "names.json"
    path.write_text(json.dumps(data, indent=1, sort_keys=True) + "\n")


if __name__ == "__main__":
    main()
