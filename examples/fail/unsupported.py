import torch
from jaxtyping import Float
from torch import Tensor

# the frontend rejects what it can't translate, and still checks the rest
# expect-error: unsupported.py:14: in repeated: `while` isn't supported yet
# expect-error: unsupported.py:24: in untyped_call: `helper` has no annotations
# expect-error: unsupported.py:28: in unknown: PyTorch 2.16 has no `torch.frobnicate`
# expect-error: unsupported.py:32: in evens: only a comprehension with one `for` and no `if`
# expect-error: unsupported.py:36: in mismatched, `return x * y`: operator.mul: No overload matches


def repeated(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
    while x.sum() > 0:
        x = x - 1
    return x


def helper(x):
    return x


def untyped_call(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
    return helper(x)


def unknown(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
    return torch.frobnicate(x)


def evens(x: Float[Tensor, "n d"]) -> Float[Tensor, "n"]:
    return torch.zeros([d for d in x.shape if d % 2 == 0])


def mismatched(x: Float[Tensor, "n"], y: Float[Tensor, "m"]) -> Float[Tensor, "n"]:
    return x * y
