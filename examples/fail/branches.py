"""Mistakes in one branch of an `if`."""

import torch
from jaxtyping import Float
from torch import Tensor

# expect-error: branches.py:18: in repeat_kv, `return x`: return value
# expect-error: branches.py:28: in fit, `return x`: return value
# expect-error: branches.py:33: in reduced, `if x.sum() > 0: ...`: the branches of a conditional have different shapes
# expect-error: branches.py:43: in unassigned: `y` may not be known here


# the test is off by one: x has h heads, not 2 * h
def repeat_kv(x: Float[Tensor, "b s h d"], n_rep: int) -> Float[Tensor, "b s h*{n_rep} d"]:
    b, s, h, d = x.shape
    if n_rep <= 2:
        # n_rep may be 2
        return x
    return x[:, :, :, None, :].expand(b, s, h, n_rep, d).reshape(b, s, h * n_rep, d)


# doesn't pad when n < length
def fit(x: Float[Tensor, "n d"], length: int) -> Float[Tensor, "{length} d"]:
    assert length >= 0
    if x.shape[0] > length:
        x = x[:length]

    return x


def reduced(x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
    # a tensor with no dims left in one branch, and two in the other
    if x.sum() > 0:
        x = x.sum()
    return x


def unassigned(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
    if x.sum() > 0:
        y = torch.relu(x)
    else:
        z = x
    return y
