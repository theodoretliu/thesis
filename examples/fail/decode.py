"""Mistakes in decoding loops."""

import torch
from jaxtyping import Float
from torch import Tensor

# expect-error: decode.py:21: in windows, `total = total + x[prev:cur]`
# expect-error: decode.py:33: in stops_early, `return x`: return value (array[n + steps]
# expect-error: decode.py:43: in left_transposed, `return x`: return value
# expect-error: decode.py:49: in accumulates, `total += x`: operator.inplace
# expect-error: decode.py:57: in picks, `return y + x`: return value
# expect-error: checked after each branch


# the first window has a entries, and the others one
def windows(x: Float[Tensor, "n"], a: int) -> Float[Tensor, "3"]:
    assert a >= 1
    total = torch.zeros(3)
    prev = 0
    for cur in range(a, x.size(0)):
        total = total + x[prev:cur]
        prev = cur
    return total


# only as long as it says if it never stops early
def stops_early(x: Float[Tensor, "n"], steps: int) -> Float[Tensor, "n+steps"]:
    assert steps >= 0
    for _ in range(steps):
        x = torch.cat((x, x[-1:]))
        if x[-1] > 0:
            break
    return x


def left_transposed(x: Float[Tensor, "n d"], steps: int) -> Float[Tensor, "n d"]:
    for _ in range(steps):
        x = x.transpose(0, 1)
        if x.sum() > 0:
            break
        x = x.transpose(0, 1)
    # n by d, or d by n
    return x


# writes into total, which can't become a matrix
def accumulates(x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
    total = torch.zeros(x.size(1))
    total += x
    return x


def picks(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
    y = x
    if x.sum() > 0:
        y = x.reshape(-1, 1)
    return y + x
