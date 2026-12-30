"""Branches that leave arrays with different numbers of dimensions, inside other branches."""

from jaxtyping import Float
from torch import Tensor


def pooled(x: Float[Tensor, "n d"], k: int) -> Float[Tensor, ""]:
    if k > 0:
        if k > 1:
            y = x.mean(0)
        else:
            y = x
        z = y * 2
    else:
        z = x[:1]
    return (z + 1).sum()


def last(x: Float[Tensor, "5 8"], k: int) -> None:
    if x.shape[0] > 2:
        if k > 1:
            y = x.sum()
        else:
            y = x
    else:
        y = x[0]
    print(y + 1)
