from typing import Tuple

import torch
from jaxtyping import Float
from torch import Tensor


# the height and the width are swapped
# expect-error: in as_image, `return x.transpose(1, 2).reshape(x.shape[0], x.shape[2], w, h)`
def as_image(
    x: Float[Tensor, "b {size[0]}*{size[1]} c"], size: Tuple[int, int]
) -> Float[Tensor, "b c {size[0]} {size[1]}"]:
    h, w = size
    return x.transpose(1, 2).reshape(x.shape[0], x.shape[2], w, h)


def halved(size: Tuple[int, int]) -> Tuple[int, int]:
    h, w = size
    return h // 2, w // 2


# it halves, and doesn't round up
# expect-error: in quarter, `return torch.zeros(h, w)`
def quarter(x: Float[Tensor, "h w"]) -> Float[Tensor, "(h+1)//2 (w+1)//2"]:
    h, w = halved((x.shape[0], x.shape[1]))
    return torch.zeros(h, w)


# an int where a pair is wanted
# expect-error: `size` takes a tuple of 2 ints
def square(n: int) -> Tuple[int, int]:
    return halved(3)


# which of the two it returns isn't known
# expect-error: in either, `return torch.zeros(longer(n, go))`
def longer(n: int, go: bool) -> int:
    if go:
        return n + 1
    return n


def either(n: int, go: bool) -> Float[Tensor, "n"]:
    assert n >= 0
    return torch.zeros(longer(n, go))
