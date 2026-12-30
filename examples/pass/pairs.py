from functools import partial
from typing import Callable, Optional, Tuple

import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


# an image's size, as a pair: {size[0]} is its height
def as_image(
    x: Float[Tensor, "b {size[0]}*{size[1]} c"], size: Tuple[int, int]
) -> Float[Tensor, "b c {size[0]} {size[1]}"]:
    h, w = size
    return x.transpose(1, 2).reshape(x.shape[0], x.shape[2], h, w)


# what it returns is known where it's called
def halved(size: Tuple[int, int]) -> Tuple[int, int]:
    h, w = size
    return h // 2, w // 2


def quarter(x: Float[Tensor, "b h w"]) -> Float[Tensor, "b h//2 w//2"]:
    h, w = halved((x.shape[1], x.shape[2]))
    return x[:, :h, :w]


# the padded size is returned, so that the padding can be cut off again
def pad(x: Float[Tensor, "b t d"], n: int) -> Tuple[Float[Tensor, "b (t+{n}-1)//{n}*{n} d"], int]:
    assert n > 0
    t = x.shape[1]
    more = (n - t % n) % n
    return torch.cat([x, torch.zeros(x.shape[0], more, x.shape[2])], 1), t + more


def padded_and_back(x: Float[Tensor, "b t d"], n: int) -> Float[Tensor, "b t d"]:
    assert n > 0
    y, padded = pad(x, n)
    assert y.shape[1] == padded
    return y[:, : x.shape[1]]


# two tests of one setting are the same case, and a pair may be None
class Tokens(nn.Module):
    def __init__(self, dim: int, groups: int, size: Optional[Tuple[int, int]] = None):
        super().__init__()
        self.groups = groups
        self.proj = nn.Linear(dim, dim)
        self.table = None if size is None else nn.Parameter(torch.zeros(size[0] * size[1], dim))

    def forward(self, x: Float[Tensor, "b t dim"]) -> Float[Tensor, "b t dim"]:
        if self.groups > 1:
            b, t, d = x.shape
            x = x.reshape(b * t, d)
        x = self.proj(x)
        if self.groups > 1:
            x = x.reshape(b, t, d)
        return x


# a class with some of its settings given
class Normed(nn.Module):
    def __init__(self, dim: int, norm: Callable[..., nn.Module] = nn.LayerNorm):
        super().__init__()
        self.norm = norm(dim)

    def forward(self, x: Float[Tensor, "*b dim"]) -> Float[Tensor, "*b dim"]:
        return self.norm(x)


def normed(dim: int) -> Normed:
    return Normed(dim, partial(nn.LayerNorm, eps=1e-6))
