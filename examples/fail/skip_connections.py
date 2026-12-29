"""Mistakes with lists of modules that differ. The message says which level and
block it's in."""

from typing import Optional, Tuple

import torch
from jaxtyping import Float
from torch import Tensor, nn

# expect-error: skip_connections.py:40: in WrongSkip.forward, `x = self.up[i](torch.cat([x, skips[0]], dim=1)) (i=2)`
# expect-error: expected in_features = (dim * 4) + (dim * 4), got (dim * 4) + dim
# expect-error: skip_connections.py:54: in Reversed.forward, `x = self.up[i](x) (i=0)`
# expect-error: skip_connections.py:68: in TooMany.forward: `skips.pop()` fails: `skips` has 0 items here
# expect-error: skip_connections.py:80: in forgotten: `t` is None here, and `embed` always raises then


# always the first skip connection, and not the one that matches
class WrongSkip(nn.Module):
    def __init__(self, dim: int, mults: Tuple[int, ...]):
        super().__init__()
        self.levels = len(mults)
        self.stem = nn.Linear(3, dim)
        self.down = nn.ModuleList()
        last = dim
        for mult in mults:
            self.down.append(nn.Linear(last, dim * mult))
            last = dim * mult
        self.up = nn.ModuleList()
        for mult in reversed(mults):
            self.up.insert(0, nn.Linear(last + dim * mult, dim * mult))
            last = dim * mult

    def forward(self, x: Float[Tensor, "b 3"]) -> Float[Tensor, "b dim"]:
        x = self.stem(x)
        skips = []
        for i in range(self.levels):
            x = self.down[i](x)
            skips.append(x)
        for i in reversed(range(self.levels)):
            x = self.up[i](torch.cat([x, skips[0]], dim=1))
        return x


# the layers up are made from the last to the first, and used in that order
class Reversed(nn.Module):
    def __init__(self, dims: Tuple[int, ...]):
        super().__init__()
        self.up = nn.ModuleList()
        for a, b in zip(dims[:-1], dims[1:]):
            self.up.append(nn.Linear(b, a))

    def forward(self, x: Float[Tensor, "b 32"]) -> Float[Tensor, "b _"]:
        for i in range(len(self.up)):
            x = self.up[i](x)
        return x


# it pops more than it pushes
class TooMany(nn.Module):
    def __init__(self, dim: int, depth: int = 2):
        super().__init__()
        self.depth = depth
        self.down = nn.ModuleList([nn.Linear(dim, dim), nn.Linear(dim, 7)])

    def forward(self, x: Float[Tensor, "b dim"]) -> Float[Tensor, "b _"]:
        skips = [x]
        x = self.down[0](skips.pop())
        return self.down[1](x + skips.pop())


def embed(
    x: Float[Tensor, "b d"], t: Optional[Float[Tensor, "b d"]] = None
) -> Float[Tensor, "b d"]:
    assert t is not None
    return x + t


# embed's t isn't really optional
def forgotten(x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
    return embed(x)


def wrong_skip(dim: int) -> WrongSkip:
    return WrongSkip(dim, (1, 2, 4))


def in_reverse() -> Reversed:
    return Reversed((8, 16, 32))
