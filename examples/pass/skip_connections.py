"""A small U-Net: lists of modules that all differ, and a stack of arrays whose
shapes do too. It's checked for the widths that the functions at the end give."""

from typing import Optional, Tuple

import torch
from jaxtyping import Float
from torch import Tensor, nn


class Block(nn.Module):
    def __init__(self, dim: int, out: Optional[int] = None):
        super().__init__()
        out = dim if out is None else out
        self.out = out
        self.conv = nn.Conv2d(dim, out, 3, padding=1)

    # a size may depend on whether a setting is None
    def forward(self, x: Float[Tensor, "b dim h w"]) -> Float[Tensor, "b {self.out} h w"]:
        return torch.relu(self.conv(x))


class UNet(nn.Module):
    def __init__(self, dim: int, mults: Tuple[int, ...], depth: int = 2):
        super().__init__()
        self.levels = len(mults)
        self.depth = depth
        self.stem = Block(3, dim)

        # each level is a module that only holds others
        self.down = nn.ModuleList()
        last = dim
        for i, mult in enumerate(mults):
            level = nn.Module()
            level.blocks = nn.ModuleList()
            for _ in range(depth):
                level.blocks.append(Block(last, dim * mult))
                last = dim * mult
            if i != self.levels - 1:
                level.pool = nn.Conv2d(last, last, 2, stride=2)
            self.down.append(level)

        self.mid = Block(last)

        self.up = nn.ModuleList()
        for i in reversed(range(self.levels)):
            level = nn.Module()
            level.blocks = nn.ModuleList()
            for _ in range(depth):
                level.blocks.append(Block(last + dim * mults[i], dim * mults[i]))
                last = dim * mults[i]
            if i != 0:
                level.grow = nn.ConvTranspose2d(last, last, 2, stride=2)
            self.up.insert(0, level)
        self.head = nn.Conv2d(last, 3, 1)

    def forward(self, x: Float[Tensor, "b 3 h w"]) -> Float[Tensor, "b 3 h w"]:
        # halved and doubled again, it has to be as large as it was
        factor = 2 ** (self.levels - 1)
        assert x.shape[2] % factor == 0 and x.shape[3] % factor == 0
        x = self.stem(x)
        skips = []
        for i in range(self.levels):
            for block in self.down[i].blocks:
                x = block(x)
                skips.append(x)
            if i != self.levels - 1:
                x = self.down[i].pool(x)
        x = self.mid(x)
        for i in reversed(range(self.levels)):
            for block in self.up[i].blocks:
                x = block(torch.cat([x, skips.pop()], dim=1))
            if i != 0:
                x = self.up[i].grow(x)
        return self.head(x)


def small(dim: int) -> UNet:
    return UNet(dim, (1, 2))


def large() -> UNet:
    return UNet(64, (1, 2, 2, 4), depth=3)
