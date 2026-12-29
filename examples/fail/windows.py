from typing import Tuple

import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


# a window is m by n, and not n by n
# expect-error: in partition, `return x.view(-1, n, n, c)`
# expect-error: b * (h // m) * (w // n) * m * n * c may not be divisible by n * n * c
def partition(
    x: Float[Tensor, "b h w c"], m: int, n: int
) -> Float[Tensor, "b*(h//m)*(w//n) m n c"]:
    b, h, w, c = x.shape
    assert m > 0 and n > 0
    assert h % m == 0 and w % n == 0
    x = x.view(b, h // m, m, w // n, n, c)
    x = x.permute(0, 1, 3, 2, 4, 5).contiguous()
    return x.view(-1, n, n, c)


# the patches overlap: the stride is the default, 1
# expect-error: in Patches.forward, `return self.proj(x)`
# expect-error: expected h // patch[0], got 1 + h + (-1 * patch[0])
class Patches(nn.Module):
    def __init__(self, patch: Tuple[int, int], d: int):
        super().__init__()
        self.patch = patch
        self.proj = nn.Conv2d(3, d, kernel_size=patch)

    def forward(
        self, x: Float[Tensor, "b 3 h w"]
    ) -> Float[Tensor, "b d h//{self.patch[0]} w//{self.patch[1]}"]:
        assert x.shape[2] >= self.patch[0] and x.shape[3] >= self.patch[1]
        return self.proj(x)


# a window has h * w positions, and not h + w
# expect-error: in Positions.forward
# expect-error: expected size[0] + size[1], got size[0] * size[1]
class Positions(nn.Module):
    def __init__(self, size: Tuple[int, int]):
        super().__init__()
        self.size = size
        at = torch.stack(torch.meshgrid([torch.arange(size[0]), torch.arange(size[1])]))
        self.register_buffer("at", torch.flatten(at, 1))

    def forward(self) -> Float[Tensor, "2 {self.size[0]+self.size[1]}"]:
        return self.at * 1.0


def check_windows(x: Float[Tensor, "b h w c"], n: int) -> Float[Tensor, "b h w c"]:
    b, h, w, c = x.shape
    assert n > 0 and h % n == 0 and w % n == 0, "whole windows"
    return x


def layer(x: Float[Tensor, "b h w c"], n: int) -> Float[Tensor, "b h w c"]:
    return check_windows(x + 1, n)


# no whole number of windows fits, which is only checked two calls down
# expect-error: in stage, `return layer(x, 11)`
# expect-error: this call always fails: what it calls asserts h % n == 0 (h = 56, n = 11)
def stage(x: Float[Tensor, "b 56 56 c"]) -> Float[Tensor, "b 56 56 c"]:
    return layer(x, 11)
