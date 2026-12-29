"""Windows of an image: sizes given as (height, width), and what's worked out from them."""

from typing import Tuple, Type

import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


def partition(
    x: Float[Tensor, "b h w c"], m: int, n: int
) -> Float[Tensor, "b*(h//m)*(w//n) m n c"]:
    b, h, w, c = x.shape
    assert m > 0 and n > 0
    assert h % m == 0 and w % n == 0
    x = x.view(b, h // m, m, w // n, n, c)
    x = x.permute(0, 1, 3, 2, 4, 5).contiguous()
    return x.view(b * (h // m) * (w // n), m, n, c)


def shifted(x: Float[Tensor, "b h w c"], by: int) -> Float[Tensor, "b h w c"]:
    return torch.roll(x, shifts=(-by, -by), dims=(1, 2))


class Patches(nn.Module):
    """Non-overlapping patches of an image, as a sequence."""

    def __init__(
        self,
        image: Tuple[int, int],
        patch: Tuple[int, int],
        d: int,
        norm: Type[nn.Module] = nn.LayerNorm,
    ):
        super().__init__()
        self.image = image
        self.patch = patch
        self.count = (image[0] // patch[0]) * (image[1] // patch[1])
        self.proj = nn.Conv2d(3, d, kernel_size=patch, stride=patch)
        self.norm = norm(d)

    def forward(self, x: Float[Tensor, "b 3 h w"]) -> Float[Tensor, "b {self.count} d"]:
        b, _, h, w = x.shape
        assert h == self.image[0] and w == self.image[1]
        assert h % self.patch[0] == 0 and w % self.patch[1] == 0
        return self.norm(self.proj(x).flatten(2).transpose(1, 2))


class Bias(nn.Module):
    """A number for each pair of positions in a window, by how far apart they are."""

    def __init__(self, size: Tuple[int, int], heads: int):
        super().__init__()
        assert size[0] >= 1 and size[1] >= 1
        self.size = size
        self.table = nn.Parameter(torch.zeros((2 * size[0] - 1) * (2 * size[1] - 1), heads))
        grid = torch.meshgrid([torch.arange(size[0]), torch.arange(size[1])], indexing="ij")
        at = torch.flatten(torch.stack(grid), 1)
        apart = (at[:, :, None] - at[:, None, :]).permute(1, 2, 0).contiguous()
        apart[:, :, 0] += size[0] - 1
        apart[:, :, 1] += size[1] - 1
        apart[:, :, 0] *= 2 * size[1] - 1
        self.register_buffer("index", apart.sum(-1))

    def forward(
        self,
    ) -> Float[Tensor, "{self.size[0]*self.size[1]} {self.size[0]*self.size[1]} heads"]:
        n = self.size[0] * self.size[1]
        return self.table[self.index.view(-1)].view(n, n, -1)


class Net(nn.Module):
    def __init__(self, d: int):
        super().__init__()
        self.patches = Patches((32, 64), (4, 8), d)

    def forward(self, x: Float[Tensor, "b 3 32 64"]) -> Float[Tensor, "b 64 d"]:
        return self.patches(x)
