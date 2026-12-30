import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor


# t is padded to a multiple of n: ceil(t / n) chunks
def chunks(x: Float[Tensor, "b t d"], n: int) -> Float[Tensor, "b (t+n-1)//n n d"]:
    b, t, d = x.shape
    assert n > 0
    pad = (n - t % n) % n
    if pad > 0:
        x = F.pad(x, (0, 0, 0, pad))
    return x.view(b, (t + pad) // n, n, d)


# the same, in other words
def chunk_means(x: Float[Tensor, "b t d"], n: int) -> Float[Tensor, "b (t+n-1)//n d"]:
    assert n > 0
    pad = -x.size(1) % n
    if pad:
        x = torch.cat([x, x.new_zeros(x.size(0), pad, x.size(2))], dim=1)
    return x.reshape(x.size(0), x.size(1) // n, n, x.size(2)).mean(2)


# to patches and back, for an image of any size
def round_trip(x: Float[Tensor, "b c h w"], p: int) -> Float[Tensor, "b c h w"]:
    b, c, h, w = x.shape
    assert p > 0
    rows, cols = -(-h // p), -(-w // p)
    x = F.pad(x, (0, cols * p - w, 0, rows * p - h))
    x = x.view(b, c, rows, p, cols, p).transpose(3, 4)
    x = x.transpose(3, 4).reshape(b, c, rows * p, cols * p)
    return x[:, :, :h, :w]


class Positions(nn.Module):
    """Adds what's learned of each row and column to patches."""

    def __init__(self, patch: int, d: int, side: int):
        super().__init__()
        assert patch > 0
        self.patch = patch
        self.embed = nn.Linear(patch * patch, d)
        self.rows = nn.Parameter(torch.zeros(side, d))
        self.cols = nn.Parameter(torch.zeros(side, d))

    def forward(
        self, x: Float[Tensor, "b h w"]
    ) -> Float[Tensor, "b (h+{self.patch}-1)//{self.patch} (w+{self.patch}-1)//{self.patch} d"]:
        b, h, w = x.shape
        p = self.patch
        rows, cols = (h + p - 1) // p, (w + p - 1) // p
        x = F.pad(x, (0, -w % p, 0, -h % p))
        x = x.view(b, rows, p, cols, p).transpose(2, 3).reshape(b, rows, cols, p * p)
        return self.embed(x) + self.rows[:rows, None] + self.cols[None, :cols]
