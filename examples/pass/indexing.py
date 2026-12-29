"""Arrays as indices: of ints, which pick positions, and of bools, which keep some."""

import torch
import torch.nn as nn
from jaxtyping import Bool, Float, Int
from torch import Tensor


def last_tokens(x: Float[Tensor, "b t d"], lengths: Int[Tensor, "b"]) -> Float[Tensor, "b d"]:
    """Each sequence's last token: the two arrays are taken together."""
    rows = torch.arange(x.shape[0], device=x.device)
    return x[rows, lengths - 1]


def lookup(table: Float[Tensor, "n d"], idx: Int[Tensor, "*b"]) -> Float[Tensor, "*b d"]:
    return table[idx]


def best(x: Float[Tensor, "b t d"], scores: Float[Tensor, "b t"], k: int) -> Float[Tensor, "b k d"]:
    """The k tokens of the highest scores, in each sequence."""
    assert 0 <= k <= scores.shape[1]
    _, where = scores.topk(k, dim=1)
    rows = torch.arange(x.shape[0])[:, None]
    return x[rows, where]


def moved(x: Float[Tensor, "a b c d"], i: Int[Tensor, "n"]) -> Float[Tensor, "n a c"]:
    """With a dim between them, the arrays' dims come first."""
    return x[:, i, :, i]


def not_moved(x: Float[Tensor, "a b c"], i: Int[Tensor, "n"]) -> Float[Tensor, "b n"]:
    """An int isn't an array of indices, so i's dim stays where it is."""
    assert x.shape[0] >= 1
    return x[0, :, i]


def kept(x: Float[Tensor, "b t d"], mask: Bool[Tensor, "b t"]) -> Float[Tensor, "k d"]:
    """As many tokens as the mask has trues."""
    return x[mask]


def mean_kept(x: Float[Tensor, "b t d"], mask: Bool[Tensor, "b t"]) -> Float[Tensor, "d"]:
    return x[mask & (x.sum(-1) > 0)].mean(dim=0)


def one_hot(i: Int[Tensor, "b"], n: int) -> Float[Tensor, "b n"]:
    assert n >= 0
    y = torch.zeros(i.shape[0], n)
    y[torch.arange(i.shape[0]), i] = 1.0
    return y


class RelativePosition(nn.Module):
    """Attention scores with a learned bias for each head and relative position."""

    def __init__(self, heads: int, reach: int):
        super().__init__()
        self.reach = reach
        self.bias = nn.Parameter(torch.zeros(heads, 2 * reach + 1))

    def forward(self, scores: Float[Tensor, "b heads q k"]) -> Float[Tensor, "b heads q k"]:
        q = torch.arange(scores.size(2))
        k = torch.arange(scores.size(3))
        r = (k[None, :] - q[:, None]).clamp(-self.reach, self.reach) + self.reach
        return scores + self.bias[:, r]
