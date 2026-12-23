"""Settings that may be None, and sizes that __init__ computes from them."""

from dataclasses import dataclass
from typing import Optional

import torch
from jaxtyping import Float
from torch import Tensor, nn
from torch.nn import functional as F


@dataclass
class Args:
    dim: int = 512
    n_heads: int = 8
    n_kv_heads: Optional[int] = None  # as many as n_heads
    multiple_of: int = 256
    hidden_scale: Optional[float] = None


# LLaMA's sizes: 2/3 of 4 * dim, perhaps scaled, rounded up to a multiple
class SwiGLU(nn.Module):
    def __init__(self, dim: int, hidden: int, multiple_of: int, scale: Optional[float]):
        super().__init__()
        hidden = int(2 * hidden / 3)
        if scale is not None:
            hidden = int(scale * hidden)
        hidden = multiple_of * ((hidden + multiple_of - 1) // multiple_of)
        self.up = nn.Linear(dim, hidden)
        self.gate = nn.Linear(dim, hidden)
        self.down = nn.Linear(hidden, dim)

    def forward(self, x: Float[Tensor, "*b dim"]) -> Float[Tensor, "*b dim"]:
        return self.down(F.silu(self.gate(x)) * self.up(x))


# each key/value head serves n_heads // n_kv_heads query heads
class GroupedAttention(nn.Module):
    def __init__(self, args: Args):
        super().__init__()
        self.args = args
        self.n_kv_heads = args.n_heads if args.n_kv_heads is None else args.n_kv_heads
        assert args.n_heads % self.n_kv_heads == 0
        self.n_rep = args.n_heads // self.n_kv_heads
        self.head_dim = args.dim // args.n_heads
        self.wq = nn.Linear(args.dim, args.n_heads * self.head_dim)
        self.wk = nn.Linear(args.dim, self.n_kv_heads * self.head_dim)
        self.wo = nn.Linear(args.n_heads * self.head_dim, args.dim)

    def forward(self, x: Float[Tensor, "b t dim"]) -> Float[Tensor, "b t dim"]:
        b, t, _ = x.shape
        q = self.wq(x).view(b, t, self.args.n_heads, self.head_dim)
        k = self.wk(x).view(b, t, self.n_kv_heads, 1, self.head_dim)
        k = k.expand(b, t, self.n_kv_heads, self.n_rep, self.head_dim).flatten(2, 3)
        scores = q.transpose(1, 2) @ k.transpose(1, 2).transpose(2, 3)
        out = scores.softmax(dim=-1) @ k.transpose(1, 2)
        return self.wo(out.transpose(1, 2).reshape(b, t, -1))


class Block(nn.Module):
    def __init__(self, args: Args):
        super().__init__()
        self.attention = GroupedAttention(args)
        self.feed_forward = SwiGLU(args.dim, 4 * args.dim, args.multiple_of, args.hidden_scale)
        self.small = SwiGLU(args.dim, args.dim, 1, None)

    def forward(self, x: Float[Tensor, "b t dim"]) -> Float[Tensor, "b t dim"]:
        x = x + self.attention(x)
        return x + self.feed_forward(x) + self.small(x)
