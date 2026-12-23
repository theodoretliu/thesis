"""Settings that a dataclass works out in __post_init__, and running a model
without training it."""

import math
from dataclasses import dataclass
from typing import Optional, Union

import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


@dataclass
class Config:
    dim: int
    n_heads: int = 8
    n_kv_heads: Optional[int] = None
    rank: Union[int, str] = "auto"
    expand: int = 4

    def __post_init__(self):
        assert self.dim % self.n_heads == 0
        self.head_dim = self.dim // self.n_heads
        self.hidden = int(self.expand * self.dim)
        # these are always ints from here on
        if self.n_kv_heads is None:
            self.n_kv_heads = self.n_heads
        if self.rank == "auto":
            self.rank = math.ceil(self.dim / 16)


class Block(nn.Module):
    def __init__(self, config: Config):
        super().__init__()
        self.config = config
        self.down = nn.Linear(config.dim, config.rank, bias=False)
        self.up = nn.Linear(config.rank, config.n_heads * config.head_dim, bias=False)
        self.keys = nn.Linear(config.dim, config.n_kv_heads * config.head_dim)
        self.wide = nn.Linear(config.dim, config.hidden)

    def forward(self, x: Float[Tensor, "b dim"]) -> Float[Tensor, "b dim"]:
        # n_heads * head_dim is dim, since n_heads divides it
        return x + self.up(self.down(x))

    def split(self, x: Float[Tensor, "b dim"]) -> Float[Tensor, "b n_kv_heads head_dim"]:
        return self.keys(x).view(x.size(0), self.config.n_kv_heads, self.config.head_dim)

    # hidden is expand * dim
    def groups(self, x: Float[Tensor, "b dim"]) -> Float[Tensor, "b expand dim"]:
        return self.wide(x).view(x.size(0), self.config.expand, self.config.dim)


# the likeliest k of each row, which must have as many
def best(model: Block, x: Float[Tensor, "b {model.config.dim}"], k: int) -> Float[Tensor, "b {k}"]:
    model.eval()
    with torch.no_grad():
        y = model(x)
        y = y / y.abs().sum(axis=1, keepdims=True)
    values, _ = torch.topk(y, k)
    return values
