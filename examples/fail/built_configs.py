import math
from dataclasses import dataclass
from typing import Optional, Union

import torch
import torch.nn as nn
from jaxtyping import Float, Int
from torch import Tensor


@dataclass
class Config:
    dim: int = 512
    n_heads: int = 8
    n_layers: int = 6
    vocab: int = 1000
    hidden: Optional[int] = None
    rank: Union[int, str] = "auto"
    bias: bool = True

    def __post_init__(self):
        if self.hidden is None:
            self.hidden = 4 * self.dim
        if self.rank == "auto":
            self.rank = math.ceil(self.dim / 16)


class Block(nn.Module):
    def __init__(self, config: Config):
        super().__init__()
        assert config.dim % config.n_heads == 0
        self.up = nn.Linear(config.dim, config.hidden, bias=config.bias)
        self.down = nn.Linear(config.hidden, config.dim, bias=config.bias)

    def forward(self, x: Float[Tensor, "b t dim"]) -> Float[Tensor, "b t dim"]:
        return x + self.down(torch.relu(self.up(x)))


class Model(nn.Module):
    def __init__(self, config: Config):
        super().__init__()
        self.embed = nn.Embedding(config.vocab, config.dim)
        self.blocks = nn.ModuleList([Block(config) for _ in range(config.n_layers)])
        self.head = nn.Linear(config.dim, config.rank)

    def forward(self, tokens: Int[Tensor, "b t"]) -> Float[Tensor, "b t rank"]:
        x = self.embed(tokens)
        for block in self.blocks:
            x = block(x)
        return self.head(x)


# 64 channels can't be split between 5 heads
# expect-error: in wrong_heads, `Model(Config(dim=64, n_heads=5))`: Model.__init__: this call always fails
def wrong_heads() -> None:
    model = Model(Config(dim=64, n_heads=5))


# the rank is 64 / 16 = 4 unless it's given
# expect-error: in wrong_rank, `return Model(Config(dim=64))(tokens)`
def wrong_rank(tokens: Int[Tensor, "b t"]) -> Float[Tensor, "b t 5"]:
    return Model(Config(dim=64))(tokens)


# expect-error: in one_of_two, `return Model(config)(tokens)`
def one_of_two(tokens: Int[Tensor, "b t"], wide: bool) -> Float[Tensor, "b t 8"]:
    config = Config(dim=32)
    if wide:
        config = Config(dim=128)
    return Model(config)(tokens)


# expect-error: in wrong_name: `Config` has no field `heads`
def wrong_name() -> None:
    config = Config(dim=64, heads=4)
