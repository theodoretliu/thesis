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


def small() -> Model:
    return Model(Config(dim=64, n_heads=4, n_layers=2))


def scores(tokens: Int[Tensor, "b t"]) -> Float[Tensor, "b t 4"]:
    return small()(tokens)


# what __post_init__ works out is known here too
def with_a_name(tokens: Int[Tensor, "b t"], dim: int) -> Float[Tensor, "b t 7"]:
    config = Config(dim, 1, rank=7)
    assert config.hidden == 4 * dim
    model = Model(config).to(tokens.device)
    return model(tokens)


def either(tokens: Int[Tensor, "b t"], wide: bool) -> Float[Tensor, "b t 8"]:
    if wide:
        config = Config(dim=128)
    else:
        config = Config(dim=32, rank=8)
    return Model(config)(tokens)
