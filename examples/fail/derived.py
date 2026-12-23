"""Mistakes with settings that a dataclass works out."""

from dataclasses import dataclass
from typing import Union

import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor

# expect-error: in Block.widened, `return self.wide(x)`: return value (array[b, dim * 2], given array of shape [b, hidden])
# expect-error: in Block.stale, `return x`: return value (array[b, first], given array of shape [b, dim])
# expect-error: in unreplaced: only the int, bool and float fields of a config can be used, and `Config.mode` isn't one
# expect-error: torch.topk: Precondition not provable: k = 5 <= A[dim] = 4


@dataclass
class Config:
    dim: int
    mode: Union[int, str] = "auto"

    def __post_init__(self):
        self.hidden = self.dim * 3
        self.first = self.dim
        self.dim = self.dim + 1  # so first isn't dim any more


class Block(nn.Module):
    def __init__(self, config: Config):
        super().__init__()
        self.wide = nn.Linear(config.dim, config.hidden)

    def widened(self, x: Float[Tensor, "b dim"]) -> Float[Tensor, "b dim*2"]:
        return self.wide(x)

    def stale(self, x: Float[Tensor, "b dim"]) -> Float[Tensor, "b first"]:
        return x


def unreplaced(config: Config) -> Float[Tensor, "n"]:
    return torch.zeros(config.mode)


def too_many(x: Float[Tensor, "n 4"]) -> Float[Tensor, "n 5"]:
    values, _ = torch.topk(x, 5)
    return values
