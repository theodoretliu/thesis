"""Dtypes that go wrong far from where they're made: through a dataset, a list of
networks and a function's result."""

import torch
import torch.nn as nn
from jaxtyping import Float, Int
from torch import Tensor
from torch.utils.data import DataLoader, Dataset


class Windows(Dataset):
    def __init__(self, tokens, size):
        self.tokens = tokens
        self.size = size

    def __len__(self):
        return len(self.tokens) - self.size

    def __getitem__(self, i):
        return self.tokens[i : i + self.size]


class Stack(nn.Module):
    def __init__(self, d: int):
        super().__init__()
        self.layers = nn.ModuleList([nn.Linear(d, d) for _ in range(2)])

    def forward(self, x: Float[Tensor, "n 4"]) -> Float[Tensor, "n 4"]:
        for layer in self.layers:
            # expect-error: in Stack.forward: the weights of a `Linear` are float32
            x = layer(x)
        return x


def nearest(x: Float[Tensor, "n d"]) -> Int[Tensor, "n"]:
    # expect-error: in nearest: this returns an array of ints, and `x.min(dim=1).values` is one of
    return x.min(dim=1).values


embed = nn.Embedding(50, 4)
tokens = torch.arange(100) / 2
for batch in DataLoader(Windows(tokens, 8), batch_size=4):
    # expect-error: an `Embedding` takes int64, and `batch` is an array of float32
    embed(batch)

Stack(4)(torch.zeros(3, 4, dtype=torch.float64))
