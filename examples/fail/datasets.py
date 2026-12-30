"""Mistakes with datasets: a wrong length, a wrong item, and a wrong use."""

from typing import Tuple

import torch
import torch.nn as nn
from jaxtyping import Float, Int
from torch import Tensor
from torch.utils.data import DataLoader, Dataset


class Blocks(Dataset):
    def __init__(self, data: Int[Tensor, "n"], block_size: int):
        self.data = data
        self.block_size = block_size

    def __len__(self):
        # it should be one less: the last tokens have no next one
        return len(self.data) - self.block_size + 1

    def __getitem__(self, i: int) -> Tuple[Int[Tensor, "block_size"], Int[Tensor, "block_size"]]:
        x = self.data[i : i + self.block_size]
        y = self.data[i + 1 : i + 1 + self.block_size]
        return x, y


class Rows(Dataset):
    def __init__(self, x: Float[Tensor, "n d"], y: Int[Tensor, "n"]):
        self.x = x
        self.y = y

    def __len__(self):
        return len(self.x)

    def __getitem__(self, i: int) -> Tuple[Float[Tensor, "d"], Int[Tensor, ""]]:
        return self.x[i], self.y[i]


class Columns(Dataset):
    def __init__(self, x: Float[Tensor, "n d"]):
        self.x = x

    def __len__(self):
        return len(self.x)

    def __getitem__(self, i: int) -> Float[Tensor, "n"]:
        # expect-error: expected x_n, got x_d
        return self.x[i]


blocks = Blocks(torch.arange(100), 8)
# expect-error: `blocks[i] for each i in range(len(blocks))`: Blocks.__getitem__
for x, y in DataLoader(blocks, batch_size=4):
    print(x)

# expect-error: expected x_n = 100, got 90
short = Rows(torch.randn(100, 8), torch.arange(90))

rows = Rows(torch.randn(100, 8), torch.arange(100))
net = nn.Linear(8, 3)
for x, y in DataLoader(rows, batch_size=16):
    # expect-error: in the top level, `net(x).view(16, 3)`: torch.Tensor.view
    net(x).view(16, 3)
