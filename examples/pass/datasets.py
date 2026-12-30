"""Datasets whose items are made by a class: windows of a text, and labelled vectors."""

from typing import Tuple

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float, Int
from torch import Tensor
from torch.utils.data import DataLoader, Dataset, random_split

vocab_size = 50
block_size = 8


class Blocks(Dataset):
    """Each run of block_size tokens, and the tokens that come next."""

    def __init__(self, data: Int[Tensor, "n"], block_size: int):
        super().__init__()
        self.data = data
        self.block_size = block_size

    def __len__(self):
        return len(self.data) - self.block_size

    def __getitem__(
        self, i: int
    ) -> Tuple[Int[Tensor, "block_size"], Int[Tensor, "block_size"]]:
        x = self.data[i : i + self.block_size]
        y = self.data[i + 1 : i + 1 + self.block_size]
        return x, y


class Labelled(Dataset):
    def __init__(self, x: Float[Tensor, "n d"], y: Int[Tensor, "n"]):
        self.x = x.float()
        self.y = y

    def __len__(self) -> int:
        return len(self.x)

    def __getitem__(self, i: int) -> Tuple[Float[Tensor, "d"], Int[Tensor, ""]]:
        return self.x[i], self.y[i]


class Bigram(nn.Module):
    def __init__(self, vocab_size: int, width: int):
        super().__init__()
        self.embed = nn.Embedding(vocab_size, width)
        self.out = nn.Linear(width, vocab_size)

    def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "b t vocab_size"]:
        return self.out(self.embed(idx))


if __name__ == "__main__":
    tokens = torch.arange(300) % vocab_size
    blocks = Blocks(tokens, block_size)
    assert len(blocks) == 292
    model = Bigram(vocab_size, 16)
    optimizer = torch.optim.AdamW(model.parameters(), lr=1e-2)
    for x, y in DataLoader(blocks, batch_size=32, shuffle=True):
        logits = model(x)
        loss = F.cross_entropy(logits.view(-1, vocab_size), y.view(-1))
        optimizer.zero_grad()
        loss.backward()
        optimizer.step()

    data = Labelled(torch.randn(100, 4), torch.randint(0, 3, (100,)))
    train, test = random_split(data, [80, 20])
    net = nn.Linear(4, 3)
    for x, y in DataLoader(train, batch_size=16):
        loss = F.cross_entropy(net(x).view(16, 3), y)
    x, y = data[0]
    print(net(x).argmax() == y, len(DataLoader(test, batch_size=16)))
