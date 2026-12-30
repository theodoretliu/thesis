"""Mistakes in training loops."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float, Int
from torch import Tensor


class Model(nn.Module):
    def __init__(self, vocab: int, d: int, block_size: int):
        super().__init__()
        self.block_size = block_size
        self.embed = nn.Embedding(vocab, d)
        self.pos = nn.Embedding(block_size, d)
        self.head = nn.Linear(d, vocab)

    def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "b t vocab"]:
        b, t = idx.shape
        assert t <= self.block_size
        return self.head(self.embed(idx) + self.pos(torch.arange(t)))


# the last batch would be cut short: i can be up to len(data) - 1
def get_batch(
    data: Int[Tensor, "n"], block_size: int, batch_size: int
) -> Int[Tensor, "batch_size block_size"]:
    ix = torch.randint(len(data), (batch_size,))
    # expect-error: a list's arrays must all have the same shape
    return torch.stack([data[i : i + block_size] for i in ix])


def loss_of(logits: Float[Tensor, "b t vocab"], targets: Int[Tensor, "b t"]) -> Float[Tensor, ""]:
    # expect-error: expected n = b * t, got b
    return F.cross_entropy(logits.view(-1, logits.size(-1)), targets[:, 0])


# one loss for each example, which can't be differentiated
def per_example(x: Int[Tensor, "b t"], y: Int[Tensor, "b t"]) -> None:
    model = Model(vocab=50, d=32, block_size=16)
    optimizer = torch.optim.AdamW(model.parameters(), lr=1e-3)
    assert x.size(1) <= 16
    loss = F.cross_entropy(model(x).transpose(1, 2), y, reduction="none")
    # expect-error: torch.Tensor.backward: Precondition not provable: prod(A) = b * t = 1
    loss.backward()
    optimizer.step()


def wrong_name(x: Float[Tensor, "b 3"]) -> None:
    model = nn.Linear(3, 1)
    # expect-error: unexpected keyword argument `learning_rate`
    optimizer = torch.optim.SGD(model.parameters(), learning_rate=0.1)
    model(x).sum().backward()
    optimizer.step()


# if micro_steps is 0, there's no loss
def accumulate(x: Float[Tensor, "b 3"]) -> float:
    model = nn.Linear(3, 1)
    micro_steps = 4 // 5
    # expect-error: the loop must run, for `loss` to be known after it
    for _ in range(micro_steps):
        loss = model(x).mean() / 4
        loss.backward()
    return loss.item()
