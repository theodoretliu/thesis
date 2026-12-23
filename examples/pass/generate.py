"""Autoregressive generation: a loop that appends one token per iteration, so
the sequence's length after it is the prompt's plus the number of
iterations."""

from typing import Optional

import torch
import torch.nn as nn
from jaxtyping import Float, Int
from torch import Tensor
from torch.nn import functional as F


class Bigram(nn.Module):
    def __init__(self, vocab: int, context: int):
        super().__init__()
        self.context = context
        self.table = nn.Embedding(vocab, vocab)

    def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "b t vocab"]:
        assert idx.size(1) <= self.context
        return self.table(idx)

    @torch.no_grad()
    def generate(
        self, idx: Int[Tensor, "b t"], steps: int, top_k: Optional[int] = None
    ) -> Int[Tensor, "b n"]:
        assert steps >= 0
        start = idx
        for _ in range(steps):
            # at most the last `context` tokens
            window = idx if idx.size(1) <= self.context else idx[:, -self.context :]
            logits = self(window)[:, -1, :]
            if top_k is not None:
                v, _ = torch.topk(logits, min(top_k, logits.size(-1)))
                logits[logits < v[:, [-1]]] = -float("inf")
            idx_next = torch.multinomial(F.softmax(logits, dim=-1), num_samples=1)
            idx = torch.cat((idx, idx_next), dim=1)
        # the checker knows the length: the prompt's plus one per step
        out: Int[Tensor, "b t+steps"] = idx
        return torch.cat((start, out[:, start.size(1) :]), dim=1)


def sinusoid_table(rows: int, d: int) -> Float[Tensor, "rows d"]:
    table = torch.zeros(rows, d)
    for i in range(rows):
        table[i : i + 1] = torch.sin(torch.arange(d) * i)
    return table
