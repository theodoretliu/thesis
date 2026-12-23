import torch
import torch.nn as nn
from jaxtyping import Float, Int
from torch import Tensor


class LM(nn.Module):
    def __init__(self, vocab: int, context: int):
        super().__init__()
        self.context = context
        self.table = nn.Embedding(vocab, vocab)
        self.pos = nn.Parameter(torch.zeros(context, vocab))

    def forward(self, idx: Int[Tensor, "b context"]) -> Float[Tensor, "b context vocab"]:
        return self.table(idx) + self.pos

    def next_logits(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "b vocab"]:
        # a prompt shorter than the context isn't padded
        window = idx if idx.size(1) <= self.context else idx[:, -self.context :]
        return self(window)[:, -1]


# expect-error: in LM.next_logits, `return self(window)[:, -1]`: LM.forward: Could not type check: parameter idx
