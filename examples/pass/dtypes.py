"""Arrays of ints, bools and floats, each converted where PyTorch needs it."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Bool, Float, Int
from torch import Tensor


class Tagger(nn.Module):
    def __init__(self, vocab: int, d: int, tags: int):
        super().__init__()
        self.embed = nn.Embedding(vocab, d)
        self.out = nn.Linear(d, tags)

    def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "b t tags"]:
        return self.out(self.embed(idx))


def masked_mean(x: Float[Tensor, "b t d"], mask: Bool[Tensor, "b t"]) -> Float[Tensor, "b d"]:
    weights = mask.float().unsqueeze(-1)
    return (x * weights).sum(dim=1) / weights.sum(dim=1).clamp(min=1.0)


def accuracy(logits, labels):
    return (logits.argmax(dim=-1) == labels).float().mean()


model = Tagger(50, 16, 5)
idx, tags = torch.randint(0, 50, (4, 9)), torch.randint(0, 5, (4, 9))
mask = idx != 0

logits = model(idx)
print(accuracy(logits, tags))
print(masked_mean(logits, mask).shape, (~mask).sum())

loss = F.cross_entropy(logits.view(-1, 5), tags.view(-1))
loss.backward()

# or the probability of each tag, as floats
smooth = 0.9 * F.one_hot(tags, 5).float() + 0.02
print(F.cross_entropy(logits.view(-1, 5), smooth.view(-1, 5)))
print(nn.CrossEntropyLoss()(logits.view(-1, 5), smooth.view(-1, 5)))

# ints divided are floats, and what a comparison gives is counted as ints
positions = torch.arange(9) / 9
print(positions.mean(), mask.sum(dim=1) // 2)
noise = torch.randn(4, 9, dtype=torch.float64)
print((noise.float() @ positions).std())
print(torch.arange(0, 1, 0.25).std())
