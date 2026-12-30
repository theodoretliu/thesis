"""Arrays whose dtype PyTorch refuses, though their shapes are right."""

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
        # expect-error: in Tagger.forward: an `Embedding` takes int64
        return self.out(self.embed(idx / 2))


def padded(x: Float[Tensor, "b t"], mask: Bool[Tensor, "b t"]) -> Float[Tensor, "b t"]:
    # expect-error: in padded: `-` doesn't take bools (`~x` is the opposite of a mask)
    return x * (1 - mask)


def accuracy(logits, labels):
    # expect-error: in accuracy: `mean` takes an array of floats
    return (logits.argmax(dim=-1) == labels).mean()


logits, labels = torch.randn(10, 5), torch.randint(0, 5, (10,))
print(accuracy(logits, labels))

# expect-error: a `Linear` takes floats, and `F.one_hot(labels, 5)` is an array of int64
net = nn.Linear(5, 3)
net(F.one_hot(labels, 5))

# expect-error: the weights of a `Linear` are float32, and `x` is an array of float64
x = torch.zeros(10, 5, dtype=torch.float64)
net(x)

# expect-error: `@` takes arrays of one dtype
print(logits.T @ labels)

# expect-error: `binary_cross_entropy_with_logits` takes floats for `target`
F.binary_cross_entropy_with_logits(logits, F.one_hot(labels, 5))

# expect-error: `/=` can't change `labels`, an array of int64, to one of float32
labels /= 2

# expect-error: only floats have gradients
hits = (logits.argmax(dim=1) == 3).sum()
hits.backward()

# expect-error: an index has ints or bools, and `half` is an array of float32
half = torch.arange(5) / 2
print(logits[half])

# a target of floats has the probability of each class
# expect-error: in the top level, `F.cross_entropy(logits, targets)`
targets = torch.ones(10)
F.cross_entropy(logits, targets)
