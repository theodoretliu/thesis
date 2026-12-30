"""Token ids, positions and labels that are too large."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float, Int
from torch import Tensor
from torch.utils.data import DataLoader, TensorDataset


class TokenModel(nn.Module):
    def __init__(self, vocab: int, block: int, dim: int):
        super().__init__()
        self.tokens = nn.Embedding(vocab, dim)
        self.positions = nn.Embedding(block, dim)
        self.head = nn.Linear(dim, vocab)

    def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "b t vocab"]:
        x = self.tokens(idx) + self.positions(torch.arange(idx.size(1)))
        return self.head(x)


class Wrapped(nn.Module):
    def __init__(self, n: int):
        super().__init__()
        self.model = TokenModel(2 * n, 16, 8)

    def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "1 t 2*n"]:
        return self.model(idx[0][None])


tokens = torch.randint(0, 65, (4, 16))
model = TokenModel(50, 16, 8)
# expect-error: in the top level, `model(tokens)`: TokenModel.forward: this call can fail: what it calls needs idx.max() = 64 < vocab = 50
model(tokens)
# expect-error: Wrapped.forward: this call can fail: what it calls needs idx[...].max() = 64 < 2 * n = 60
Wrapped(30)(tokens)
# expect-error: this call always fails: what it calls asserts t - 1 = 16 < block = 16
model(torch.randint(0, 50, (4, 17)))

images, labels = torch.randn(40, 6), torch.randint(0, 11, (40,))
classify = nn.Linear(6, 10)
for x, y in DataLoader(TensorDataset(images, labels), batch_size=8):
    # expect-error: overload 2: this call can fail: it needs target.max() = 10 < c = 10
    loss = F.cross_entropy(classify(x), y)
# expect-error: it needs tensor.max() = 10 < num_classes = 10
F.one_hot(labels, num_classes=10)
