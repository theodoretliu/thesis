"""Token ids, positions and labels that fit the embeddings and classes they're for."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float, Int
from torch import Tensor
from torch.utils.data import DataLoader, TensorDataset


class TokenModel(nn.Module):
    def __init__(self, vocab: int, block: int, dim: int):
        super().__init__()
        self.block = block
        self.tokens = nn.Embedding(vocab, dim)
        self.positions = nn.Embedding(block, dim)
        self.head = nn.Linear(dim, vocab)

    def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "b t vocab"]:
        b, t = idx.shape
        x = self.tokens(idx) + self.positions(torch.arange(t, device=idx.device))
        return self.head(x)

    def crop(self, idx: Int[Tensor, "b t"]) -> Int[Tensor, "b 1"]:
        # however long idx is, the positions fit
        logits = self(idx[:, -self.block :])
        return logits[:, -1].argmax(dim=-1, keepdim=True)


class Wrapped(nn.Module):
    def __init__(self, n: int):
        super().__init__()
        self.model = TokenModel(2 * n, 16, 8)

    def forward(
        self, idx: Int[Tensor, "b t"], targets: Int[Tensor, "b t"]
    ) -> Float[Tensor, ""]:
        logits = self.model(idx)
        return F.cross_entropy(logits.flatten(0, 1), targets.flatten())


vocab_size, block_size = 50, 16
corpus = torch.randint(0, vocab_size, (1000,))


def get_batch(size):
    ix = torch.randint(len(corpus) - block_size, (size,))
    x = torch.stack([corpus[i : i + block_size] for i in ix])
    y = torch.stack([corpus[i + 1 : i + block_size + 1] for i in ix])
    return x, y


model = TokenModel(vocab_size, block_size, 8)
wrapped = Wrapped(25)
for step in range(3):
    xb, yb = get_batch(4)
    loss = F.cross_entropy(model(xb).view(-1, vocab_size), yb.view(-1))
    wrapped(xb, yb).backward()
model.crop(corpus[None, :40])

# a part of torch.arange has smaller values than the whole
everything = torch.arange(100)[None]
model(everything[:, :16])

images, labels = torch.randn(40, 6), torch.randint(0, 10, (40,))
classify = nn.Linear(6, 10)
loader = DataLoader(TensorDataset(images, labels), batch_size=8, shuffle=True)
for x, y in loader:
    nn.CrossEntropyLoss()(classify(x), y)
    F.nll_loss(F.log_softmax(classify(x), dim=1), y)
F.one_hot(labels, num_classes=10)

model(torch.randint(0, 48, (4, 16)) + 2)

# what changes the values, or looks at them first, may make them fit
large = torch.randint(0, 80, (4, 16))
model(large % 50)
model(large.clamp(max=49))
large[large >= 50] = 0
model(large)
