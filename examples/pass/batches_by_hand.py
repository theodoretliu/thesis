"""Batches taken with range(0, n, batch_size), whose last one may be smaller."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor
from torch.utils.data import DataLoader, TensorDataset


class Classifier(nn.Module):
    def __init__(self, d_in: int, classes: int):
        super().__init__()
        self.hidden = nn.Linear(d_in, 16)
        self.out = nn.Linear(16, classes)

    def forward(self, x: Float[Tensor, "n d_in"]) -> Float[Tensor, "n classes"]:
        return self.out(F.relu(self.hidden(x)))

    @torch.no_grad()
    def predict(self, x: Float[Tensor, "n d_in"], batch_size: int) -> Float[Tensor, "n classes"]:
        """One row for each of x's, whatever the batch size is."""
        outs = []
        for start in range(0, x.shape[0], batch_size):
            outs.append(self(x[start : start + batch_size]))
        return torch.cat(outs)


def train(model, x, y, epochs, batch_size):
    optimizer = torch.optim.SGD(model.parameters(), lr=0.1)
    n = len(x)
    for epoch in range(epochs):
        order = torch.randperm(n)
        for i in range(0, n, batch_size):
            ix = order[i : i + batch_size]
            loss = F.cross_entropy(model(x[ix]), y[ix])
            optimizer.zero_grad()
            loss.backward()
            optimizer.step()
        print(epoch, i, loss.item())


def evaluate(model, loader):
    logits, labels = [], []
    for x, y in loader:
        logits.append(model(x))
        labels.append(y)
    logits, labels = torch.cat(logits), torch.cat(labels)
    return (logits.argmax(dim=1) == labels).float().mean()


images, digits = torch.randn(50, 12), torch.randint(0, 10, (50,))
model = Classifier(12, 10)
train(model, images, digits, epochs=2, batch_size=16)
data = TensorDataset(images, digits)
print(evaluate(model, DataLoader(data, batch_size=16)))
print(model.predict(images, 16).view(50, 10).shape)

means = torch.cat([images[i : i + 16].mean(0, keepdim=True) for i in range(0, 50, 16)])
print(means.view(4, 12))

# from the last to the first, and counted
for i in range(49, -1, -1):
    images[i].view(3, 4)
for step, i in enumerate(range(0, 48, 16)):
    print(step, images[i : i + 16].view(16, 3, 4).shape)
