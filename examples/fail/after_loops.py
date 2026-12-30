"""Mistakes with what a loop leaves behind."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor
from torch.utils.data import DataLoader, TensorDataset


def last(x: Float[Tensor, "n d"], steps: int) -> Float[Tensor, "steps d"]:
    for step in range(steps):
        rows = x.mean(dim=0).expand(step, x.size(1))
    # expect-error: in last, `return rows`: return value
    return rows


model = nn.Linear(8, 10)
data = TensorDataset(torch.randn(100, 8), torch.randint(0, 10, (100,)))

for x, y in DataLoader(data, batch_size=30):
    losses = F.cross_entropy(model(x), y, reduction="none")
# expect-error: `print(losses.item())`: torch.Tensor.item
print(losses.item())
# the last batch may be smaller
# expect-error: `print(x.view(30, 2, 4))`: torch.Tensor.view
print(x.view(30, 2, 4))

for batch, _ in DataLoader(data, batch_size=200, drop_last=True):
    # expect-error: `for batch, _ in DataLoader(data, batch_size=200, drop_last=True): ...`: the loop never runs, so `logits` isn't defined after it
    logits = model(batch)
print(logits)
