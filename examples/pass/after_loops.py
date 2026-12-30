"""Values that a loop leaves behind: the last loss, the last batch, a `break`."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor
from torch.utils.data import DataLoader, TensorDataset


def halve(x: Float[Tensor, "n d"], steps: int) -> Float[Tensor, "steps d"]:
    for step in range(steps):
        row = x.mean(dim=0)
        rows = row.expand(step + 1, x.size(1))
    return rows


def solve(a: Float[Tensor, "n n"], b: Float[Tensor, "n"], tol: float) -> Float[Tensor, "n"]:
    x = torch.zeros(b.size(0))
    for _ in range(100):
        residual = b - a @ x
        x = x + 0.1 * residual
        if residual.abs().max() < tol:
            break
    return x - residual


model = nn.Linear(8, 10)
optimizer = torch.optim.SGD(model.parameters(), lr=0.1)
data = TensorDataset(torch.randn(100, 8), torch.randint(0, 10, (100,)))
loader = DataLoader(data, batch_size=32, shuffle=True)

loss = 0
for epoch in range(3):
    for step, (x, y) in enumerate(loader):
        logits = model(x)
        loss = F.cross_entropy(logits, y)
        optimizer.zero_grad()
        loss.backward()
        optimizer.step()
        if step > 2:
            break
    correct = (logits.argmax(dim=1) == y).float().mean()
    print(f"epoch {epoch}: loss {loss.item():.3f}, accuracy {correct.item():.3f}")

print(f"last of {epoch + 1} epochs: {loss.item():.3f}")
probs = logits.softmax(dim=-1)
print(probs[torch.arange(len(y)), y].mean(), model(x).shape)
print(halve(x, 4).reshape(2, 16).shape)
print(solve(torch.eye(8), x[0], 1e-3).shape)
