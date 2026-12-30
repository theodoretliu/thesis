"""Functions without annotations that return early, or by what a call gives them."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor


class Residual(nn.Module):
    def __init__(self, dim: int):
        super().__init__()
        self.linear = nn.Linear(dim, dim)

    def forward(self, x: Float[Tensor, "*batch dim"]) -> Float[Tensor, "*batch dim"]:
        return x + F.relu(self.linear(x))


def make_model(name, d_in, d_out, wide=False):
    if name == "linear":
        return nn.Linear(d_in, d_out)
    if name == "mlp":
        d = 64 if wide else 16
        return nn.Sequential(nn.Linear(d_in, d), Residual(d), nn.Linear(d, d_out))
    raise ValueError(f"unknown model: {name}")


def pool(x, how="mean"):
    if how == "mean":
        return x.mean(dim=1)
    elif how == "last":
        return x[:, -1]
    return x.flatten(1)


def run(model, x, labels=None):
    logits = model(x)
    if labels is None:
        return logits, None
    loss = F.cross_entropy(logits, labels)
    return logits, loss


def scaled(x, limit):
    largest = x.abs().max()
    if largest <= limit:
        return x
    x = x / largest
    return x * limit


@torch.no_grad()
def report(model, x, labels, verbose=False):
    logits, loss = run(model, x, labels)
    if not verbose:
        return loss.item()
    hits = (logits.argmax(dim=-1) == labels).sum()
    print(f"{hits.item()} of {len(labels)} right")
    return loss.item()


images = torch.randn(32, 6, 8)
labels = torch.randint(0, 10, (32,))

small = make_model("linear", 8, 10)
large = make_model("mlp", 6 * 8, 10, wide=True)

logits, loss = run(small, pool(images), labels)
loss.backward()
print(logits.shape, run(small, pool(images, "last"))[0].shape)

flat = scaled(pool(images, how="none"), 1.0)
predictions, _ = run(large, flat)
print(predictions.argmax(dim=1).shape)
print(report(large, flat, labels), report(small, pool(images), labels, verbose=True))
