"""Mistakes in a script without any shapes in it, in the style of PyTorch's own examples."""

import torch
import torch.nn as nn
import torch.nn.functional as F


class Net(nn.Module):
    def __init__(self):
        super(Net, self).__init__()
        self.out = nn.Linear(8, 10)

    def forward(self, x):
        # expect-error: a `Linear` takes floats, and `x` is an array of int64
        return self.out(x)


def attention(q: torch.Tensor, k: torch.Tensor, v: torch.Tensor) -> torch.Tensor:
    # expect-error: in attention, `scores = q @ k`
    scores = q @ k
    return F.softmax(scores, dim=-1) @ v


def describe(settings: dict) -> str:
    return ", ".join(f"{k}={v}" for k, v in settings.items())


if __name__ == "__main__":
    x = torch.randn(2, 5, 8)
    attention(x, x, x)
    net = Net()
    ids = torch.arange(8)
    net(ids)
