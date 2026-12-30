"""`try`, as training scripts use it: to stop early, to fall back, and to clean up."""

import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


def lookup(name: str) -> None:
    if len(name) == 0:
        raise KeyError(name)


def scaled(x: Float[Tensor, "n d"], name: str) -> Float[Tensor, "n d"]:
    try:
        lookup(name)
        return x * 2
    except KeyError:
        return x


def summed(x: Float[Tensor, "n d"]) -> Float[Tensor, "n n"]:
    try:
        return x @ x.T
    finally:
        print("done")


def either(x: Float[Tensor, "n d"], name: str) -> Float[Tensor, "k d"]:
    try:
        lookup(name)
        y = x[:1]
    except KeyError:
        y = x
    return y.relu()


net = nn.Linear(4, 2)
optimizer = torch.optim.SGD(net.parameters(), lr=0.1)
x = torch.randn(3, 4)
try:
    for step in range(3):
        loss = net(scaled(x, "a")).sum()
        optimizer.zero_grad()
        loss.backward()
        optimizer.step()
except KeyboardInterrupt:
    print(f"stopped at {step}")
print(net(x).shape, summed(x).shape)
