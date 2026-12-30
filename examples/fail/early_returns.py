"""Mistakes in what early returns give."""

import torch
import torch.nn as nn


def make_model(name, d_in, d_out):
    if name == "linear":
        return nn.Linear(d_in, d_out)
    # expect-error: in make_model: the call on line 33 always gets to this `raise`
    raise ValueError(f"unknown model: {name}")


def pool(x, how="mean"):
    if how == "mean":
        return x.mean(dim=1)
    return x.flatten(1)


def squash(x, limit):
    if x.max() < limit:
        return x
    # expect-error: in squash, `return (x / x.max()).view(8, -1, 3)`: torch.Tensor.view
    return (x / x.max()).view(8, -1, 3)


images = torch.randn(32, 6, 8)
model = make_model("linear", 8, 10)
print(model(pool(images)).shape)
# expect-error: in the top level, `print(model(pool(images, how="flat")).shape)`: torch.nn.Linear.forward
print(model(pool(images, how="flat")).shape)
print(squash(pool(images), 1.0))
other = make_model("conv", 8, 10)
