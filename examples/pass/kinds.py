"""Names that hold different kinds of thing: arrays, networks, numbers, lists,
functions and None. Each is used as what it is."""

import math

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor


class Net(nn.Module):
    def __init__(self, d: int, classes: int):
        super().__init__()
        self.hidden = nn.Linear(d, 16)
        self.out = nn.Linear(16, classes)

    def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n classes"]:
        return self.out(F.relu(self.hidden(x)))


def run(net, x, labels=None, reduce="mean"):
    logits = net(x)
    if labels is None:
        return logits, None
    loss = F.cross_entropy(logits, labels)
    if reduce == "log":
        loss = loss.log()
    return logits, loss


def norm(net):
    total = 0.0
    for p in net.parameters():
        total += p.norm().item() ** 2
    return math.sqrt(total)


net = Net(8, 3)
x, labels = torch.randn(10, 8), torch.randint(0, 3, (10,))

logits, loss = run(net, x, labels)
loss.backward()
print(f"{loss.item():.3f}", norm(net), net.hidden.weight.shape)

# without labels there's no loss
logits, loss = run(net, x)
if loss is not None:
    print(loss.item())

losses = []
for scale in (0.5, 1.0, 2.0):
    logits, loss = run(net, x * scale, labels, reduce="log")
    losses.append(loss)
print(torch.stack(losses).mean(), len(losses))

# a function in a variable, and a network that's one of two
activation = torch.tanh if len(losses) > 2 else F.relu
print(activation(x).shape)
model = net if x.mean().item() > 0 else nn.Linear(8, 3)
print(model(x).shape)
