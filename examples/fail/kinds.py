"""Names used as something they aren't, and names that PyTorch doesn't have."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor


class Net(nn.Module):
    def __init__(self, d: int, classes: int):
        super().__init__()
        self.out = nn.Linear(d, classes)

    def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n classes"]:
        # expect-error: in Net.forward: `x` is an array, which has no `softmin`
        return self.out(x).softmax(-1) + x.softmin()


def run(net, x, labels=None):
    logits = net(x)
    if labels is None:
        return logits, None
    return logits, F.cross_entropy(logits, labels)


def train(net, x, labels):
    # expect-error: `net` is an array, which has no `parameters` (`train` is called on line 64)
    optimizer = torch.optim.SGD(net.parameters(), lr=0.1)
    _, loss = run(net, x, labels)
    loss.backward()
    optimizer.step()


net = Net(8, 3)
x, labels = torch.randn(10, 8), torch.randint(0, 3, (10,))

# expect-error: `loss` is None, which has no `backward`
logits, loss = run(net, x)
loss.backward()

# expect-error: `total` is a number, which has no `backward`
total = 0.0
for i in range(3):
    total += run(net, x, labels)[1].item()
total.backward()

# expect-error: `outs` is a list, which has no `mean`
outs = [net(x) for _ in range(3)]
print(outs.mean())

# expect-error: `x.shape` is a shape, so it can't be called
print(x.shape(0))

# expect-error: has no `torch.nn.functional.swish`
print(F.swish(x))

# expect-error: `net` is a `Net`, which has no `view` (arrays have one)
print(net.view(-1))

# expect-error: `run(x)`: missing argument `x`
run(x)

train(x, net, labels)

# expect-error: `x` is an array, so it can't be called
print(x(net))

# expect-error: `F.relu` takes an array here, and `net.out` is a `Linear`
print(F.relu(net.out))
