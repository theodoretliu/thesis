"""Networks whose weights are converted, by whatever name they're called."""

import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


class Net(nn.Module):
    def __init__(self):
        super().__init__()
        self.inner = nn.Linear(4, 4)
        self.out = nn.Linear(4, 4)

    def forward(self, x: Float[Tensor, "n 4"]) -> Float[Tensor, "n 4"]:
        # expect-error: the weights of a `Linear` are float16, and `x` is an array of float32
        return self.out(self.inner(x).relu())


def for_inference(model):
    model.half()
    return model.eval()


x = torch.randn(3, 4)
net = Net()
net(x)

try:
    fast = for_inference(net)
    fast(x.half())
    net(x)  # the same network as fast
except KeyboardInterrupt:
    print("stopped")

double = nn.Linear(4, 4, dtype=torch.float64)
# expect-error: the weights of a `Linear` are float64, and `x` is an array of float32
double(x)
# expect-error: `double` is a `Linear`, whose weights can't be int64
double.to(torch.long)
