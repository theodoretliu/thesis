import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


class Net(nn.Module):
    def __init__(self, d_in: int, d_out: int, heads: int = 1):
        super().__init__()
        assert d_in % heads == 0
        self.proj = nn.Linear(d_in, d_out)

    def forward(self, x: Float[Tensor, "b d_in"]) -> Float[Tensor, "b d_out"]:
        return self.proj(x)


# expect-error: in wrong_input, `y = net(torch.randn(2, 63))`
def wrong_input() -> None:
    net = Net(64, 10)
    y = net(torch.randn(2, 63))


# expect-error: in wrong_heads, `Net(64, 10, heads=7)`: Net.__init__: this call always fails
def wrong_heads() -> None:
    net = Net(64, 10, heads=7)


# first gives 32, and not what d is by then
# expect-error: in renamed, `return second(first(x))`
def renamed(x: Float[Tensor, "b 64"]) -> Float[Tensor, "b 16"]:
    d = 32
    first = Net(64, d)
    d = 16
    second = Net(d, d)
    return second(first(x))


# expect-error: in one_of_two, `return net(x)`
def one_of_two(x: Float[Tensor, "b 64"], deep: bool) -> Float[Tensor, "b 10"]:
    if deep:
        net = nn.Sequential(nn.Linear(64, 128), nn.ReLU(), nn.Linear(128, 10))
    else:
        net = nn.Linear(128, 10)
    return net(x)
