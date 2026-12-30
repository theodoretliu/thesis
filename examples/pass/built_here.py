import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


class Net(nn.Module):
    def __init__(self, d_in: int, d_out: int, heads: int = 1):
        super().__init__()
        assert d_in % heads == 0
        self.heads = heads
        self.proj = nn.Linear(d_in, d_out)

    def forward(self, x: Float[Tensor, "b d_in"]) -> Float[Tensor, "b d_out"]:
        b, d = x.shape
        return self.proj(x.view(b, self.heads, d // self.heads).reshape(b, d))


def small(d_out: int = 10) -> Net:
    net = Net(64, d_out, heads=4)
    net.eval()
    return net


# a test of a network
def check_small() -> None:
    net = small().to("cuda")
    with torch.no_grad():
        y = net(torch.randn(2, 64))
    assert y.shape == (2, 10)


# the network has the sizes that it was made with, whatever happens to d
def two_sizes(x: Float[Tensor, "b 64"]) -> Float[Tensor, "b 16"]:
    d = 32
    first = Net(64, d)
    d = 16
    second = Net(32, d)
    return second(first(x))


def either(x: Float[Tensor, "b d"], deep: bool) -> Float[Tensor, "b 10"]:
    if deep:
        net = nn.Sequential(nn.Linear(x.size(1), 128), nn.ReLU(), nn.Linear(128, 10))
    else:
        net = nn.Linear(x.size(1), 10)
    return nn.Softmax(dim=-1)(net(x))
