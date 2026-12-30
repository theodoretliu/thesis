import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


def windows(x: Float[Tensor, "b h w"], n: int) -> Float[Tensor, "b h w"]:
    b, h, w = x.shape
    assert n > 0 and h % n == 0, "whole windows"
    return x.view(b, h // n, n, w).reshape(b, h, w)


# only a layer with windows asserts that they're whole
class Layer(nn.Module):
    def __init__(self, size: int, window: int):
        super().__init__()
        self.window = window
        self.proj = nn.Linear(size, size)

    def forward(self, x: Float[Tensor, "b h size"]) -> Float[Tensor, "b h size"]:
        if self.window > 0:
            x = windows(x, self.window)
        return self.proj(x)


class Net(nn.Module):
    def __init__(self, size: int, patch: int, window: int):
        super().__init__()
        self.conv = nn.Conv2d(1, 1, patch, stride=patch)
        self.local = Layer(size // patch, window)
        self.whole = Layer(size // patch, 0)

    def forward(
        self, x: Float[Tensor, "b 1 size size"]
    ) -> Float[Tensor, "b size//patch size//patch"]:
        return self.whole(self.local(self.conv(x)[:, 0]))


# forward is checked for what each of these makes: 224 // 16 is 14
def small() -> Net:
    return Net(224, 16, 7)


def without_windows() -> Net:
    return Net(224, 16, 0)


def any_window(k: int) -> Net:
    assert k > 0
    return Net(k * 64, 64, k)


# what a branch asserts is only asked of the calls that go there
def paired(x: Float[Tensor, "b n"], groups: int) -> Float[Tensor, "b n"]:
    b, n = x.shape
    if groups > 1:
        assert n % 2 == 0, "pairs"
        x = x.view(b, 2, n // 2).flip(1).reshape(b, n)
    return x


def odd(x: Float[Tensor, "b 7"]) -> Float[Tensor, "b 7"]:
    return paired(x, 1)
