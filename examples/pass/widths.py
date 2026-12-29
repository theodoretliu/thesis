"""Blocks whose inner width is worked out with a float, as in torchvision's
ResNet: it's exact if 64 divides planes * base. That's required of the width
once, and then holds for its multiples."""

from jaxtyping import Float
from torch import Tensor, nn


class Block(nn.Module):
    def __init__(self, inplanes: int, planes: int, base: int):
        super().__init__()
        width = int(planes * (base / 64.0))
        self.inplanes, self.planes = inplanes, planes
        self.down = nn.Conv2d(inplanes, width, 1)
        self.up = nn.Conv2d(width, planes, 1)

    def forward(
        self, x: Float[Tensor, "b {self.inplanes} h w"]
    ) -> Float[Tensor, "b {self.planes} h w"]:
        return self.up(self.down(x).relu())


class Net(nn.Module):
    def __init__(self, width: int, base: int):
        super().__init__()
        self.width = width
        self.layer1 = Block(3, width, base)
        self.layer2 = Block(width, 2 * width, base)
        self.layer3 = Block(2 * width, 8 * width, base)

    def forward(self, x: Float[Tensor, "b 3 h w"]) -> Float[Tensor, "b {8*self.width} h w"]:
        return self.layer3(self.layer2(self.layer1(x)))


def small() -> Net:
    return Net(16, 128)
