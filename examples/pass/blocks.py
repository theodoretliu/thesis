"""Modules made of what their constructors are given: a class, a module that
may be None, a list of ints and a flag. See docs/36-resnet.md."""

from typing import Callable, List, Optional, Type, Union

import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


class Plain(nn.Module):
    expansion: int = 1

    def __init__(
        self,
        i: int,
        o: int,
        stride: int = 1,
        shortcut: Optional[
            Callable[
                [Float[Tensor, "b i h w"]], Float[Tensor, "b o (h-1)//stride+1 (w-1)//stride+1"]
            ]
        ] = None,
    ) -> None:
        super().__init__()
        # without a shortcut, the input is added as it is
        assert shortcut is not None or (stride == 1 and i == o)
        self.conv = nn.Conv2d(i, o, 3, stride=stride, padding=1)
        self.shortcut = shortcut
        self.stride = stride

    def forward(
        self, x: Float[Tensor, "b i h w"]
    ) -> Float[Tensor, "b o (h-1)//{self.stride}+1 (w-1)//{self.stride}+1"]:
        y = self.conv(x)
        if self.shortcut is not None:
            x = self.shortcut(x)
        return y + x


class Wide(nn.Module):
    expansion: int = 2

    def __init__(
        self,
        i: int,
        o: int,
        stride: int = 1,
        shortcut: Optional[
            Callable[
                [Float[Tensor, "b i h w"]], Float[Tensor, "b 2*o (h-1)//stride+1 (w-1)//stride+1"]
            ]
        ] = None,
    ) -> None:
        super().__init__()
        assert shortcut is not None or (stride == 1 and i == o * self.expansion)
        self.net = nn.Sequential(
            nn.Conv2d(i, o, 3, stride=stride, padding=1),
            nn.ReLU(),
            nn.Conv2d(o, o * self.expansion, 1),
        )
        self.shortcut = shortcut
        self.stride = stride
        self.out = o * self.expansion

    def forward(
        self, x: Float[Tensor, "b i h w"]
    ) -> Float[Tensor, "b {self.out} (h-1)//{self.stride}+1 (w-1)//{self.stride}+1"]:
        y = self.net(x)
        if self.shortcut is not None:
            x = self.shortcut(x)
        return y + x


class Net(nn.Module):
    def __init__(
        self, block: Type[Union[Plain, Wide]], depths: List[int], classes: int, norm: bool = False
    ) -> None:
        super().__init__()
        self.channels = 16
        self.stem = nn.Conv2d(3, self.channels, 3, padding=1)
        self.stage1 = self.stage(block, 16, depths[0])
        self.stage2 = self.stage(block, 32, depths[1], stride=2)
        if norm:
            self.norm = nn.BatchNorm2d(32 * block.expansion)
        else:
            self.norm = None
        self.head = nn.Linear(32 * block.expansion, classes)

    def stage(
        self, block: Type[Union[Plain, Wide]], o: int, depth: int, stride: int = 1
    ) -> nn.Sequential:
        shortcut = None
        if stride != 1 or self.channels != o * block.expansion:
            shortcut = nn.Conv2d(self.channels, o * block.expansion, 1, stride=stride)
        layers = [block(self.channels, o, stride, shortcut)]
        self.channels = o * block.expansion
        for _ in range(1, depth):
            layers.append(block(self.channels, o))
        return nn.Sequential(*layers)

    def forward(self, x: Float[Tensor, "b 3 h w"]) -> Float[Tensor, "b {self.head.out_features}"]:
        x = self.stage2(self.stage1(self.stem(x)))
        if self.norm is not None:
            x = self.norm(x)
        return self.head(x.flatten(2).mean(2))


def small(classes: int) -> Net:
    return Net(Plain, [2, 2], classes)


def wide(classes: int) -> Net:
    return Net(Wide, [3, 4], classes, norm=True)
