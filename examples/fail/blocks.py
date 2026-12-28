from typing import Callable, Optional, Type, Union

import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


class Plain(nn.Module):
    expansion: int = 1

    def __init__(self, i: int, o: int) -> None:
        super().__init__()
        self.conv = nn.Conv2d(i, o, 1)

    def forward(self, x: Float[Tensor, "b i h w"]) -> Float[Tensor, "b o h w"]:
        return self.conv(x)


class Wide(nn.Module):
    expansion: int = 2

    def __init__(self, i: int, o: int) -> None:
        super().__init__()
        self.conv = nn.Conv2d(i, o * self.expansion, 1)

    def forward(self, x: Float[Tensor, "b i h w"]) -> Float[Tensor, "b 2*o h w"]:
        return self.conv(x)


# expect-error: in Net[block=Wide].forward, `return self.last(self.first(x))`
class Net(nn.Module):
    """It should be 8 * block.expansion, which only matters for Wide."""

    def __init__(self, block: Type[Union[Plain, Wide]], o: int) -> None:
        super().__init__()
        self.first = block(3, 8)
        self.last = nn.Conv2d(8, o, 1)

    def forward(self, x: Float[Tensor, "b 3 h w"]) -> Float[Tensor, "b o h w"]:
        return self.last(self.first(x))


# expect-error: in Residual[shortcut=None].forward, `return self.conv(x) + x`
class Residual(nn.Module):
    """Nothing says that i == o without a shortcut."""

    def __init__(
        self,
        i: int,
        o: int,
        shortcut: Optional[Callable[[Float[Tensor, "b i h w"]], Float[Tensor, "b o h w"]]] = None,
    ) -> None:
        super().__init__()
        self.conv = nn.Conv2d(i, o, 1)
        self.shortcut = shortcut

    def forward(self, x: Float[Tensor, "b i h w"]) -> Float[Tensor, "b o h w"]:
        if self.shortcut is not None:
            return self.conv(x) + self.shortcut(x)
        return self.conv(x) + x


# expect-error: in Strided.__init__, `nn.Conv2d(3, 8, 1, stride=2)`
class Strided(nn.Module):
    """The shortcut halves the image, and Residual's convolution doesn't."""

    def __init__(self) -> None:
        super().__init__()
        self.block = Residual(3, 8, nn.Conv2d(3, 8, 1, stride=2))

    def forward(self, x: Float[Tensor, "b 3 h w"]) -> Float[Tensor, "b 8 h w"]:
        return self.block(x)
