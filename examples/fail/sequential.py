import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


# expect-error: in Down.forward
# expect-error: `self.layers(x)` must keep its shape in the loop
class Down(nn.Module):
    """Each layer halves the image, so it isn't h // 2 for more than one."""

    def __init__(self, c: int, n: int) -> None:
        super().__init__()
        self.layers = nn.Sequential(*[nn.Conv2d(c, c, 2, stride=2) for _ in range(n)])

    def forward(self, x: Float[Tensor, "b c h w"]) -> Float[Tensor, "b c h//2 w//2"]:
        return self.layers(x)
