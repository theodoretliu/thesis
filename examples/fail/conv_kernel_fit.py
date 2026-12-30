import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor


# for a 2x2 image the 5x5 kernel doesn't fit, even padded by 1
# expect-error: Precondition not provable: (dilation_h * (kh - 1)) + 1 = 5 <= h + (2 * padding_h) = h + 2
def strided(
    x: Float[Tensor, "n c h w"], k: Float[Tensor, "o c 5 5"]
) -> Float[Tensor, "n o (h-3)//2+1 (w-3)//2+1"]:
    return F.conv2d(x, k, stride=2, padding=1)
