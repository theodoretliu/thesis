import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor


# t % n is what's over, and not what's missing. it would do if n divided t, which the
# checker may then ask of callers, so that's ruled out here
# expect-error: in chunks, `return x.view(b, (t + n - 1) // n, n, d)`
def chunks(x: Float[Tensor, "b t d"], n: int) -> Float[Tensor, "b (t+n-1)//n n d"]:
    b, t, d = x.shape
    assert n > 0 and t % n > 0
    x = F.pad(x, (0, 0, 0, t % n))
    return x.view(b, (t + n - 1) // n, n, d)


# where n divides t, this pads by n and not by 0
# expect-error: in one_more, `return x.view(b, (t + n - 1) // n, n, d)`
def one_more(x: Float[Tensor, "b t d"], n: int) -> Float[Tensor, "b (t+n-1)//n n d"]:
    b, t, d = x.shape
    assert n > 0
    x = F.pad(x, (0, 0, 0, n - t % n))
    return x.view(b, (t + n - 1) // n, n, d)


# the padding is still there
# expect-error: in uncropped
# expect-error: expected h, got
def uncropped(x: Float[Tensor, "b h"], n: int) -> Float[Tensor, "b h"]:
    assert n > 0
    return F.pad(x, (0, -x.size(1) % n))
