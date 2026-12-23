import torch
from jaxtyping import Int
from torch import Tensor


def extend(idx: Int[Tensor, "b t"], n: int) -> Int[Tensor, "b t+n"]:
    assert n >= 0
    for _ in range(n):
        # appends the whole last half each time, not one token
        idx = torch.cat((idx, idx[:, idx.size(1) // 2 :]), dim=1)
    return idx


# expect-error: in extend, `for _ in range(n): ...`: `idx` must keep its shape in the loop, or grow by the same amount
