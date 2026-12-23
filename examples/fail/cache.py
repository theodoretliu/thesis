"""Mistakes with attributes that a method reassigns or writes into."""

import torch
from jaxtyping import Float
from torch import Tensor, nn

# expect-error: cache.py:25: in Cache.forward, `self.kept = x`: operator.setattr
# expect-error: cache.py:31: in Cache.whole_batch, `self.kept[:, start : start + t] = x`
# expect-error: cache.py:36: in Cache.behind, `return self.kept[: x.size(0), :start]`
# expect-error: cache.py:39: in Cache.reset: `self.kept` can't be None, since `__init__` assigns an array
# expect-error: cache.py:42: in Cache.grow, `self.size = self.size + 1`
# expect-error: cache.py:45: in Cache.remember: `self.last` must be assigned in `__init__` too


class Cache(nn.Module):
    def __init__(self, max_batch: int, max_len: int, d: int):
        super().__init__()
        self.size = max_len
        self.kept = torch.zeros(max_batch, max_len, d)

    # the other methods rely on the shape __init__ gave it
    def forward(self, x: Float[Tensor, "b t d"]) -> Float[Tensor, "b t d"]:
        # (only one batch is ever as big as max_batch)
        x = x + 1
        self.kept = x
        return x

    # b would have to be max_batch, or 1
    def whole_batch(self, x: Float[Tensor, "b t d"], start: int) -> None:
        t = x.size(1)
        self.kept[:, start : start + t] = x

    # leaves out the t that were just written
    def behind(self, x: Float[Tensor, "b t d"], start: int) -> Float[Tensor, "b {start}+t d"]:
        self.kept[: x.size(0), start : start + x.size(1)] = x
        return self.kept[: x.size(0), :start]

    def reset(self) -> None:
        self.kept = None

    def grow(self) -> None:
        self.size = self.size + 1

    def remember(self, x: Float[Tensor, "d"]) -> None:
        self.last = x
