"""State a module keeps between calls: attributes that forward reassigns and
writes into."""

import torch
from jaxtyping import Float
from torch import Tensor, nn


# reads back everything written so far. the checker infers what the caller must
# ensure: b <= max_batch, start >= 0 and start + t <= max_len
class Cache(nn.Module):
    def __init__(self, max_batch: int, max_len: int, d: int):
        super().__init__()
        self.kept = torch.zeros(max_batch, max_len, d)

    def forward(self, x: Float[Tensor, "b t d"], start: int) -> Float[Tensor, "b {start}+t d"]:
        b, t, _ = x.shape
        self.kept = self.kept.to(x)
        self.kept[:b, start : start + t] = x
        return self.kept[:b, : start + t]


# a caller's own preconditions follow from its callees'
class Reader(nn.Module):
    def __init__(self, max_batch: int, max_len: int, d: int):
        super().__init__()
        self.cache = Cache(max_batch, max_len, d)
        self.proj = nn.Linear(d, d)

    def forward(self, x: Float[Tensor, "b t d"], start: int) -> Float[Tensor, "b d"]:
        seen = self.cache(self.proj(x), start)
        return seen.sum(dim=1)


class RunningMean(nn.Module):
    def __init__(self, d: int, momentum: float = 0.1):
        super().__init__()
        self.momentum = momentum
        self.register_buffer("mean", torch.zeros(d))

    def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
        if self.training:
            self.mean = (1 - self.momentum) * self.mean + self.momentum * x.mean(dim=0)
        return x - self.mean
