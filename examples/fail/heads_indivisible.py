import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


class Heads(nn.Module):
    # without `assert d_model % h == 0`, h heads of d_model // h dims may not
    # fill d_model, so forward requires it, as an inferred precondition
    def __init__(self, d_model: int, h: int):
        super().__init__()
        self.h = h
        self.d_k = d_model // h
        self.proj = nn.Linear(d_model, d_model)

    def forward(self, x: Float[Tensor, "b n d_model"]) -> Float[Tensor, "b h n d_model//h"]:
        return self.proj(x).view(x.size(0), -1, self.h, self.d_k).transpose(1, 2)


class ThreeHeads(nn.Module):
    def __init__(self):
        super().__init__()
        self.heads = Heads(10, 3)

    # expect-error: in ThreeHeads.forward
    # expect-error: Precondition not provable: d_model % h == 0 (d_model = 10, h = 3)
    def forward(self, x: Float[Tensor, "b n 10"]) -> Float[Tensor, "b 3 n 3"]:
        return self.heads(x)
