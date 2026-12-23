"""Mistakes with stacks of layers that differ by their place."""

import torch
from jaxtyping import Float
from torch import Tensor, nn

# expect-error: layers.py:32: in Growing.forward, `x = layer(x)`: Linear.forward
# expect-error: expected a = d if (layer (index)) == 0 else 2 * d, got d
# expect-error: layers.py:40: in Twice.__init__: an nn.ModuleList must be built as
# expect-error: layers.py:54: in Prefixes.forward, `total = total + head(x[:, :i])`


class Linear(nn.Module):
    def __init__(self, a: int, b: int):
        super().__init__()
        self.proj = nn.Linear(a, b)

    def forward(self, x: Float[Tensor, "*n a"]) -> Float[Tensor, "*n b"]:
        return self.proj(x)


# only the first layer takes d features, and none gives 2 * d
class Growing(nn.Module):
    def __init__(self, n: int, d: int):
        super().__init__()
        self.layers = nn.ModuleList()
        for i in range(n):
            self.layers.append(Linear(d if i == 0 else 2 * d, d))

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
        for layer in self.layers:
            x = layer(x)
        return x


# the layers aren't all built by one call
class Twice(nn.Module):
    def __init__(self, n: int, d: int):
        super().__init__()
        self.layers = nn.ModuleList()
        for _ in range(n):
            self.layers.append(Linear(d, d))
            self.layers.append(Linear(d, d))


class Prefixes(nn.Module):
    def __init__(self, n_heads: int):
        super().__init__()
        self.heads = nn.ModuleList([Linear(i + 1, 1) for i in range(n_heads)])

    def forward(self, x: Float[Tensor, "b n_heads"]) -> Float[Tensor, "b 1"]:
        total = torch.zeros(x.size(0), 1)
        for i, head in enumerate(self.heads):
            total = total + head(x[:, :i])
        return total
