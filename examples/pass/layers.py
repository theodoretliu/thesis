"""Stacks of layers that __init__ appends one at a time, and layers that differ
by their place in the stack."""

import torch
from jaxtyping import Float
from torch import Tensor, nn


# a layer that knows its number, so its size may depend on it
class Layer(nn.Module):
    def __init__(self, number: int, d_in: int, d_out: int):
        super().__init__()
        self.number = number
        self.proj = nn.Linear(d_in, d_out)

    def forward(self, x: Float[Tensor, "*n d_in"]) -> Float[Tensor, "*n d_out"]:
        return self.proj(x).relu()


class Stack(nn.Module):
    def __init__(self, n_layers: int, d: int):
        super().__init__()
        self.layers = nn.ModuleList()
        for i in range(n_layers):
            hidden = 4 * d
            self.layers.append(Layer(i, d, hidden))
        self.back = nn.ModuleList([Layer(i, 4 * d, d) for i in range(n_layers)])
        self.scale = torch.ones(n_layers)

    def forward(self, x: Float[Tensor, "*n d"]) -> Float[Tensor, "*n d"]:
        for i, layer in enumerate(self.layers):
            up = layer(x) * self.scale[i]
            for back in self.back:
                x = x + back(up)
        return x


# head i reads the first i + 1 features: the checker knows i < n_heads
class Prefixes(nn.Module):
    def __init__(self, n_heads: int):
        super().__init__()
        self.heads = nn.ModuleList([Layer(i, i + 1, 1) for i in range(n_heads)])

    def forward(self, x: Float[Tensor, "b n_heads"]) -> Float[Tensor, "b 1"]:
        total = torch.zeros(x.size(0), 1)
        for i, head in enumerate(self.heads):
            total = total + head(x[:, : i + 1])
        return total
