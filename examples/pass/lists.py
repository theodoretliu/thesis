"""Lists of arrays that a loop fills, and what's made from them."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from einops import einsum, rearrange
from jaxtyping import Float
from torch import Tensor


# a recurrent network's states, one for each step. there must be a step: torch
# can't stack an empty list
class RNN(nn.Module):
    def __init__(self, d: int, hidden: int):
        super().__init__()
        self.enter = nn.Linear(d, hidden)
        self.step = nn.Linear(hidden, hidden, bias=False)
        self.hidden = hidden

    def forward(self, x: Float[Tensor, "b t d"]) -> Float[Tensor, "b t hidden"]:
        h = torch.zeros(x.size(0), self.hidden)
        states = []
        for i in range(x.size(1)):
            h = torch.tanh(self.enter(x[:, i]) + self.step(h))
            states.append(h)
        return torch.stack(states, dim=1)


# the input and each layer's output
class Hidden(nn.Module):
    def __init__(self, d: int, n_layers: int):
        super().__init__()
        assert n_layers >= 0
        self.n_layers = n_layers
        self.layers = nn.ModuleList([nn.Linear(d, d) for _ in range(n_layers)])

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "{self.n_layers+1} b d"]:
        states = [x]
        for layer in self.layers:
            states.append(F.relu(layer(states[-1])))
        return torch.stack(states)


# steps until x is small. how many isn't known, but there's at least one
def settle(x: Float[Tensor, "n"], steps: int) -> Float[Tensor, "n"]:
    assert steps >= 1
    seen = []
    for _ in range(steps):
        x = x / 2
        seen.append(x)
        if x.sum() < 0.1:
            break
    total = torch.zeros_like(x)
    for y in seen:
        total = total + y
    return total / len(seen) + torch.stack(seen).mean(dim=0)


# windows of width w, side by side
def windows(x: Float[Tensor, "b t"], w: int, count: int) -> Float[Tensor, "b {w*count}"]:
    assert w >= 0
    assert count >= 1
    assert count + w <= x.size(1)
    parts = []
    for i in range(count):
        parts.append(x[:, i : i + w])
    return torch.cat(parts, dim=1)


# Mamba's block, with its sizes given
class Block(nn.Module):
    def __init__(self, d: int, inner: int, n: int, rank: int, width: int):
        super().__init__()
        self.inner = inner
        self.n = n
        self.rank = rank
        self.in_proj = nn.Linear(d, inner * 2)
        self.conv = nn.Conv1d(inner, inner, kernel_size=width, groups=inner, padding=width - 1)
        self.x_proj = nn.Linear(inner, rank + n * 2)
        self.dt_proj = nn.Linear(rank, inner)
        self.A = nn.Parameter(torch.ones(inner, n))
        self.out_proj = nn.Linear(inner, d)

    def forward(self, x: Float[Tensor, "b l d"]) -> Float[Tensor, "b l d"]:
        (b, l, d) = x.shape
        (x, res) = self.in_proj(x).split(split_size=[self.inner, self.inner], dim=-1)
        x = self.conv(rearrange(x, "b l d -> b d l"))[:, :, :l]
        x = F.silu(rearrange(x, "b d l -> b l d"))
        (delta, B, C) = self.x_proj(x).split([self.rank, self.n, self.n], dim=-1)
        delta = F.softplus(self.dt_proj(delta))
        dA = torch.exp(einsum(delta, self.A, "b l d, d n -> b l d n"))
        dB = einsum(delta, B, x, "b l d, b l n, b l d -> b l d n")
        h = torch.zeros((b, self.inner, self.n))
        ys = []
        for i in range(l):
            h = dA[:, i] * h + dB[:, i]
            ys.append(einsum(h, C[:, i, :], "b d n, b n -> b d"))
        return self.out_proj(torch.stack(ys, dim=1) * F.silu(res))
