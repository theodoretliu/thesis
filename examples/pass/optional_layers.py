"""Layers that a module only has when a setting is on."""

from dataclasses import dataclass

import torch
from jaxtyping import Float
from torch import Tensor, nn


@dataclass
class Config:
    dim: int = 16
    emb: int = 0  # project to this width first, or 0 not to
    experts: int = 0
    gated: bool = False


# the usual forms: a layer or None, tested by the layer or by the setting
class Head(nn.Module):
    def __init__(self, c: Config, n_out: int):
        super().__init__()
        self.c = c
        self.gate = nn.Linear(c.dim, c.dim) if c.gated else None
        self.emb = nn.Linear(c.dim, c.emb) if c.emb != 0 else None
        self.out = nn.Linear(c.emb if c.emb != 0 else c.dim, n_out)

    def forward(self, x: Float[Tensor, "b {self.c.dim}"]) -> Float[Tensor, "b n_out"]:
        if self.c.gated:
            x = x * torch.sigmoid(self.gate(x))
        if self.emb is not None:
            x = self.emb(x)
        return self.out(x)


# a layer that only one branch assigns
class Bottleneck(nn.Module):
    def __init__(self, dim: int, rank: int = 0):
        super().__init__()
        self.rank = rank
        if rank > 0:
            self.down = nn.Linear(dim, rank)
            self.up = nn.Linear(rank, dim)

    def forward(self, x: Float[Tensor, "*b dim"]) -> Float[Tensor, "*b dim"]:
        # rank >= 1 is rank > 0
        if self.rank >= 1:
            return x + self.up(self.down(x))
        return x


# a test with a name, and a layer that's something else otherwise
class Mixer(nn.Module):
    def __init__(self, dim: int, experts: int, hidden: int):
        super().__init__()
        self.mixed = experts > 1
        self.score = nn.Linear(dim, experts) if self.mixed else None
        self.values = nn.Linear(dim, experts * hidden if self.mixed else hidden)
        self.experts = experts
        self.hidden = hidden

    def forward(self, x: Float[Tensor, "b dim"]) -> Float[Tensor, "b hidden"]:
        v = self.values(x)
        if not self.mixed:
            return v
        weights = self.score(x).softmax(dim=-1)
        return (weights.unsqueeze(-1) * v.view(-1, self.experts, self.hidden)).sum(dim=1)


# an assert may rule out a case
class Projected(nn.Module):
    def __init__(self, dim: int, image: int = 0):
        super().__init__()
        self.proj = nn.Linear(image, dim) if image != 0 else None

    def forward(self, x: Float[Tensor, "b image"]) -> Float[Tensor, "b dim"]:
        assert self.proj is not None
        return self.proj(x)
