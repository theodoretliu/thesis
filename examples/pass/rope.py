"""Rotary position embeddings, and other code that computes with shapes:
x.shape is a tuple of ints, and {e} in a shape is an expression's value."""

import torch
from jaxtyping import Complex, Float, Int
from torch import Tensor, nn


def frequencies(dim: int, end: int, theta: float = 10000.0) -> Complex[Tensor, "{end} {dim//2}"]:
    freqs = 1.0 / (theta ** (torch.arange(0, dim, 2)[: dim // 2].float() / dim))
    angles = torch.outer(torch.arange(end, device=freqs.device).float(), freqs)
    return torch.polar(torch.ones_like(angles), angles)


# d must be even, which is inferred from the reshape
def rotate(
    x: Float[Tensor, "b h s d"], freqs: Complex[Tensor, "s d//2"]
) -> Float[Tensor, "b h s d"]:
    pairs = torch.view_as_complex(x.float().reshape(*x.shape[:-1], -1, 2))
    return torch.view_as_real(pairs * freqs[None, None]).flatten(3).type_as(x)


class RMSNorm(nn.Module):
    def __init__(self, dim: int, eps: float = 1e-6):
        super().__init__()
        self.eps = eps
        self.weight = nn.Parameter(torch.ones(dim))

    def forward(self, x: Float[Tensor, "*b dim"]) -> Float[Tensor, "*b dim"]:
        return x * torch.rsqrt(x.pow(2).mean(-1, keepdim=True) + self.eps) * self.weight


class RotaryHeads(nn.Module):
    def __init__(self, dim: int, heads: int, max_len: int):
        super().__init__()
        assert dim % heads == 0
        self.heads = heads
        self.head_dim = dim // heads
        self.norm = RMSNorm(dim)

    # {self.head_dim} is computed from the constructor's ints
    def forward(
        self, x: Float[Tensor, "b s dim"], freqs: Complex[Tensor, "s {self.head_dim//2}"]
    ) -> Float[Tensor, "b {self.heads} s {self.head_dim}"]:
        b, s, _ = x.shape
        heads = self.norm(x).view(b, s, self.heads, self.head_dim).transpose(1, 2)
        return rotate(heads, freqs)


def last_token(x: Float[Tensor, "*b n d"]) -> Float[Tensor, "*b d"]:
    return x[..., -1, :]


# a shape as long as x's, with 1s but for the last dim
def scale_last(x: Float[Tensor, "a b c"], w: Float[Tensor, "c"]) -> Float[Tensor, "a b c"]:
    shape = [d if i == x.ndim - 1 else 1 for i, d in enumerate(x.shape)]
    return x * w.view(*shape)


def tile(x: Float[Tensor, "n d"], k: int) -> Float[Tensor, "n {k}*d"]:
    n, d = x.shape
    return x[:, None, :].expand(-1, k, -1).reshape(n, k * d)


def one_hot_like(x: Float[Tensor, "n d"], ids: Int[Tensor, "n"]) -> Float[Tensor, "n d"]:
    assert len(ids) == x.shape[0]
    return torch.zeros(x.shape[0], x.shape[1]) + ids[:, None]
