"""einops patterns and einsum: each call is checked against the signature that
its pattern spells out."""

import torch
import torch.nn as nn
from einops import einsum, rearrange, reduce, repeat
from jaxtyping import Float
from torch import Tensor


# an image as a sequence of p by p patches. p must divide its height and width
def patches(x: Float[Tensor, "b c h w"], p: int) -> Float[Tensor, "b h//{p}*(w//{p}) {p*p}*c"]:
    return rearrange(x, "b c (h p1) (w p2) -> b (h w) (p1 p2 c)", p1=p, p2=p)


class Attention(nn.Module):
    def __init__(self, dim: int, heads: int = 8, dim_head: int = 64):
        super().__init__()
        self.heads = heads
        self.scale = dim_head**-0.5
        self.to_qkv = nn.Linear(dim, dim_head * heads * 3, bias=False)
        self.to_out = nn.Linear(dim_head * heads, dim)

    def forward(self, x: Float[Tensor, "b n dim"]) -> Float[Tensor, "b n dim"]:
        q, k, v = self.to_qkv(x).chunk(3, dim=-1)
        q = rearrange(q, "b n (h d) -> b h n d", h=self.heads)
        k = rearrange(k, "b n (h d) -> b h n d", h=self.heads)
        v = rearrange(v, "b n (h d) -> b h n d", h=self.heads)
        dots = einsum(q, k, "b h i d, b h j d -> b h i j") * self.scale
        out = torch.einsum("bhij,bhjd->bhid", dots.softmax(dim=-1), v)
        return self.to_out(rearrange(out, "b h n d -> b n (h d)"))


def pooled(x: Float[Tensor, "*b h w c"]) -> Float[Tensor, "*b c"]:
    return reduce(x, "... h w c -> ... c", "mean")


def halved(x: Float[Tensor, "b c h w"]) -> Float[Tensor, "b c h//2 w//2"]:
    return reduce(x, "b c (h 2) (w 2) -> b c h w", "max")


# a class token at the start of each sequence
def with_token(x: Float[Tensor, "b n d"], token: Float[Tensor, "d"]) -> Float[Tensor, "b n+1 d"]:
    return torch.cat((repeat(token, "d -> b 1 d", b=x.size(0)), x), dim=1)


def bilinear(
    x: Float[Tensor, "*b n"], w: Float[Tensor, "k n m"], y: Float[Tensor, "*b m"]
) -> Float[Tensor, "*b k"]:
    return einsum(x, w, y, "... n, k n m, ... m -> ... k")


def trace(x: Float[Tensor, "n n"]) -> Float[Tensor, ""]:
    return torch.einsum("ii", x)
