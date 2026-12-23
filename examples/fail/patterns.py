"""Mistakes in einops patterns."""

import torch
from einops import einsum, rearrange, repeat
from jaxtyping import Float
from torch import Tensor

# expect-error: in unmerged, `return rearrange(x, "b h n d -> b n (d h)")[..., 0]`: return value
# expect-error: in heads, `return rearrange(x, "b n (h d) -> b h n d", h=3)`: einops.rearrange('b n (h d) -> b h n d', h): Precondition not provable: (h d) % h == 0 ((h d) = 64, h = 3)
# expect-error: parameter x (array[b, n, d], given array of shape [b, c, h, w])
# expect-error: einops.einsum('b i d, b j d -> b i j'): Could not type check: parameter operand 2 (array[b, j, d], given array of shape [b, d, n]): expected d, got n
# expect-error: `(h d)` needs the lengths of all its axes but one: `h` or `d`
# expect-error: the new axis `b` needs a length, e.g. `b=2`
# expect-error: in the pattern `b n d -> b d`: `n` is only on the left
# expect-error: torch.einsum('bij,bjk->bik'): Could not type check: parameter operand 2


def unmerged(x: Float[Tensor, "b h n d"]) -> Float[Tensor, "b n d"]:
    return rearrange(x, "b h n d -> b n (d h)")[..., 0]


def heads(x: Float[Tensor, "b n 64"]) -> Float[Tensor, "b 3 n k"]:
    return rearrange(x, "b n (h d) -> b h n d", h=3)


def wrong_rank(x: Float[Tensor, "b c h w"]) -> Float[Tensor, "b c h w"]:
    return rearrange(x, "b n d -> b d n")


def transposed(q: Float[Tensor, "b n d"], k: Float[Tensor, "b d n"]) -> Float[Tensor, "b n n"]:
    return einsum(q, k, "b i d, b j d -> b i j")


def ambiguous(x: Float[Tensor, "b n c"]) -> Float[Tensor, "b n c"]:
    return rearrange(rearrange(x, "b n (h d) -> b h n d"), "b h n d -> b n (h d)")


def no_length(token: Float[Tensor, "d"]) -> Float[Tensor, "b d"]:
    return repeat(token, "d -> b d")


def dropped(x: Float[Tensor, "b n d"]) -> Float[Tensor, "b d"]:
    return rearrange(x, "b n d -> b d")


def product(x: Float[Tensor, "b i j"], y: Float[Tensor, "b k j"]) -> Float[Tensor, "b i k"]:
    return torch.einsum("bij,bjk->bik", x, y)
