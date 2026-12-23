"""Mistakes in rotary position embeddings, and in other code that computes
with shapes."""

import torch
from jaxtyping import Complex, Float
from torch import Tensor

# expect-error: rope.py:21: in rotate_unflattened, `return torch.view_as_real(pairs * freqs).type_as(x)`: return value
# expect-error: rope.py:28: in rotate_wrong_dims, `return torch.view_as_real(pairs * freqs).flatten(3).type_as(x)`
# expect-error: Cannot compute Broadcasted(A, B) for A = [b, s, h, d // 2], B = [s, d // 2]
# expect-error: rope.py:32: in odd, `return rotate(x, freqs)`: rotate: Precondition not provable: d % 2 == 0 (d = 5)
# expect-error: rope.py:44: in tile, `return x[:, None, :].expand(-1, k, -1).reshape(n * k, d)`: return value
# expect-error: rope.py:49: in unequal, `return x.expand(*y.shape)`: torch.Tensor.expand: Precondition not provable: [n, d] broadcasts to [n, e]


# the two real dims aren't flattened back into d
def rotate_unflattened(
    x: Float[Tensor, "b h s d"], freqs: Complex[Tensor, "s d//2"]
) -> Float[Tensor, "b h s d"]:
    pairs = torch.view_as_complex(x.reshape(*x.shape[:-1], -1, 2))
    return torch.view_as_real(pairs * freqs).type_as(x)


def rotate_wrong_dims(
    x: Float[Tensor, "b s h d"], freqs: Complex[Tensor, "s d//2"]
) -> Float[Tensor, "b s h d"]:
    pairs = torch.view_as_complex(x.reshape(*x.shape[:-1], -1, 2))
    return torch.view_as_real(pairs * freqs).flatten(3).type_as(x)


def odd(x: Float[Tensor, "1 1 s 5"], freqs: Complex[Tensor, "s 2"]) -> Float[Tensor, "1 1 s 5"]:
    return rotate(x, freqs)


def rotate(
    x: Float[Tensor, "b h s d"], freqs: Complex[Tensor, "s d//2"]
) -> Float[Tensor, "b h s d"]:
    pairs = torch.view_as_complex(x.reshape(*x.shape[:-1], -1, 2))
    return torch.view_as_real(pairs * freqs).flatten(3).type_as(x)


def tile(x: Float[Tensor, "n d"], k: int) -> Float[Tensor, "n {k}*d"]:
    n, d = x.shape
    return x[:, None, :].expand(-1, k, -1).reshape(n * k, d)


def unequal(x: Float[Tensor, "n d"], y: Float[Tensor, "n e"]) -> Float[Tensor, "n e"]:
    # d may be neither 1 nor e
    return x.expand(*y.shape)
