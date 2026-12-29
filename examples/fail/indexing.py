import torch
from jaxtyping import Bool, Float, Int
from torch import Tensor


# x[:, lengths - 1] picks each of the b positions in each sequence
# expect-error: in last_tokens, `return x[:, lengths - 1]`
# expect-error: given array of shape [b, b, d]
def last_tokens(x: Float[Tensor, "b t d"], lengths: Int[Tensor, "b"]) -> Float[Tensor, "b d"]:
    return x[:, lengths - 1]


# rows needs a dim of its own to go with where's
# expect-error: in best, `return x[rows, where]`
# expect-error: arrays of indices of shapes [b] and [b, k] don't broadcast
def best(x: Float[Tensor, "b t d"], scores: Float[Tensor, "b t"], k: int) -> Float[Tensor, "b k d"]:
    assert 0 <= k <= scores.shape[1]
    _, where = scores.topk(k, dim=1)
    rows = torch.arange(x.shape[0])
    return x[rows, where]


# the dims of the two arrays come first
# expect-error: in moved, `return x[:, i, :, i]`
# expect-error: given array of shape [n, a, c]
def moved(x: Float[Tensor, "a b c d"], i: Int[Tensor, "n"]) -> Float[Tensor, "a n c"]:
    return x[:, i, :, i]


# a mask isn't an array of positions
# expect-error: in kept, `return x[mask]`
# expect-error: expected b, got count of true
def kept(x: Float[Tensor, "b t d"], mask: Bool[Tensor, "b"]) -> Float[Tensor, "b t d"]:
    return x[mask]


# expect-error: in mismatched, `return x[mask]`
# expect-error: a mask of shape [t] can't index dims [b, t, d]
def mismatched(x: Float[Tensor, "b t d"], mask: Bool[Tensor, "t"]) -> Float[Tensor, "k d"]:
    return x[mask]


# expect-error: in unknown, `return x[i]`
# expect-error: an index must be an int, or an array that's known to hold ints or bools
def unknown(x: Float[Tensor, "n d"], i: Float[Tensor, "m"]) -> Float[Tensor, "m d"]:
    return x[i]


def lookup(table: Float[Tensor, "n d"], idx: Int[Tensor, "m"]) -> Float[Tensor, "m d"]:
    return table[idx]


# expect-error: in given_a_mask: `idx` takes an array of ints, and `mask` is one of bools
def given_a_mask(x: Float[Tensor, "n d"], mask: Bool[Tensor, "n"]) -> Float[Tensor, "n d"]:
    return lookup(x, mask)
