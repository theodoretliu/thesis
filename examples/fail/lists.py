"""Mistakes with lists of arrays."""

import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor

# expect-error: in steps_first, `return torch.stack(states)`: return value (array[b, t, d], given array of shape [t, b, d]): expected b, got t
# expect-error: in uneven, `parts.append(x[:, :i])`: a list's arrays must all have the same shape: it has arrays of shape [b, 0], and this is array of shape
# expect-error: in may_be_empty, `return torch.stack(seen)[0]`: torch.stack of a list: Precondition not provable
# expect-error: in one_too_few, `return torch.stack(states)`: return value (array[k + 1, d], given array of shape [k, d])
# expect-error: in renamed: `states` is a list, which can only be appended to
# expect-error: in Conv.unpadded, `return self.conv(x)`: return value (array[b, d, l], given array of shape [b, d, -2 + l]): expected l
# expect-error: torch.Tensor.split_with_sizes: No overload matches the arguments


def steps_first(x: Float[Tensor, "b t d"]) -> Float[Tensor, "b t d"]:
    states = []
    for i in range(x.size(1)):
        states.append(x[:, i])
    return torch.stack(states)


def uneven(x: Float[Tensor, "b t"]) -> Float[Tensor, "t b"]:
    parts = []
    for i in range(x.size(1)):
        parts.append(x[:, :i])
    return torch.stack(parts).sum(dim=-1)


def may_be_empty(x: Float[Tensor, "n"], steps: int) -> Float[Tensor, "n"]:
    assert steps >= 1
    seen = []
    for _ in range(steps):
        if x.sum() < 0.1:
            break
        x = x / 2
        seen.append(x)
    return torch.stack(seen)[0]


def one_too_few(x: Float[Tensor, "d"], k: int) -> Float[Tensor, "{k+1} d"]:
    assert k >= 1
    states = []
    for _ in range(k):
        x = x * 2
        states.append(x)
    return torch.stack(states)


# both names are the same list, so kept has two arrays
def renamed(x: Float[Tensor, "d"]) -> Float[Tensor, "1 d"]:
    states = [x]
    kept = states
    states.append(x)
    kept.append(x)
    return torch.stack(kept)


class Conv(nn.Module):
    def __init__(self, d: int):
        super().__init__()
        self.conv = nn.Conv1d(d, d, 3)

    def unpadded(self, x: Float[Tensor, "b d l"]) -> Float[Tensor, "b d l"]:
        assert x.size(2) >= 3
        return self.conv(x)


def parts(x: Float[Tensor, "b 7"]) -> Float[Tensor, "b 3"]:
    first, second = x.split([3, 3], dim=-1)
    return first + second
