"""Wrong shapes in a `try`, and after one that may have been stopped."""

import torch
from jaxtyping import Float
from torch import Tensor


def lookup(name: str) -> None:
    if len(name) == 0:
        raise KeyError(name)


def gram(x: Float[Tensor, "n d"]) -> Float[Tensor, "n n"]:
    try:
        # expect-error: in gram, `return x @ x`
        return x @ x
    finally:
        print("done")


def first(x: Float[Tensor, "n d"], name: str) -> Float[Tensor, "1 d"]:
    y = x
    try:
        lookup(name)
        y = x[:1]
    except KeyError:
        print("not there")
    # expect-error: in first, `return y`
    return y


x = torch.randn(3, 4)
try:
    for step in range(3):
        # expect-error: in the top level, `x @ x`
        x @ x
except KeyboardInterrupt:
    print("stopped")
