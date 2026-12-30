"""Rows that two masks select, or one that has changed: there may not be as many."""

import torch
import torch.nn.functional as F
from jaxtyping import Bool, Float, Int
from torch import Tensor


# expect-error: in unmasked_labels, `return F.cross_entropy(logits[keep], labels)`
def unmasked_labels(
    logits: Float[Tensor, "n c"], labels: Int[Tensor, "n"], keep: Bool[Tensor, "n"]
) -> Float[Tensor, ""]:
    assert labels.max() < logits.shape[-1]
    return F.cross_entropy(logits[keep], labels)


# expect-error: in two_masks, `return (x[a] - y[b]).mean() + x[a].mean() + y[b].mean()`
# expect-error: A = [count of a, d], B = [count of b, d]
def two_masks(
    x: Float[Tensor, "n d"], y: Float[Tensor, "n d"], a: Bool[Tensor, "n"], b: Bool[Tensor, "n"]
) -> Float[Tensor, ""]:
    return (x[a] - y[b]).mean() + x[a].mean() + y[b].mean()


# expect-error: in changed, `return (before - x[mask]).mean()`
# expect-error: A = [count of mask, d], B = [count of mask (line 31), d]
def changed(x: Float[Tensor, "n d"], mask: Bool[Tensor, "n"]) -> Float[Tensor, ""]:
    before = x[mask]
    flat = mask.view(-1)
    flat[0] = True
    return (before - x[mask]).mean()


# expect-error: in assigned, `out[mask] = x`
def assigned(x: Float[Tensor, "n d"], mask: Bool[Tensor, "n"]) -> Float[Tensor, "n d"]:
    out = torch.zeros_like(x)
    out[mask] = x
    return out
