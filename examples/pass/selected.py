"""Rows that a mask selects, from several arrays that have to stay in line."""

import torch
import torch.nn.functional as F
from jaxtyping import Bool, Float, Int
from torch import Tensor


# the loss over the tokens that aren't padding
def masked_lm_loss(logits: Float[Tensor, "b t c"], labels: Int[Tensor, "b t"]) -> Float[Tensor, ""]:
    assert labels.max() < logits.shape[-1]
    keep = labels != -100
    return F.cross_entropy(logits[keep], labels[keep])


# or with both flattened first
def tagging_loss(
    logits: Float[Tensor, "b t c"], labels: Int[Tensor, "b t"], mask: Bool[Tensor, "b t"]
) -> Float[Tensor, ""]:
    assert labels.max() < logits.shape[-1]
    active = mask.view(-1)
    return F.cross_entropy(logits.view(-1, logits.size(-1))[active], labels.view(-1)[active])


def log_probs(
    logits: Float[Tensor, "n c"], labels: Int[Tensor, "n"], mask: Bool[Tensor, "n"]
) -> Float[Tensor, ""]:
    picked = logits.log_softmax(dim=-1)[mask, labels[mask]]
    best = logits.log_softmax(dim=-1)[mask].max(dim=-1).values
    return (best - picked).mean()


# rows of the new image where the mask is true, and of the old one elsewhere
def combined(
    old: Float[Tensor, "n d"], new: Float[Tensor, "n d"], mask: Bool[Tensor, "n"]
) -> Float[Tensor, "n d"]:
    out = torch.empty_like(old)
    out[mask] = new[mask]
    out[~mask] = old[~mask]
    return out


# which rows are still going changes in each step
def until_small(x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
    x = x.clone()
    going = x.norm(dim=-1) > 1
    for _ in range(10):
        x[going] = x[going] * 0.5
        going = going & (x.norm(dim=-1) > 1)
    return x


def smoothed_columns(x: Float[Tensor, "n d"], used: Bool[Tensor, "d"]) -> Float[Tensor, "n"]:
    centered = x[:, used] - x[..., used].mean(dim=0)
    return (centered * x[:, used]).sum(dim=1)


logits, labels = torch.randn(4, 9, 5), torch.randint(0, 5, (4, 9))
mask = torch.rand(4, 9) > 0.2
print(masked_lm_loss(logits, labels), tagging_loss(logits, labels, mask))
print(log_probs(logits[0], labels[0], mask[0]))
print(combined(logits[0], logits[1], mask[0]).shape)
print(smoothed_columns(logits[0], torch.arange(5) > 1).shape)

wrong = logits.argmax(dim=-1) != labels
print((logits[wrong].max(dim=-1).values - logits[wrong, labels[wrong]]).mean())
print(until_small(logits[0]).norm(dim=-1).max())
