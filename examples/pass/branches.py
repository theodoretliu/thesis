"""`if` statements whose tests aren't known until the code runs."""

from typing import Optional

import torch
from jaxtyping import Float, Int
from torch import Tensor, nn


# where n_rep isn't 1, each head is repeated
def repeat_kv(x: Float[Tensor, "b s h d"], n_rep: int) -> Float[Tensor, "b s h*{n_rep} d"]:
    b, s, h, d = x.shape
    if n_rep == 1:
        return x
    return x[:, :, :, None, :].expand(b, s, h, n_rep, d).reshape(b, s, h * n_rep, d)


# exactly length rows, whatever n is
def fit(x: Float[Tensor, "n d"], length: int) -> Float[Tensor, "{length} d"]:
    if length < 0:
        raise ValueError(f"negative length {length}")
    n, d = x.shape
    if n < length:
        x = torch.cat((x, torch.zeros(length - n, d)), dim=0)
    elif n > length:
        x = x[:length]
    return x


class Decoder(nn.Module):
    def __init__(self, vocab: int, d: int, heads: int):
        super().__init__()
        if d % heads != 0:
            raise ValueError(f"{d} dims don't divide into {heads} heads")
        self.heads = heads
        self.embed = nn.Embedding(vocab, d)

    def attend(
        self, x: Float[Tensor, "b t d"], mask: Optional[Float[Tensor, "t t"]]
    ) -> Float[Tensor, "b t d"]:
        b, t, d = x.shape
        h = x.view(b, t, self.heads, d // self.heads).transpose(1, 2)
        scores = h @ h.transpose(-2, -1)
        if mask is not None:
            scores = scores + mask
        return (scores.softmax(dim=-1) @ h).transpose(1, 2).reshape(b, t, d)

    # a mask only for more than one token, so attend is checked with and without
    def forward(self, tokens: Int[Tensor, "b t"]) -> Float[Tensor, "b t d"]:
        t = tokens.shape[1]
        mask = None
        if t > 1:
            mask = torch.full((t, t), float("-inf")).triu(diagonal=1)
        return self.attend(self.embed(tokens), mask)
