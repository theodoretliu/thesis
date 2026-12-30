"""Mistakes with the states of recurrent layers."""
# expect-error: Tagger.forward
# expect-error: Encoder.last
# expect-error: Decoder.forward

import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


class Tagger(nn.Module):
    def __init__(self, dim: int, h: int, tags: int):
        super().__init__()
        self.h = h
        self.rnn = nn.LSTM(dim, h, batch_first=True, bidirectional=True)
        self.out = nn.Linear(2 * h, tags)

    def forward(self, x: Float[Tensor, "b t dim"]) -> Float[Tensor, "b t tags"]:
        # there's a state for each direction
        state = (torch.zeros(1, x.size(0), self.h), torch.zeros(1, x.size(0), self.h))
        out, _ = self.rnn(x, state)
        return self.out(out)


class Encoder(nn.Module):
    def __init__(self, dim: int, h: int):
        super().__init__()
        self.gru = nn.GRU(dim, h)

    def last(self, x: Float[Tensor, "b t dim"]) -> Float[Tensor, "b h"]:
        # without batch_first, the time comes first
        out, h = self.gru(x)
        return h[-1]


class Decoder(nn.Module):
    def __init__(self, dim: int, h: int):
        super().__init__()
        self.cell = nn.LSTMCell(dim, h)

    def forward(
        self, x: Float[Tensor, "b dim"], state: tuple[Float[Tensor, "b h"], Float[Tensor, "b h"]]
    ) -> Float[Tensor, "b h"]:
        h, c = state
        return self.cell(x, h)[0]
