"""Recurrent layers: a tuple of states as an argument, a result, and what a loop carries."""

import torch
import torch.nn as nn
from jaxtyping import Float, Int
from torch import Tensor

State = tuple[Float[Tensor, "b h"], Float[Tensor, "b h"]]


class Tagger(nn.Module):
    """A tag for each word, from what's before it and after it."""

    def __init__(self, vocab: int, dim: int, h: int, tags: int, layers: int):
        super().__init__()
        self.h = h
        self.layers = layers
        self.embed = nn.Embedding(vocab, dim)
        self.rnn = nn.LSTM(dim, h, layers, batch_first=True, bidirectional=True)
        self.out = nn.Linear(2 * h, tags)

    def forward(self, words: Int[Tensor, "b t"]) -> Float[Tensor, "b t tags"]:
        h0 = torch.zeros(2 * self.layers, words.size(0), self.h)
        c0 = torch.zeros(2 * self.layers, words.size(0), self.h)
        out, _ = self.rnn(self.embed(words), (h0, c0))
        return self.out(out)

    def sentence(self, words: Int[Tensor, "b t"]) -> Float[Tensor, "b tags"]:
        _, (h, c) = self.rnn(self.embed(words))
        return self.out(torch.cat((h[-2], h[-1]), dim=1))


class Encoder(nn.Module):
    """The time comes first, unless a layer is told otherwise."""

    def __init__(self, dim: int, h: int):
        super().__init__()
        self.gru = nn.GRU(dim, h, num_layers=2)

    def forward(self, x: Float[Tensor, "t b dim"]) -> Float[Tensor, "b h"]:
        out, h = self.gru(x)
        return out[-1] + h[-1]


class Decoder(nn.Module):
    def __init__(self, vocab: int, h: int):
        super().__init__()
        self.h = h
        self.embed = nn.Embedding(vocab, h)
        self.cell = nn.LSTMCell(h, h)
        self.out = nn.Linear(h, vocab)

    def forward(
        self, words: Int[Tensor, "b t"], state: State | None = None
    ) -> tuple[Float[Tensor, "b t vocab"], State]:
        if state is None:
            state = (torch.zeros(words.size(0), self.h), torch.zeros(words.size(0), self.h))
        scores = []
        for i in range(words.size(1)):
            state = self.cell(self.embed(words[:, i]), state)
            scores.append(self.out(state[0]))
        return torch.stack(scores, dim=1), state


decoder = Decoder(1000, 64)
words = torch.randint(0, 1000, (8, 20))
scores, (h, c) = decoder(words)
scores, (h, c) = decoder(words, (h, c))
