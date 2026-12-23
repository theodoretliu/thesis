"""Decoding loops: a position that jumps once and then advances by one, writes
in place, and stopping early."""

import torch
from jaxtyping import Bool, Float, Int
from torch import Tensor, nn


# scores for the next token after a window of tokens
class Scorer(nn.Module):
    def __init__(self, vocab: int, d: int, max_len: int):
        super().__init__()
        self.embed = nn.Embedding(vocab, d)
        self.head = nn.Linear(d, vocab)
        self.seen = torch.zeros(max_len, d)

    def forward(self, tokens: Int[Tensor, "t"], start: int) -> Float[Tensor, "t vocab"]:
        end = start + tokens.size(0)
        self.seen[start:end] = self.embed(tokens)
        return self.head(self.seen[start:end] + self.seen[:end].mean(dim=0))


# the first window is the whole prompt, and each later one a single token
def decode(
    model: Scorer, tokens: Int[Tensor, "n"], prompt_len: int, stop: Int[Tensor, "k"]
) -> Int[Tensor, "n"]:
    prev = 0
    for cur in range(prompt_len, tokens.size(0)):
        scores = model(tokens[prev:cur], prev)
        token = torch.argmax(scores[-1], dim=-1)
        tokens[cur] = token
        prev = cur
        if torch.isin(token, stop).any():
            break
    return tokens


# keeps each row's most likely entries, which add up to at least p
def nucleus(probs: Float[Tensor, "b v"], p: float) -> Float[Tensor, "b v"]:
    ordered, index = torch.sort(probs, dim=-1, descending=True)
    drop = ordered.cumsum(dim=-1) - ordered > p
    ordered[drop] = 0.0
    ordered.div_(ordered.sum(dim=-1, keepdim=True))
    return torch.gather(ordered, -1, torch.argsort(index, dim=-1))


# y has one dim or two, depending on the test, until it's flattened
def pick(logits: Float[Tensor, "b v"], greedy: float) -> Int[Tensor, "b"]:
    if greedy > 0:
        y = torch.argmax(logits, dim=-1)
    else:
        y = torch.multinomial(logits.softmax(dim=-1), num_samples=1)
    return y.reshape(-1)


def refine(x: Float[Tensor, "n d"], done: Bool[Tensor, "n"], steps: int) -> Float[Tensor, "n d"]:
    total = torch.zeros(x.size(1))
    skipped = 0
    for _ in range(steps):
        if x.sum() < 0:
            skipped += 1
            x = -x
            continue
        done |= x.sum(dim=1) > 1.0
        if all(done):
            break
        total += x.mean(dim=0)
        x = x + total
    return x
