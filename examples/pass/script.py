"""A script: its code is at the top level of the file, and some of it isn't about shapes."""

import argparse
import math
import time
from typing import Tuple

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float, Int
from torch import Tensor

parser = argparse.ArgumentParser()
parser.add_argument("--steps", type=int, default=20)
args = parser.parse_args([])

# hyperparameters, which the functions below use
batch_size = 16
block_size = 8
vocab_size = 50
n_embd = 32
n_head = 4
head_size = n_embd // n_head
learning_rate = 1e-2
device = "cuda" if torch.cuda.is_available() else "cpu"

torch.manual_seed(1337)
data = torch.arange(1000) % vocab_size
train_data, val_data = data[:900], data[900:]


def get_batch(source: Int[Tensor, "n"]) -> Tuple[Int[Tensor, "16 8"], Int[Tensor, "16 8"]]:
    assert len(source) > block_size
    ix = torch.randint(len(source) - block_size, (batch_size,))
    x = torch.stack([source[i : i + block_size] for i in ix])
    y = torch.stack([source[i + 1 : i + block_size + 1] for i in ix])
    return x, y


class Head(nn.Module):
    def __init__(self):
        super().__init__()
        self.key = nn.Linear(n_embd, head_size, bias=False)
        self.query = nn.Linear(n_embd, head_size, bias=False)
        self.value = nn.Linear(n_embd, head_size, bias=False)

    def forward(self, x: Float[Tensor, "b t 32"]) -> Float[Tensor, "b t 8"]:
        w = self.query(x) @ self.key(x).transpose(-2, -1) / math.sqrt(head_size)
        return F.softmax(w, dim=-1) @ self.value(x)


class Model(nn.Module):
    def __init__(self):
        super().__init__()
        self.embed = nn.Embedding(vocab_size, n_embd)
        self.heads = nn.ModuleList([Head() for _ in range(n_head)])
        self.out = nn.Linear(n_head * head_size, vocab_size)

    def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "b t 50"]:
        x = self.embed(idx)
        return self.out(torch.cat([h(x) for h in self.heads], dim=-1))


model = Model().to(device)
print(sum(p.numel() for p in model.parameters()), "parameters")
optimizer = torch.optim.AdamW(model.parameters(), lr=learning_rate)
start = time.time()
total = 0.0

for step in range(20):
    if step >= args.steps:
        print("done")
    x, y = get_batch(train_data)
    logits = model(x)
    loss = F.cross_entropy(logits.view(-1, vocab_size), y.view(-1))
    optimizer.zero_grad(set_to_none=True)
    loss.backward()
    optimizer.step()
    total += loss.item()
    if step % 10 == 0:
        print(f"step {step}: {loss.item():.3f}, {time.time() - start:.1f}s")

if __name__ == "__main__":
    model.eval()
    with torch.no_grad():
        idx = val_data[:block_size].unsqueeze(0)
        for _ in range(5):
            logits = model(idx[:, -block_size:])[:, -1, :]
            idx = torch.cat([idx, torch.multinomial(F.softmax(logits, dim=-1), 1)], dim=1)
    assert idx.shape == (1, block_size + 5)
