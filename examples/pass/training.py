"""A training loop: random batches, a schedule, evaluation and checkpoints."""

import math
from typing import Tuple

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float, Int
from torch import Tensor


class Model(nn.Module):
    def __init__(self, vocab: int, d: int, block_size: int):
        super().__init__()
        self.block_size = block_size
        self.embed = nn.Embedding(vocab, d)
        self.pos = nn.Embedding(block_size, d)
        self.head = nn.Linear(d, vocab)

    def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "b t vocab"]:
        b, t = idx.shape
        assert t <= self.block_size
        return self.head(self.embed(idx) + self.pos(torch.arange(t)))


# data needs more than block_size tokens, which is inferred
def get_batch(
    data: Int[Tensor, "n"], block_size: int, batch_size: int
) -> Tuple[Int[Tensor, "batch_size block_size"], Int[Tensor, "batch_size block_size"]]:
    ix = torch.randint(len(data) - block_size, (batch_size,))
    x = torch.stack([data[i : i + block_size] for i in ix])
    y = torch.stack([data[i + 1 : i + 1 + block_size] for i in ix])
    return x, y


def get_lr(step: int, warmup: int, steps: int, lr: float) -> float:
    if step < warmup:
        return lr * (step + 1) / (warmup + 1)
    ratio = (step - warmup) / max(steps - warmup, 1)
    return 0.5 * lr * (1.0 + math.cos(math.pi * min(ratio, 1.0)))


def cross_entropy(
    logits: Float[Tensor, "b t vocab"], targets: Int[Tensor, "b t"]
) -> Float[Tensor, ""]:
    return F.cross_entropy(logits.view(-1, logits.size(-1)), targets.view(-1))


@torch.no_grad()
def evaluate(model: Model, data: Int[Tensor, "n"], iters: int, split: str = "val") -> float:
    model.eval()
    losses = torch.zeros(iters)
    correct = 0
    for k in range(iters):
        x, y = get_batch(data, model.block_size, 4)
        logits = model(x)
        losses[k] = cross_entropy(logits, y).item()
        correct += (logits.argmax(dim=-1) == y).sum().item()
    model.train()
    if split == "val":
        print(f"{split}: {correct} correct")
    return losses.mean().item()


def train(data: Int[Tensor, "n"], steps: int) -> float:
    assert len(data) > 16
    model = Model(vocab=50, d=32, block_size=16)
    print(f"{sum(p.numel() for p in model.parameters())} parameters")
    decay = [p for p in model.parameters() if p.dim() >= 2]
    rest = [p for p in model.parameters() if p.dim() < 2]
    groups = [{"params": decay, "weight_decay": 0.1}, {"params": rest, "weight_decay": 0.0}]
    optimizer = torch.optim.AdamW(groups, lr=1e-3, betas=(0.9, 0.95))
    best = float("inf")
    for step in range(steps):
        lr = get_lr(step, 10, steps, 1e-3)
        for group in optimizer.param_groups:
            group["lr"] = lr
        optimizer.zero_grad(set_to_none=True)
        for _ in range(2):
            x, y = get_batch(data, 16, 8)
            loss = cross_entropy(model(x), y) / 2
            loss.backward()
        torch.nn.utils.clip_grad_norm_(model.parameters(), 1.0)
        optimizer.step()
        if step % 10 == 0:
            best = min(best, evaluate(model, data, 5))
            print(f"step {step}: {best:.3f}, lr {optimizer.param_groups[0]['lr']:.5f}")
    return best


# with a module for the loss, and one of torch's schedulers
def regress(x: Float[Tensor, "n 3"], y: Float[Tensor, "n 1"], epochs: int) -> float:
    model = nn.Sequential(nn.Linear(3, 16), nn.Tanh(), nn.Linear(16, 1))
    criterion = nn.MSELoss()
    optimizer = torch.optim.SGD(model.parameters(), lr=0.1, momentum=0.9)
    scheduler = torch.optim.lr_scheduler.CosineAnnealingLR(optimizer, T_max=epochs)
    total = 0.0
    for epoch in range(epochs):
        order = torch.randperm(x.shape[0])
        loss = criterion(model(x[order]), y[order])
        optimizer.zero_grad()
        loss.backward()
        optimizer.step()
        scheduler.step()
        total += loss.item()
    return total / max(epochs, 1)
