"""A script whose functions have no annotations: they're checked where they're called."""

import argparse

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor
from torch.utils.data import DataLoader, TensorDataset


class Net(nn.Module):
    def __init__(self, d_in: int, d_out: int):
        super().__init__()
        self.hidden = nn.Linear(d_in, 32)
        self.out = nn.Linear(32, d_out)

    def forward(self, x: Float[Tensor, "n d_in"]) -> Float[Tensor, "n d_out"]:
        return self.out(F.relu(self.hidden(x)))


def make_data(n, d, classes=10):
    x = torch.randn(n, d)
    y = torch.randint(0, classes, (n,))
    return x, y


def accuracy(logits, labels):
    predicted = logits.argmax(dim=1, keepdim=True)
    return predicted.eq(labels.view_as(predicted)).float().mean()


def train(args, model, device, loader, optimizer, epoch):
    model.train()
    for step, (x, y) in enumerate(loader):
        x, y = x.to(device), y.to(device)
        optimizer.zero_grad()
        logits = model(x)
        loss = F.cross_entropy(logits, y)
        loss.backward()
        optimizer.step()
        if step % args.log_interval == 0:
            print(f"epoch {epoch} [{step * len(x)}/{len(loader.dataset)}] {loss.item():.3f}")


@torch.no_grad()
def evaluate(model: nn.Module, device, loader: DataLoader) -> float:
    model.eval()
    total, hits = 0.0, 0.0
    for x, y in loader:
        x, y = x.to(device), y.to(device)
        logits = model(x)
        total += F.cross_entropy(logits, y, reduction="sum").item()
        hits += accuracy(logits, y).item() * len(y)
    count = len(loader.dataset)
    return total / count, hits / count


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--batch-size", type=int, default=64)
    parser.add_argument("--epochs", type=int, default=2)
    parser.add_argument("--lr", type=float, default=1e-2)
    parser.add_argument("--log-interval", type=int, default=5)
    args = parser.parse_args()
    device = torch.device("cpu")

    train_data = TensorDataset(*make_data(500, 8))
    images, labels = make_data(100, 8)
    test_data = TensorDataset(images, labels)
    train_loader = DataLoader(train_data, batch_size=args.batch_size, shuffle=True)
    test_loader = DataLoader(test_data, batch_size=args.batch_size)

    model = Net(8, 10).to(device)
    optimizer = torch.optim.Adam(model.parameters(), lr=args.lr)
    for epoch in range(1, args.epochs + 1):
        train(args, model, device, train_loader, optimizer, epoch)
        loss, hits = evaluate(model, device, test_loader)
        print(f"loss {loss:.3f}, accuracy {hits:.3f}")


if __name__ == "__main__":
    main()
