"""A script with a `main` function, arguments, and batches from a DataLoader."""

import argparse

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor
from torch.utils.data import DataLoader, TensorDataset, random_split


class Net(nn.Module):
    def __init__(self, d_in: int, d_hidden: int, d_out: int):
        super().__init__()
        self.hidden = nn.Linear(d_in, d_hidden)
        self.out = nn.Linear(d_hidden, d_out)

    def forward(self, x: Float[Tensor, "n d_in"]) -> Float[Tensor, "n d_out"]:
        return self.out(F.relu(self.hidden(x)))


def parse_args():
    parser = argparse.ArgumentParser(description="Train a classifier.")
    parser.add_argument("--batch-size", type=int, default=32)
    parser.add_argument("--hidden", type=int, default=64, help="the hidden layer's width")
    parser.add_argument("--epochs", type=int, default=2)
    parser.add_argument("--lr", type=float, default=0.1)
    parser.add_argument("--resume", default=None)
    parser.add_argument("--norm", action="store_true", help="normalise the images")
    return parser.parse_args()


def main():
    args = parse_args()
    device = "cuda" if torch.cuda.is_available() else "cpu"
    images, labels = torch.randn(1000, 8, 8), torch.randint(0, 10, (1000,))
    if args.norm:
        images = (images - images.mean(dim=0)) / images.std(dim=0)
    n_train = int(0.9 * len(images))
    data = TensorDataset(images, labels)
    train, test = random_split(data, [n_train, len(data) - n_train])
    train_loader = DataLoader(train, batch_size=args.batch_size, shuffle=True)
    test_loader = DataLoader(test, batch_size=args.batch_size)

    model = Net(8 * 8, args.hidden, 10).to(device)
    optimizer = torch.optim.SGD(model.parameters(), lr=args.lr, momentum=0.9)
    if args.resume:
        model.load_state_dict(torch.load(args.resume))

    for epoch in range(args.epochs):
        model.train()
        for step, (x, y) in enumerate(train_loader):
            x, y = x.to(device), y.to(device)
            loss = F.cross_entropy(model(x.view(x.size(0), -1)), y)
            optimizer.zero_grad()
            loss.backward()
            optimizer.step()
            if step % 10 == 0:
                print(f"epoch {epoch}, step {step}/{len(train_loader)}: {loss.item():.3f}")

        model.eval()
        correct = 0
        with torch.no_grad():
            for batch in test_loader:
                x, y = batch
                logits = model(x.to(device).flatten(1))
                correct += (logits.argmax(dim=1) == y.to(device)).sum().item()
        print(f"accuracy {correct / len(test_loader.dataset):.3f}")


if __name__ == "__main__":
    main()
