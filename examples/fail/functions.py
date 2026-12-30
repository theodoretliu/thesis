"""Mistakes in functions without annotations, which are found where they're called."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from torch.utils.data import DataLoader, TensorDataset


def make_data(n, d):
    x = torch.randn(n, d)
    y = torch.randint(0, 10, (n,))
    return x, y


def train(model, loader, optimizer):
    for x, y in loader:
        # expect-error: in train, `logits = model(x)`: torch.nn.Linear.forward
        logits = model(x)
        loss = F.cross_entropy(logits, y)
        optimizer.zero_grad()
        loss.backward()
        optimizer.step()


def accuracy(logits, labels):
    # expect-error: in accuracy, `return (logits.argmax(dim=1) == labels.view(-1, 2)).sum() / len(labels)`
    return (logits.argmax(dim=1) == labels.view(-1, 2)).sum() / len(labels)


def evaluate(model, data):
    x, y = data
    # expect-error: in evaluate: `criterion` isn't defined before this: only `main` has it
    return criterion(model(x), y)


def main():
    criterion = nn.CrossEntropyLoss()
    model = nn.Linear(8, 10)
    optimizer = torch.optim.SGD(model.parameters(), lr=0.1)
    # the images have 9 columns, and the model takes 8
    loader = DataLoader(TensorDataset(*make_data(100, 9)), batch_size=20)
    train(model, loader, optimizer)
    images, labels = make_data(50, 8)
    print(accuracy(model(images), labels))
    print(evaluate(model, make_data(50, 8)), criterion)


if __name__ == "__main__":
    main()
