"""A script as people write it: torchvision's images, and a constructor without type hints."""

import argparse

import torch
import torch.nn as nn
import torch.nn.functional as F
from torchvision import datasets, transforms


class Net(nn.Module):
    def __init__(self, channels, hidden, classes=10):
        super(Net, self).__init__()
        self.conv = nn.Conv2d(channels, 8, 3)
        self.a = nn.Linear(8 * 13 * 13, hidden)
        self.b = nn.Linear(hidden, classes)

    def forward(self, x):
        x = F.max_pool2d(F.relu(self.conv(x)), 2)
        return self.b(F.relu(self.a(torch.flatten(x, 1))))


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--batch-size", type=int, default=64)
    parser.add_argument("--hidden", type=int, default=128)
    parser.add_argument("--no-accel", action="store_true")
    args = parser.parse_args()

    accel = not args.no_accel and torch.accelerator.is_available()
    if accel:
        device = torch.accelerator.current_accelerator()
    else:
        device = torch.device("cpu")
    options = {"batch_size": args.batch_size}
    if accel:
        options.update({"num_workers": 1, "pin_memory": True})
    transform = transforms.Compose(
        [transforms.ToTensor(), transforms.Normalize((0.1307,), (0.3081,))]
    )
    data = datasets.MNIST("data", train=True, download=True, transform=transform)
    loader = torch.utils.data.DataLoader(data, shuffle=True, **options)

    model = Net(1, args.hidden).to(device)
    optimizer = torch.optim.SGD(model.parameters(), lr=0.1)
    for i, (images, labels) in enumerate(loader):
        images, labels = images.to(device), labels.to(device)
        scores = model(images)
        loss = F.cross_entropy(scores, labels)
        optimizer.zero_grad()
        loss.backward()
        optimizer.step()
        if i == 0:  # only the last batch is smaller
            first = scores.data.view(args.batch_size, 2, 5)
            print("{}/{} {:.4f}".format(i, len(loader), first.mean().item()))


if __name__ == "__main__":
    main()
