"""Mistakes with a DataLoader's batches, and with a script's arguments."""

import argparse

import torch
import torch.nn as nn
import torch.nn.functional as F
from torch.utils.data import DataLoader, TensorDataset, random_split


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--batch-size", type=int, default=32)
    parser.add_argument("--hidden", type=int, default=64)
    parser.add_argument("--norm", action="store_true")
    args = parser.parse_args()

    images, labels = torch.randn(1000, 8), torch.randint(0, 10, (1000,))
    if args.norm:
        # expect-error: Cannot compute Broadcasted(A, B) for A = [1000, 8], B = [1000]
        print(images - images.mean(dim=1))
    data = TensorDataset(images, labels)
    # expect-error: sum_of_lengths = 1050 = n = 1000
    train, test = random_split(data, [900, 150])
    loader = DataLoader(data, batch_size=args.batch_size, shuffle=True)
    net = nn.Linear(8, 10)

    # expect-error: `args` has no argument `width`
    wide = nn.Linear(8, args.width)

    # the last batch is of 8, and not 32
    for x, y in loader:
        # expect-error: in the top level, `rows = net(x).view(args.batch_size, 2, 5)`
        rows = net(x).view(args.batch_size, 2, 5)

    for x, y in loader:
        # expect-error: torch.nn.functional.cross_entropy
        loss = F.cross_entropy(net(x).T, y)

    # expect-error: each batch has 2 arrays, and 3 are expected here
    for i, (x, y, z) in enumerate(loader):
        print(i)


if __name__ == "__main__":
    main()
