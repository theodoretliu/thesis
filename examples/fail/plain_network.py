"""Networks without any shapes in them: what a call gives shows what's wrong inside."""

import torch
import torch.nn as nn
import torch.nn.functional as F


class Block(nn.Module):
    def __init__(self, width: int, hidden: int):
        super(Block, self).__init__()
        self.up = nn.Linear(width, hidden)
        self.down = nn.Linear(hidden, width)

    def forward(self, x):
        return x + self.down(F.relu(self.up(x)))


class Net(nn.Module):
    def __init__(self):
        super(Net, self).__init__()
        self.conv = nn.Conv2d(3, 8, 3)
        self.blocks = nn.Sequential(Block(1352, 64), Block(1352, 64))
        self.out = nn.Linear(1352, 10)

    def features(self, x):
        x = F.max_pool2d(F.relu(self.conv(x)), 2)
        return torch.flatten(x, 1)

    def forward(self, x):
        x = self.features(x)
        if self.training:
            x = F.dropout(x, 0.1)
        # expect-error: in Net.forward, `return self.out(self.blocks(x)), x.T @ x.T`
        return self.out(self.blocks(x)), x.T @ x.T


class Small(nn.Module):
    def __init__(self):
        super(Small, self).__init__()
        self.conv = nn.Conv2d(3, 8, 3)
        self.out = nn.Linear(8 * 13 * 13, 10)

    def forward(self, x):
        x = F.max_pool2d(F.relu(self.conv(x)), 2)
        # expect-error: expected in_features = 1352, got 1800
        return self.out(torch.flatten(x, 1))


Net()(torch.randn(4, 3, 28, 28))
Small()(torch.randn(4, 3, 28, 28))
Small()(torch.randn(4, 3, 32, 32))
