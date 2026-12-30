"""A script without any shapes in it, in the style of PyTorch's own examples."""

import torch
import torch.nn as nn
import torch.nn.functional as F


class Net(nn.Module):
    def __init__(self):
        super(Net, self).__init__()
        self.conv = nn.Conv2d(1, 8, 3)
        self.out = nn.Linear(8 * 13 * 13, 10)

    def forward(self, x):
        x = F.max_pool2d(F.relu(self.conv(x)), 2)
        return self.out(torch.flatten(x, 1))


def train(model: nn.Module, images: torch.Tensor, digits: torch.Tensor):
    optimizer = torch.optim.SGD(model.parameters(), lr=0.01)
    loss = F.cross_entropy(model(images), digits)
    optimizer.zero_grad()
    loss.backward()
    optimizer.step()
    return loss


def describe(settings: dict) -> str:
    return ", ".join(f"{k}={v}" for k, v in settings.items())


if __name__ == "__main__":
    train(Net(), torch.randn(4, 1, 28, 28), torch.randint(0, 10, (4,)))
