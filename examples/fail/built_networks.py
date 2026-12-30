"""Mistakes that only show in what a network's constructor makes: its layers' sizes come
from loops, methods and lists."""
# expect-error: expected in_features = 32, got 64
# expect-error: `cfg` has no key 'widths'
# expect-error: in Halves(6).__init__: `torch.nn.Linear`'s `out_features` is an int, and it's given 3.0

import torch
import torch.nn as nn
import torch.nn.functional as F

class Block(nn.Module):
    expansion = 2

    def __init__(self, in_planes, planes, stride=1):
        super().__init__()
        self.conv1 = nn.Conv2d(in_planes, planes, 1, bias=False)
        self.bn1 = nn.BatchNorm2d(planes)
        self.conv2 = nn.Conv2d(planes, self.expansion * planes, 3, stride=stride, padding=1)
        self.bn2 = nn.BatchNorm2d(self.expansion * planes)
        if stride != 1 or in_planes != self.expansion * planes:
            self.shortcut = nn.Conv2d(in_planes, self.expansion * planes, 1, stride=stride)

    def forward(self, x):
        out = F.relu(self.bn1(self.conv1(x)))
        out = self.bn2(self.conv2(out))
        return F.relu(out + (self.shortcut(x) if hasattr(self, "shortcut") else x))


class ResNet(nn.Module):
    def __init__(self, block, num_blocks, num_classes=10):
        super().__init__()
        self.in_planes = 16
        self.conv = nn.Conv2d(3, 16, 3, padding=1)
        self.layer1 = self._make_layer(block, 16, num_blocks[0], stride=1)
        self.layer2 = self._make_layer(block, 32, num_blocks[1], stride=2)
        self.linear = nn.Linear(32, num_classes)

    def _make_layer(self, block, planes, num_blocks, stride):
        layers = []
        for stride in [stride] + [1] * (num_blocks - 1):
            layers.append(block(self.in_planes, planes, stride))
            self.in_planes = planes * block.expansion
        return nn.Sequential(*layers)

    def forward(self, x):
        out = self.layer2(self.layer1(self.conv(x)))
        out = F.adaptive_avg_pool2d(out, 1)
        return self.linear(out.view(out.size(0), -1))


class MLP(nn.Module):
    def __init__(self, cfg):
        super().__init__()
        sizes = cfg["widths"]
        self.layers = nn.ModuleList(nn.Linear(a, b) for a, b in zip(sizes, sizes[1:]))

    def forward(self, x):
        for layer in self.layers:
            x = F.relu(layer(x))
        return x


class Halves(nn.Module):
    def __init__(self, dim):
        super().__init__()
        self.down = nn.Linear(dim, dim / 2)

    def forward(self, x):
        return self.down(x)


def ResNet14():
    return ResNet(Block, [2, 2])


images = torch.randn(4, 3, 32, 32)
resnet = ResNet14()
print(resnet(images).view(4, 10).shape)
mlp = MLP({"sizes": [4, 8]})
halves = Halves(6)
