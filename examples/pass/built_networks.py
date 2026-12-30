"""Networks that say no shapes, whose constructors loop, call methods, and are given
classes and lists: they're run on what they're given (docs/73-built-networks.md)."""

import torch
import torch.nn as nn
import torch.nn.functional as F

cfgs = {
    "small": [8, "M", 16, "M"],
    "large": [8, 8, "M", 16, 16, "M", 32, "M"],
}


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
        self.linear = nn.Linear(32 * block.expansion, num_classes)

    def _make_layer(self, block, planes, num_blocks, stride):
        layers = []
        for stride in [stride] + [1] * (num_blocks - 1):
            layers.append(block(self.in_planes, planes, stride))
            self.in_planes = planes * block.expansion
        return nn.Sequential(*layers)

    def forward(self, x):
        out = self.layer2(self.layer1(self.conv(x)))
        out = F.avg_pool2d(out, 16)
        return self.linear(out.view(out.size(0), -1))


class VGG(nn.Module):
    def __init__(self, name):
        super().__init__()
        self.features = self._make_layers(cfgs[name])
        self.classifier = nn.Linear(32 * 4 * 4, 10)

    def _make_layers(self, cfg):
        layers = []
        in_channels = 3
        for x in cfg:
            if x == "M":
                layers += [nn.MaxPool2d(kernel_size=2, stride=2)]
            else:
                layers += [nn.Conv2d(in_channels, x, kernel_size=3, padding=1), nn.ReLU()]
                in_channels = x
        return nn.Sequential(*layers)

    def forward(self, x):
        out = self.features(x)
        return self.classifier(torch.flatten(out, 1))


def ResNet14():
    return ResNet(Block, [2, 2])


images = torch.randn(4, 3, 32, 32)
resnet = ResNet14()
print(resnet(images).view(4, 10).shape)
vgg = VGG("large")
print(vgg(images).view(4, 10).shape)
