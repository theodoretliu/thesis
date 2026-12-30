"""Networks that nothing here runs, like most model.py files. Nothing says what their
inputs are, so they're tried on some that fit their layers (docs/74-unrun-networks.md)."""

import torch
import torch.nn as nn
import torch.nn.functional as F


class ConvNet(nn.Module):
    """It takes images of any size that's large enough."""

    def __init__(self, num_classes=10):
        super().__init__()
        self.conv1 = nn.Conv2d(3, 16, 3, padding=1)
        self.conv2 = nn.Conv2d(16, 32, 3, stride=2, padding=1)
        self.norm = nn.BatchNorm2d(32)
        self.fc = nn.Linear(32, num_classes)

    def forward(self, x):
        x = F.relu(self.conv1(x))
        x = F.relu(self.norm(self.conv2(x)))
        return self.fc(x.mean((2, 3)))


class LeNet(nn.Module):
    """It takes images of 28 by 28."""

    def __init__(self):
        super().__init__()
        self.conv1 = nn.Conv2d(1, 6, 5, padding=2)
        self.conv2 = nn.Conv2d(6, 16, 5)
        self.fc1 = nn.Linear(16 * 5 * 5, 120)
        self.fc2 = nn.Linear(120, 10)

    def forward(self, x):
        x = F.max_pool2d(F.relu(self.conv1(x)), 2)
        x = F.max_pool2d(F.relu(self.conv2(x)), 2)
        x = x.view(-1, 16 * 5 * 5)
        return self.fc2(F.relu(self.fc1(x)))


class Tagger(nn.Module):
    """It takes tokens."""

    def __init__(self, words=1000, dim=64, tags=12):
        super().__init__()
        self.embed = nn.Embedding(words, dim)
        self.rnn = nn.LSTM(dim, 32, batch_first=True, bidirectional=True)
        self.out = nn.Linear(2 * 32, tags)

    def forward(self, words):
        out, _ = self.rnn(self.embed(words))
        return self.out(out)


class Autoencoder(nn.Module):
    """It takes images of 28 by 28, flattened."""

    def __init__(self, sizes=(28 * 28, 128, 16)):
        super().__init__()
        down, up = [], []
        for a, b in zip(sizes, sizes[1:]):
            down += [nn.Linear(a, b), nn.ReLU()]
            up = [nn.Linear(b, a), nn.ReLU()] + up
        self.encoder = nn.Sequential(*down)
        self.decoder = nn.Sequential(*up)

    def forward(self, x):
        x = torch.flatten(x, 1)
        return self.decoder(self.encoder(x))


class Classifier(nn.Module):
    """Any sizes will do, so they stay unknown."""

    def __init__(self, input_size, hidden_size, num_layers, num_classes):
        super().__init__()
        self.rnn = nn.GRU(input_size, hidden_size, num_layers, batch_first=True, bidirectional=True)
        self.fc = nn.Linear(2 * hidden_size, num_classes)

    def forward(self, x):
        out, _ = self.rnn(x)
        return self.fc(out[:, -1])


class Adapter(nn.Module):
    """It only works if dim is width, which nothing here says is wrong."""

    def __init__(self, dim, width):
        super().__init__()
        self.down = nn.Linear(dim, width)

    def forward(self, x):
        return self.down(self.down(x))
