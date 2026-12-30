"""What goes wrong with images of a known size."""

import torch
import torch.nn as nn
from torchvision import datasets, transforms


class Net(nn.Module):
    def __init__(self, size, hidden):
        super(Net, self).__init__()
        self.a = nn.Linear(size, hidden)

    def forward(self, x):
        # expect-error: expected in_features = 784, got 3072
        return self.a(torch.flatten(x, 1))


# expect-error: has 3 numbers for `mean`, and the images have 1 channel
colors = transforms.Compose([transforms.ToTensor(), transforms.Normalize((0.5,) * 3, (0.5,) * 3)])
gray = datasets.MNIST("data", transform=colors)

data = datasets.CIFAR10("data", train=False, transform=transforms.ToTensor())
loader = torch.utils.data.DataLoader(data, batch_size=64)
model = Net(28 * 28, 32)
for i, (images, labels) in enumerate(loader):
    if i < 157:  # and the last one, 156, has 16
        # expect-error: `images.view(64, 3 * 32 * 32)`
        images.view(64, 3 * 32 * 32)
for images, labels in loader:
    scores = model(images)
