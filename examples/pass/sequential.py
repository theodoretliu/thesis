import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


def mlp(d: int, hidden: int) -> nn.Sequential:
    return nn.Sequential(nn.Linear(d, hidden), nn.GELU(), nn.Linear(hidden, d))


class Block(nn.Module):
    def __init__(self, d: int) -> None:
        super().__init__()
        self.norm = nn.LayerNorm(d)
        self.mlp = mlp(d, 4 * d)

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
        return x + self.mlp(self.norm(x))


class Classifier(nn.Module):
    """8 by 8 images to logits."""

    def __init__(self, channels: int, d: int, depth: int, classes: int) -> None:
        super().__init__()
        self.features = nn.Sequential(
            nn.Conv2d(channels, 16, 3, padding=1),
            nn.BatchNorm2d(16),
            nn.ReLU(),
            nn.MaxPool2d(2),
            nn.Flatten(),
        )
        self.head = nn.Sequential(
            nn.Linear(16 * 4 * 4, d),
            *[Block(d) for _ in range(depth)],
            nn.Sequential(nn.LayerNorm(d), nn.Linear(d, classes)),
        )

    def forward(self, x: Float[Tensor, "b channels 8 8"]) -> Float[Tensor, "b classes"]:
        return self.head(self.features(x))
