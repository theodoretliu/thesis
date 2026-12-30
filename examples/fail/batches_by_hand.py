"""Mistakes in batches taken with range(0, n, batch_size)."""

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Float
from torch import Tensor


class Classifier(nn.Module):
    def __init__(self, d_in: int, classes: int):
        super().__init__()
        self.out = nn.Linear(d_in, classes)

    def forward(self, x: Float[Tensor, "n d_in"]) -> Float[Tensor, "n classes"]:
        return self.out(x)

    def predict(self, x: Float[Tensor, "n d_in"], batch_size: int) -> Float[Tensor, "n classes"]:
        outs = []
        for i in range(0, x.shape[0], batch_size):
            # each batch has a row of the next one too
            outs.append(self(x[i : i + batch_size + 1]))
        # expect-error: in Classifier.predict
        return torch.cat(outs)


images, digits = torch.randn(50, 12), torch.randint(0, 10, (50,))
model = Classifier(12, 10)
for i in range(0, 50, 16):
    xb, yb = images[i : i + 16], digits[i : i + 15]
    # expect-error: in the top level, `F.cross_entropy(model(xb), yb)`: torch.nn.functional.cross_entropy
    F.cross_entropy(model(xb), yb)
    # expect-error: in the top level, `xb.view(16, 3, 4)`: torch.Tensor.view: Precondition not provable
    xb.view(16, 3, 4)

outs = []
for i in range(0, 50, 16):
    outs.append(model(images[i : i + 16]))
# expect-error: in the top level, `torch.cat(outs).view(64, 10)`: torch.Tensor.view: Precondition not provable: prod(A) = 500 = prod(B) = 640
torch.cat(outs).view(64, 10)
