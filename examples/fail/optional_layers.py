"""Mistakes with layers that a module only has when a setting is on."""

from jaxtyping import Float
from torch import Tensor, nn

# expect-error: optional_layers.py:20: in Unguarded.forward[emb=0], `self.up(x)`: `self.up` is None here
# expect-error: optional_layers.py:34: in OtherTest.forward[rank<=1], `self.up`: `self.up` isn't assigned in this case
# expect-error: optional_layers.py:48: in WrongWidth.forward[emb=0], `return self.out(x)`


# up is None by default
class Unguarded(nn.Module):
    def __init__(self, dim: int, emb: int = 0):
        super().__init__()
        self.up = nn.Linear(emb, dim) if emb != 0 else None
        self.emb = emb

    def forward(self, x: Float[Tensor, "b {self.emb}"]) -> Float[Tensor, "b dim"]:
        # this ran in training, where emb was set
        return self.up(x)


# a rank of 1 passes this test, and has no layers
class OtherTest(nn.Module):
    def __init__(self, dim: int, rank: int = 0):
        super().__init__()
        self.rank = rank
        if rank > 1:
            self.down = nn.Linear(dim, rank)
            self.up = nn.Linear(rank, dim)

    def forward(self, x: Float[Tensor, "b dim"]) -> Float[Tensor, "b dim"]:
        if self.rank > 0:
            x = self.up(self.down(x))
        return x


# out always takes emb features
class WrongWidth(nn.Module):
    def __init__(self, dim: int, emb: int = 0):
        super().__init__()
        self.up = nn.Linear(dim, emb) if emb != 0 else None
        self.out = nn.Linear(emb, dim)

    def forward(self, x: Float[Tensor, "b dim"]) -> Float[Tensor, "b dim"]:
        if self.up is not None:
            x = self.up(x)
        return self.out(x)
