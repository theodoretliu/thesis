"""Mistakes with settings that may be None, and with sizes __init__ computes."""

from typing import Optional

from jaxtyping import Float
from torch import Tensor, nn

# expect-error: settings.py:19: in Untested.__init__[hidden=None]: `hidden` is None here
# expect-error: settings.py:33: in Rescaled.forward[scale!=None], `return self.down(self.up(x))`
# expect-error: got int(scale * hidden)
# expect-error: settings.py:48: in Grouped.forward[kv_heads!=None], `return q + k`: operator.add


# hidden's default is None
class Untested(nn.Module):
    def __init__(self, d: int, hidden: Optional[int] = None):
        super().__init__()
        self.up = nn.Linear(d, 4 * d if hidden is None else hidden)
        self.down = nn.Linear(hidden, d)


# down is built before hidden is scaled, so it only fits without a scale
class Rescaled(nn.Module):
    def __init__(self, d: int, scale: Optional[float] = None):
        super().__init__()
        hidden = 4 * d
        self.down = nn.Linear(hidden, d)
        if scale is not None:
            hidden = int(scale * hidden)
        self.up = nn.Linear(d, hidden)

    def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
        return self.down(self.up(x))


# the keys' heads are only as many as the queries' if kv_heads is None
class Grouped(nn.Module):
    def __init__(self, d: int, heads: int, kv_heads: Optional[int] = None):
        super().__init__()
        self.heads = heads
        self.kv_heads = kv_heads if kv_heads is not None else heads
        self.wq = nn.Linear(d, heads)
        self.wk = nn.Linear(d, self.kv_heads)

    def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n {self.heads}"]:
        q = self.wq(x)
        k = self.wk(x)
        return q + k
