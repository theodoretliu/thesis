# Shapes of torch.nn's modules; see ../__init__.pyi for the stub syntax.
#
# A module class subclasses Module. Its instance dims are the int
# parameters of __init__: a dim in a method's annotation named after one is
# that int, so Linear's forward maps "*B in_features" to "*B out_features".
# Asserts in __init__ are preconditions of the constructor, and every
# instance satisfies them, so its methods may assume them. A class-level
# annotation declares an attribute's shape, over the instance dims.

from typing import Literal, overload

from jaxtyping import Float, Int, Shaped
from torch import Tensor

class Module: ...

# the frontend knows its modules, and calls each in turn
class Sequential(Module): ...

# a tensor that's a module's weight: torch.nn.Parameter is a Tensor subclass
def Parameter(data: Shaped[Tensor, "*A"], requires_grad: bool = True) -> Shaped[Tensor, "*A"]: ...

class Linear(Module):
    in_features: int
    out_features: int
    weight: Float[Tensor, "out_features in_features"]
    def __init__(self, in_features: int, out_features: int, bias: bool = True) -> None:
        assert in_features >= 0 and out_features >= 0
    def forward(self, input: Float[Tensor, "*B in_features"]) -> Float[Tensor, "*B out_features"]: ...

class Embedding(Module):
    num_embeddings: int
    embedding_dim: int
    weight: Float[Tensor, "num_embeddings embedding_dim"]
    def __init__(self, num_embeddings: int, embedding_dim: int) -> None:
        assert num_embeddings >= 0 and embedding_dim >= 0
    def forward(self, input: Int[Tensor, "*A"]) -> Float[Tensor, "*A embedding_dim"]: ...

# normalized_shape as an int: the last dim
class LayerNorm(Module):
    def __init__(self, normalized_shape: int, eps: float = 1e-5, elementwise_affine: bool = True, bias: bool = True) -> None:
        assert normalized_shape >= 0
    def forward(self, input: Float[Tensor, "*B normalized_shape"]) -> Float[Tensor, "*B normalized_shape"]: ...

class Dropout(Module):
    def __init__(self, p: float = 0.5, inplace: bool = False) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class ReLU(Module):
    def __init__(self, inplace: bool = False) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class SiLU(Module):
    def __init__(self, inplace: bool = False) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class Sigmoid(Module):
    def forward(self, input: Float[Tensor, "*A"]) -> Float[Tensor, "*A"]: ...

class Tanh(Module):
    def forward(self, input: Float[Tensor, "*A"]) -> Float[Tensor, "*A"]: ...

class Identity(Module):
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

# start_dim and end_dim are only stubbed at their defaults
class Flatten(Module):
    def __init__(self, start_dim: Literal[1] = 1, end_dim: Literal[-1] = -1) -> None: ...
    def forward(self, input: Shaped[Tensor, "b *A"]) -> Shaped[Tensor, "b prod(A)"]:
        assert rank(A) >= 1

# while training, torch also rejects a batch with one value per channel (b * h *
# w == 1), which isn't checked: it's fine in eval mode
class BatchNorm2d(Module):
    num_features: int
    weight: Float[Tensor, "num_features"]
    bias: Float[Tensor, "num_features"]
    def __init__(self, num_features: int, eps: float = 1e-5, momentum: float = 0.1, affine: bool = True, track_running_stats: bool = True) -> None:
        assert num_features >= 1
    def forward(self, input: Float[Tensor, "b num_features h w"]) -> Float[Tensor, "b num_features h w"]: ...

# approximate="tanh" isn't stubbed: stubs can't take strings yet
class GELU(Module):
    def __init__(self) -> None: ...
    def forward(self, input: Float[Tensor, "*A"]) -> Float[Tensor, "*A"]: ...

# each group of in_channels // groups channels makes out_channels // groups.
# kernel_size and the rest are ints: torch also takes a tuple, and a string as
# the padding
class Conv1d(Module):
    in_channels: int
    out_channels: int
    groups: int
    weight: Float[Tensor, "out_channels in_channels//groups kernel_size"]
    def __init__(self, in_channels: int, out_channels: int, kernel_size: int, stride: int = 1, padding: int = 0, dilation: int = 1, groups: int = 1, bias: bool = True) -> None:
        assert in_channels >= 0 and out_channels >= 1 and kernel_size >= 1
        assert stride >= 1 and padding >= 0 and dilation >= 1 and groups >= 1
        assert groups * (in_channels // groups) == in_channels
        assert groups * (out_channels // groups) == out_channels
    @overload
    def forward(self, input: Float[Tensor, "b in_channels l"]) -> Float[Tensor, "b out_channels (l+2*padding-dilation*(kernel_size-1)-1)//stride+1"]:
        assert l >= 1
        assert dilation * (kernel_size - 1) + 1 <= l + 2 * padding
    @overload
    def forward(self, input: Float[Tensor, "in_channels l"]) -> Float[Tensor, "out_channels (l+2*padding-dilation*(kernel_size-1)-1)//stride+1"]:
        assert l >= 1
        assert dilation * (kernel_size - 1) + 1 <= l + 2 * padding

class Conv2d(Module):
    in_channels: int
    out_channels: int
    groups: int
    weight: Float[Tensor, "out_channels in_channels//groups kernel_size kernel_size"]
    def __init__(self, in_channels: int, out_channels: int, kernel_size: int, stride: int = 1, padding: int = 0, dilation: int = 1, groups: int = 1, bias: bool = True) -> None:
        assert in_channels >= 0 and out_channels >= 1 and kernel_size >= 1
        assert stride >= 1 and padding >= 0 and dilation >= 1 and groups >= 1
        assert groups * (in_channels // groups) == in_channels
        assert groups * (out_channels // groups) == out_channels
    @overload
    def forward(self, input: Float[Tensor, "b in_channels h w"]) -> Float[Tensor, "b out_channels (h+2*padding-dilation*(kernel_size-1)-1)//stride+1 (w+2*padding-dilation*(kernel_size-1)-1)//stride+1"]:
        assert h >= 1 and w >= 1
        assert dilation * (kernel_size - 1) + 1 <= h + 2 * padding
        assert dilation * (kernel_size - 1) + 1 <= w + 2 * padding
    @overload
    def forward(self, input: Float[Tensor, "in_channels h w"]) -> Float[Tensor, "out_channels (h+2*padding-dilation*(kernel_size-1)-1)//stride+1 (w+2*padding-dilation*(kernel_size-1)-1)//stride+1"]:
        assert h >= 1 and w >= 1
        assert dilation * (kernel_size - 1) + 1 <= h + 2 * padding
        assert dilation * (kernel_size - 1) + 1 <= w + 2 * padding

# stride's default is kernel_size. return_indices and ceil_mode aren't stubbed
class MaxPool2d(Module):
    def __init__(self, kernel_size: int, stride: int = kernel_size, padding: int = 0, dilation: int = 1) -> None:
        assert kernel_size >= 1 and stride >= 1 and dilation >= 1
        assert 0 <= padding and 2 * padding <= kernel_size
    @overload
    def forward(self, input: Shaped[Tensor, "b c h w"]) -> Shaped[Tensor, "b c (h+2*padding-dilation*(kernel_size-1)-1)//stride+1 (w+2*padding-dilation*(kernel_size-1)-1)//stride+1"]:
        assert c >= 1 and h >= 1 and w >= 1
        assert dilation * (kernel_size - 1) + 1 <= h + 2 * padding
        assert dilation * (kernel_size - 1) + 1 <= w + 2 * padding
    @overload
    def forward(self, input: Shaped[Tensor, "c h w"]) -> Shaped[Tensor, "c (h+2*padding-dilation*(kernel_size-1)-1)//stride+1 (w+2*padding-dilation*(kernel_size-1)-1)//stride+1"]:
        assert c >= 1 and h >= 1 and w >= 1
        assert dilation * (kernel_size - 1) + 1 <= h + 2 * padding
        assert dilation * (kernel_size - 1) + 1 <= w + 2 * padding

class AdaptiveAvgPool2d(Module):
    def __init__(self, output_size: int | tuple[int, int]) -> None:
        assert output_size_h >= 0 and output_size_w >= 0
    @overload
    def forward(self, input: Float[Tensor, "b c h w"]) -> Float[Tensor, "b c output_size_h output_size_w"]: ...
    @overload
    def forward(self, input: Float[Tensor, "c h w"]) -> Float[Tensor, "c output_size_h output_size_w"]: ...
