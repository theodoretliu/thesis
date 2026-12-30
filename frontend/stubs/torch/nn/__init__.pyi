# Shapes of torch.nn's modules; see ../__init__.pyi for the stub syntax.
#
# A module class subclasses Module. Its instance dims are the int
# parameters of __init__: a dim in a method's annotation named after one is
# that int, so Linear's forward maps "*B in_features" to "*B out_features".
# Asserts in __init__ are preconditions of the constructor, and every
# instance satisfies them, so its methods may assume them. A class-level
# annotation declares an attribute's shape, over the instance dims.

from typing import Literal, Optional, overload

from jaxtyping import Float, Int, Shaped
from torch import Tensor, device, dtype

class Module: ...

# the frontend knows its modules, and calls each in turn
class Sequential(Module): ...

# a tensor that's a module's weight: torch.nn.Parameter is a Tensor subclass
def Parameter(data: Shaped[Tensor, "*A"], requires_grad: bool = True) -> Shaped[Tensor, "*A"]: ...

class Linear(Module):
    in_features: int
    out_features: int
    weight: Float[Tensor, "out_features in_features"]
    def __init__(self, in_features: int, out_features: int, bias: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert in_features >= 0 and out_features >= 0
    def forward(self, input: Float[Tensor, "*B in_features"]) -> Float[Tensor, "*B out_features"]: ...

class Embedding(Module):
    num_embeddings: int
    embedding_dim: int
    weight: Float[Tensor, "num_embeddings embedding_dim"]
    def __init__(self, num_embeddings: int, embedding_dim: int, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert num_embeddings >= 0 and embedding_dim >= 0
    def forward(self, input: Int[Tensor, "*A"]) -> Float[Tensor, "*A embedding_dim"]:
        assert input.max() < num_embeddings

# normalized_shape as an int: the last dim
class LayerNorm(Module):
    def __init__(self, normalized_shape: int, eps: float = 1e-5, elementwise_affine: bool = True, bias: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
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
    def __init__(self, num_features: int, eps: float = 1e-5, momentum: float = 0.1, affine: bool = True, track_running_stats: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert num_features >= 1
    def forward(self, input: Float[Tensor, "b num_features h w"]) -> Float[Tensor, "b num_features h w"]: ...

class GELU(Module):
    def __init__(self, approximate: Literal["none", "tanh"] = "none") -> None: ...
    def forward(self, input: Float[Tensor, "*A"]) -> Float[Tensor, "*A"]: ...

# each group of in_channels // groups channels makes out_channels // groups.
# torch also takes a tuple in Conv1d, and a string as the padding
class Conv1d(Module):
    in_channels: int
    out_channels: int
    groups: int
    weight: Float[Tensor, "out_channels in_channels//groups kernel_size"]
    def __init__(self, in_channels: int, out_channels: int, kernel_size: int, stride: int = 1, padding: int = 0, dilation: int = 1, groups: int = 1, bias: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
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
    weight: Float[Tensor, "out_channels in_channels//groups kernel_size_h kernel_size_w"]
    def __init__(self, in_channels: int, out_channels: int, kernel_size: int | tuple[int, int], stride: int | tuple[int, int] = 1, padding: int | tuple[int, int] = 0, dilation: int | tuple[int, int] = 1, groups: int = 1, bias: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert in_channels >= 0 and out_channels >= 1 and kernel_size_h >= 1 and kernel_size_w >= 1
        assert stride_h >= 1 and stride_w >= 1 and padding_h >= 0 and padding_w >= 0 and dilation_h >= 1 and dilation_w >= 1 and groups >= 1
        assert groups * (in_channels // groups) == in_channels
        assert groups * (out_channels // groups) == out_channels
    @overload
    def forward(self, input: Float[Tensor, "b in_channels h w"]) -> Float[Tensor, "b out_channels (h+2*padding_h-dilation_h*(kernel_size_h-1)-1)//stride_h+1 (w+2*padding_w-dilation_w*(kernel_size_w-1)-1)//stride_w+1"]:
        assert h >= 1 and w >= 1
        assert dilation_h * (kernel_size_h - 1) + 1 <= h + 2 * padding_h
        assert dilation_w * (kernel_size_w - 1) + 1 <= w + 2 * padding_w
    @overload
    def forward(self, input: Float[Tensor, "in_channels h w"]) -> Float[Tensor, "out_channels (h+2*padding_h-dilation_h*(kernel_size_h-1)-1)//stride_h+1 (w+2*padding_w-dilation_w*(kernel_size_w-1)-1)//stride_w+1"]:
        assert h >= 1 and w >= 1
        assert dilation_h * (kernel_size_h - 1) + 1 <= h + 2 * padding_h
        assert dilation_w * (kernel_size_w - 1) + 1 <= w + 2 * padding_w

# stride's default is kernel_size. return_indices and ceil_mode aren't stubbed
class MaxPool2d(Module):
    def __init__(self, kernel_size: int | tuple[int, int], stride: int | tuple[int, int] = kernel_size, padding: int | tuple[int, int] = 0, dilation: int | tuple[int, int] = 1) -> None:
        assert kernel_size_h >= 1 and kernel_size_w >= 1 and stride_h >= 1 and stride_w >= 1 and dilation_h >= 1 and dilation_w >= 1
        assert 0 <= padding_h and 0 <= padding_w and 2 * padding_h <= kernel_size_h and 2 * padding_w <= kernel_size_w
    @overload
    def forward(self, input: Shaped[Tensor, "b c h w"]) -> Shaped[Tensor, "b c (h+2*padding_h-dilation_h*(kernel_size_h-1)-1)//stride_h+1 (w+2*padding_w-dilation_w*(kernel_size_w-1)-1)//stride_w+1"]:
        assert c >= 1 and h >= 1 and w >= 1
        assert dilation_h * (kernel_size_h - 1) + 1 <= h + 2 * padding_h
        assert dilation_w * (kernel_size_w - 1) + 1 <= w + 2 * padding_w
    @overload
    def forward(self, input: Shaped[Tensor, "c h w"]) -> Shaped[Tensor, "c (h+2*padding_h-dilation_h*(kernel_size_h-1)-1)//stride_h+1 (w+2*padding_w-dilation_w*(kernel_size_w-1)-1)//stride_w+1"]:
        assert c >= 1 and h >= 1 and w >= 1
        assert dilation_h * (kernel_size_h - 1) + 1 <= h + 2 * padding_h
        assert dilation_w * (kernel_size_w - 1) + 1 <= w + 2 * padding_w

class LeakyReLU(Module):
    def __init__(self, negative_slope: float = 0.01, inplace: bool = False) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class ELU(Module):
    def __init__(self, alpha: float = 1.0, inplace: bool = False) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class Mish(Module):
    def __init__(self, inplace: bool = False) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class Hardswish(Module):
    def __init__(self, inplace: bool = False) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class ReLU6(Module):
    def __init__(self, inplace: bool = False) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class Softplus(Module):
    def __init__(self, beta: float = 1.0, threshold: float = 20.0) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class LogSigmoid(Module):
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class Dropout1d(Module):
    def __init__(self, p: float = 0.5, inplace: bool = False) -> None: ...
    @overload
    def forward(self, input: Shaped[Tensor, "b c l"]) -> Shaped[Tensor, "b c l"]: ...
    @overload
    def forward(self, input: Shaped[Tensor, "c l"]) -> Shaped[Tensor, "c l"]: ...

# torch warns about any but 3 or 4 dims, and takes them
class Dropout2d(Module):
    def __init__(self, p: float = 0.5, inplace: bool = False) -> None: ...
    def forward(self, input: Shaped[Tensor, "b c *A"]) -> Shaped[Tensor, "b c *A"]: ...

class Dropout3d(Module):
    def __init__(self, p: float = 0.5, inplace: bool = False) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...

class Softmax(Module):
    def __init__(self, dim: int) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]:
        assert -max(rank(A), 1) <= dim and dim < max(rank(A), 1)

# normalized_shape is one dim, the last: torch allows several
class RMSNorm(Module):
    weight: Float[Tensor, "normalized_shape"]
    def __init__(self, normalized_shape: int, eps: float = 1e-5, elementwise_affine: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert normalized_shape >= 0
    def forward(self, input: Float[Tensor, "*B normalized_shape"]) -> Float[Tensor, "*B normalized_shape"]: ...

# while training, torch also rejects a group with one value (see BatchNorm2d)
class GroupNorm(Module):
    num_groups: int
    num_channels: int
    def __init__(self, num_groups: int, num_channels: int, eps: float = 1e-5, affine: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert num_groups >= 1 and num_channels >= 1
        assert num_groups * (num_channels // num_groups) == num_channels
    def forward(self, input: Float[Tensor, "b num_channels *D"]) -> Float[Tensor, "b num_channels *D"]:
        assert prod(D) >= 1 and b >= 1

# also takes [b, c]
class BatchNorm1d(Module):
    num_features: int
    weight: Float[Tensor, "num_features"]
    bias: Float[Tensor, "num_features"]
    def __init__(self, num_features: int, eps: float = 1e-5, momentum: float = 0.1, affine: bool = True, track_running_stats: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert num_features >= 1
    @overload
    def forward(self, input: Float[Tensor, "b num_features l"]) -> Float[Tensor, "b num_features l"]: ...
    @overload
    def forward(self, input: Float[Tensor, "b num_features"]) -> Float[Tensor, "b num_features"]: ...

# batch_first and bidirectional are bools, declared ints so that they're instance
# dims, 0 or 1. the output has the input's first two dims in either order, and only
# where the batch is among them depends on batch_first
class RNN(Module):
    input_size: int
    hidden_size: int
    num_layers: int
    def __init__(self, input_size: int, hidden_size: int, num_layers: int = 1, nonlinearity: Literal["tanh", "relu"] = "tanh", bias: bool = True, batch_first: int = 0, dropout: float = 0.0, bidirectional: int = 0, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert input_size >= 1 and hidden_size >= 1 and num_layers >= 1
    @overload
    def forward(self, input: Float[Tensor, "n m input_size"], hx: Optional[Float[Tensor, "(1+bidirectional)*num_layers batch_first*n+(1-batch_first)*m hidden_size"]] = None) -> tuple[Float[Tensor, "n m (1+bidirectional)*hidden_size"], Float[Tensor, "(1+bidirectional)*num_layers batch_first*n+(1-batch_first)*m hidden_size"]]:
        assert batch_first * m + (1 - batch_first) * n >= 1
    @overload
    def forward(self, input: Float[Tensor, "n input_size"], hx: Optional[Float[Tensor, "(1+bidirectional)*num_layers hidden_size"]] = None) -> tuple[Float[Tensor, "n (1+bidirectional)*hidden_size"], Float[Tensor, "(1+bidirectional)*num_layers hidden_size"]]:
        assert n >= 1
    def flatten_parameters(self) -> None: ...

class GRU(Module):
    input_size: int
    hidden_size: int
    num_layers: int
    def __init__(self, input_size: int, hidden_size: int, num_layers: int = 1, bias: bool = True, batch_first: int = 0, dropout: float = 0.0, bidirectional: int = 0, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert input_size >= 1 and hidden_size >= 1 and num_layers >= 1
    @overload
    def forward(self, input: Float[Tensor, "n m input_size"], hx: Optional[Float[Tensor, "(1+bidirectional)*num_layers batch_first*n+(1-batch_first)*m hidden_size"]] = None) -> tuple[Float[Tensor, "n m (1+bidirectional)*hidden_size"], Float[Tensor, "(1+bidirectional)*num_layers batch_first*n+(1-batch_first)*m hidden_size"]]:
        assert batch_first * m + (1 - batch_first) * n >= 1
    @overload
    def forward(self, input: Float[Tensor, "n input_size"], hx: Optional[Float[Tensor, "(1+bidirectional)*num_layers hidden_size"]] = None) -> tuple[Float[Tensor, "n (1+bidirectional)*hidden_size"], Float[Tensor, "(1+bidirectional)*num_layers hidden_size"]]:
        assert n >= 1
    def flatten_parameters(self) -> None: ...

class LSTM(Module):
    input_size: int
    hidden_size: int
    num_layers: int
    def __init__(self, input_size: int, hidden_size: int, num_layers: int = 1, bias: bool = True, batch_first: int = 0, dropout: float = 0.0, bidirectional: int = 0, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert input_size >= 1 and hidden_size >= 1 and num_layers >= 1
    @overload
    def forward(self, input: Float[Tensor, "n m input_size"], hx: Optional[tuple[Float[Tensor, "(1+bidirectional)*num_layers batch_first*n+(1-batch_first)*m hidden_size"], Float[Tensor, "(1+bidirectional)*num_layers batch_first*n+(1-batch_first)*m hidden_size"]]] = None) -> tuple[Float[Tensor, "n m (1+bidirectional)*hidden_size"], tuple[Float[Tensor, "(1+bidirectional)*num_layers batch_first*n+(1-batch_first)*m hidden_size"], Float[Tensor, "(1+bidirectional)*num_layers batch_first*n+(1-batch_first)*m hidden_size"]]]:
        assert batch_first * m + (1 - batch_first) * n >= 1
    @overload
    def forward(self, input: Float[Tensor, "n input_size"], hx: Optional[tuple[Float[Tensor, "(1+bidirectional)*num_layers hidden_size"], Float[Tensor, "(1+bidirectional)*num_layers hidden_size"]]] = None) -> tuple[Float[Tensor, "n (1+bidirectional)*hidden_size"], tuple[Float[Tensor, "(1+bidirectional)*num_layers hidden_size"], Float[Tensor, "(1+bidirectional)*num_layers hidden_size"]]]:
        assert n >= 1
    def flatten_parameters(self) -> None: ...

# one step of them
class RNNCell(Module):
    input_size: int
    hidden_size: int
    def __init__(self, input_size: int, hidden_size: int, bias: bool = True, nonlinearity: Literal["tanh", "relu"] = "tanh", *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert input_size >= 0 and hidden_size >= 0
    @overload
    def forward(self, input: Float[Tensor, "b input_size"], hx: Optional[Float[Tensor, "b hidden_size"]] = None) -> Float[Tensor, "b hidden_size"]: ...
    @overload
    def forward(self, input: Float[Tensor, "input_size"], hx: Optional[Float[Tensor, "hidden_size"]] = None) -> Float[Tensor, "hidden_size"]: ...

class GRUCell(Module):
    input_size: int
    hidden_size: int
    def __init__(self, input_size: int, hidden_size: int, bias: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert input_size >= 0 and hidden_size >= 0
    @overload
    def forward(self, input: Float[Tensor, "b input_size"], hx: Optional[Float[Tensor, "b hidden_size"]] = None) -> Float[Tensor, "b hidden_size"]: ...
    @overload
    def forward(self, input: Float[Tensor, "input_size"], hx: Optional[Float[Tensor, "hidden_size"]] = None) -> Float[Tensor, "hidden_size"]: ...

class LSTMCell(Module):
    input_size: int
    hidden_size: int
    def __init__(self, input_size: int, hidden_size: int, bias: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert input_size >= 0 and hidden_size >= 0
    @overload
    def forward(self, input: Float[Tensor, "b input_size"], hx: Optional[tuple[Float[Tensor, "b hidden_size"], Float[Tensor, "b hidden_size"]]] = None) -> tuple[Float[Tensor, "b hidden_size"], Float[Tensor, "b hidden_size"]]: ...
    @overload
    def forward(self, input: Float[Tensor, "input_size"], hx: Optional[tuple[Float[Tensor, "hidden_size"], Float[Tensor, "hidden_size"]]] = None) -> tuple[Float[Tensor, "hidden_size"], Float[Tensor, "hidden_size"]]: ...

# with ceil_mode, a last window that starts in the image counts, though it ends
# outside. (the min is the window count for either mode.) ceil_mode is a bool,
# declared an int so that it's an instance dim, 0 or 1
class AvgPool2d(Module):
    def __init__(self, kernel_size: int, stride: int = kernel_size, padding: int = 0, ceil_mode: int = 0, count_include_pad: bool = True) -> None:
        assert kernel_size >= 1 and stride >= 1
        assert 0 <= padding and 2 * padding <= kernel_size
    @overload
    def forward(self, input: Shaped[Tensor, "b c h w"]) -> Shaped[Tensor, "b c min((h+2*padding-kernel_size+ceil_mode*(stride-1))//stride+1,(h+padding-1)//stride+1) min((w+2*padding-kernel_size+ceil_mode*(stride-1))//stride+1,(w+padding-1)//stride+1)"]:
        assert c >= 1 and h >= 1 and w >= 1
        assert kernel_size <= h + 2 * padding + ceil_mode * (stride - 1)
        assert kernel_size <= w + 2 * padding + ceil_mode * (stride - 1)
    @overload
    def forward(self, input: Shaped[Tensor, "c h w"]) -> Shaped[Tensor, "c min((h+2*padding-kernel_size+ceil_mode*(stride-1))//stride+1,(h+padding-1)//stride+1) min((w+2*padding-kernel_size+ceil_mode*(stride-1))//stride+1,(w+padding-1)//stride+1)"]:
        assert c >= 1 and h >= 1 and w >= 1
        assert kernel_size <= h + 2 * padding + ceil_mode * (stride - 1)
        assert kernel_size <= w + 2 * padding + ceil_mode * (stride - 1)

class ConvTranspose2d(Module):
    in_channels: int
    out_channels: int
    groups: int
    def __init__(self, in_channels: int, out_channels: int, kernel_size: int, stride: int = 1, padding: int = 0, output_padding: int = 0, groups: int = 1, bias: bool = True, *, device: Optional[device] = None, dtype: Optional[dtype] = None) -> None:
        assert in_channels >= 1 and out_channels >= 1 and kernel_size >= 1 and stride >= 1 and padding >= 0
        assert 0 <= output_padding and output_padding < stride and groups >= 1
        assert groups * (in_channels // groups) == in_channels
        assert groups * (out_channels // groups) == out_channels
    def forward(self, input: Float[Tensor, "b in_channels h w"]) -> Float[Tensor, "b out_channels (h-1)*stride-2*padding+kernel_size+output_padding (w-1)*stride-2*padding+kernel_size+output_padding"]:
        assert h >= 1 and w >= 1
        assert (h - 1) * stride - 2 * padding + kernel_size + output_padding >= 1
        assert (w - 1) * stride - 2 * padding + kernel_size + output_padding >= 1

class Upsample(Module):
    def __init__(self, *, scale_factor: int | float, mode: Literal["nearest", "bilinear", "bicubic"] = "nearest") -> None:
        assert scale_factor >= 1
    def forward(self, input: Shaped[Tensor, "b c h w"]) -> Shaped[Tensor, "b c h*scale_factor w*scale_factor"]:
        assert c >= 1 and h >= 1 and w >= 1

class AdaptiveAvgPool1d(Module):
    def __init__(self, output_size: int) -> None:
        assert output_size >= 0
    def forward(self, input: Float[Tensor, "b c l"]) -> Float[Tensor, "b c output_size"]:
        assert c >= 1 and l >= 1

class AdaptiveAvgPool2d(Module):
    def __init__(self, output_size: int | tuple[int, int]) -> None:
        assert output_size_h >= 0 and output_size_w >= 0
    @overload
    def forward(self, input: Float[Tensor, "b c h w"]) -> Float[Tensor, "b c output_size_h output_size_w"]:
        assert c >= 1 and h >= 1 and w >= 1
    @overload
    def forward(self, input: Float[Tensor, "c h w"]) -> Float[Tensor, "c output_size_h output_size_w"]:
        assert c >= 1 and h >= 1 and w >= 1

# reduced to a scalar. with reduction="none", call the function in F instead
class CrossEntropyLoss(Module):
    def __init__(self, ignore_index: int = -100, reduction: Literal["mean", "sum"] = "mean", label_smoothing: float = 0.0) -> None: ...
    @overload
    def forward(self, input: Shaped[Tensor, "c"], target: Shaped[Tensor, ""]) -> Shaped[Tensor, ""]:
        assert c >= 1
        assert target.max() < c
    @overload
    def forward(self, input: Shaped[Tensor, "n c *D"], target: Shaped[Tensor, "n *D"]) -> Shaped[Tensor, ""]:
        assert c >= 1
        assert target.max() < c

class NLLLoss(Module):
    def __init__(self, ignore_index: int = -100, reduction: Literal["mean", "sum"] = "mean") -> None: ...
    @overload
    def forward(self, input: Shaped[Tensor, "c"], target: Shaped[Tensor, ""]) -> Shaped[Tensor, ""]:
        assert c >= 1
        assert target.max() < c
    @overload
    def forward(self, input: Shaped[Tensor, "n c *D"], target: Shaped[Tensor, "n *D"]) -> Shaped[Tensor, ""]:
        assert c >= 1
        assert target.max() < c

class MSELoss(Module):
    def __init__(self, *, reduction: Literal["mean", "sum"] = "mean") -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"]) -> Shaped[Tensor, ""]: ...

class L1Loss(Module):
    def __init__(self, *, reduction: Literal["mean", "sum"] = "mean") -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"]) -> Shaped[Tensor, ""]: ...

class SmoothL1Loss(Module):
    def __init__(self, *, reduction: Literal["mean", "sum"] = "mean", beta: float = 1.0) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"]) -> Shaped[Tensor, ""]: ...

class HuberLoss(Module):
    def __init__(self, reduction: Literal["mean", "sum"] = "mean", delta: float = 1.0) -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"]) -> Shaped[Tensor, ""]: ...

class BCELoss(Module):
    def __init__(self, *, reduction: Literal["mean", "sum"] = "mean") -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"]) -> Shaped[Tensor, ""]: ...

class BCEWithLogitsLoss(Module):
    def __init__(self, *, reduction: Literal["mean", "sum"] = "mean") -> None: ...
    def forward(self, input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"]) -> Shaped[Tensor, ""]: ...
