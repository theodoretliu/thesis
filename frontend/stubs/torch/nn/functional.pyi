# Shapes of torch.nn.functional; see ../__init__.pyi for the stub syntax.

from typing import Literal, Optional, overload

from jaxtyping import Float, Shaped
from shapecheck.stubs import Shape
from torch import Tensor

def relu(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def gelu(input: Shaped[Tensor, "*A"], approximate: Literal["none", "tanh"] = "none") -> Shaped[Tensor, "*A"]: ...
def silu(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def softplus(input: Shaped[Tensor, "*A"], beta: float = 1.0, threshold: float = 20.0) -> Shaped[Tensor, "*A"]: ...
def sigmoid(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def tanh(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def softmax(input: Shaped[Tensor, "*A"], dim: int) -> Shaped[Tensor, "*A"]:
    assert -max(rank(A), 1) <= dim and dim < max(rank(A), 1)
def log_softmax(input: Shaped[Tensor, "*A"], dim: int) -> Shaped[Tensor, "*A"]:
    assert -max(rank(A), 1) <= dim and dim < max(rank(A), 1)
# normalized_shape is one dim, the last: torch allows several
def layer_norm(
    input: Float[Tensor, "*B n"],
    normalized_shape: Shape["n"],
    weight: Optional[Float[Tensor, "n"]] = None,
    bias: Optional[Float[Tensor, "n"]] = None,
    eps: float = 1e-5,
) -> Float[Tensor, "*B n"]: ...
def dropout(input: Shaped[Tensor, "*A"], p: float = 0.5, training: bool = True) -> Shaped[Tensor, "*A"]: ...
# softmax(q @ k.mT / sqrt(e) + mask) @ v, where the mask broadcasts to the
# scores. torch also broadcasts the batch dims of q, k and v, which are equal here
def scaled_dot_product_attention(
    query: Float[Tensor, "*B l e"],
    key: Float[Tensor, "*B s e"],
    value: Float[Tensor, "*B s ev"],
    attn_mask: Optional[Shaped[Tensor, "*#B #l #s"]] = None,
    dropout_p: float = 0.0,
    is_causal: bool = False,
) -> Float[Tensor, "*B l ev"]: ...

# weight is [out_features, in_features]
@overload
def linear(input: Shaped[Tensor, "*A k"], weight: Shaped[Tensor, "p k"]) -> Shaped[Tensor, "*A p"]: ...
@overload
def linear(input: Shaped[Tensor, "*A k"], weight: Shaped[Tensor, "p k"], bias: Shaped[Tensor, "p"]) -> Shaped[Tensor, "*A p"]: ...

# the kernel must fit in the padded image; stride must be positive
@overload
def conv2d(
    input: Shaped[Tensor, "n c h w"],
    weight: Shaped[Tensor, "o c kh kw"],
    *,
    stride: int = 1,
    padding: int = 0,
) -> Shaped[Tensor, "n o (h+2*padding-kh)//stride+1 (w+2*padding-kw)//stride+1"]:
    assert o >= 1 and kh >= 1 and kw >= 1 and stride >= 1 and padding >= 0
    assert h >= 1 and w >= 1
    assert kh <= h + 2 * padding and kw <= w + 2 * padding
@overload
def conv2d(
    input: Shaped[Tensor, "n c h w"],
    weight: Shaped[Tensor, "o c kh kw"],
    bias: Shaped[Tensor, "o"],
    stride: int = 1,
    padding: int = 0,
) -> Shaped[Tensor, "n o (h+2*padding-kh)//stride+1 (w+2*padding-kw)//stride+1"]:
    assert o >= 1 and kh >= 1 and kw >= 1 and stride >= 1 and padding >= 0
    assert h >= 1 and w >= 1
    assert kh <= h + 2 * padding and kw <= w + 2 * padding

# class indices as targets. keyword-only, so an unstubbed positional argument is
# rejected
@overload
def cross_entropy(input: Shaped[Tensor, "c"], target: Shaped[Tensor, ""], weight: Optional[Shaped[Tensor, "c"]] = None, *, ignore_index: int = -100, reduction: Literal["mean", "sum", "none"] = "mean", label_smoothing: float = 0.0) -> Shaped[Tensor, ""]:
    assert c >= 1
    assert target.max() < c
@overload
def cross_entropy(input: Shaped[Tensor, "n c *D"], target: Shaped[Tensor, "n *D"], weight: Optional[Shaped[Tensor, "c"]] = None, *, ignore_index: int = -100, reduction: Literal["mean", "sum"] = "mean", label_smoothing: float = 0.0) -> Shaped[Tensor, ""]:
    assert c >= 1
    assert target.max() < c
@overload
def cross_entropy(input: Shaped[Tensor, "n c *D"], target: Shaped[Tensor, "n *D"], weight: Optional[Shaped[Tensor, "c"]] = None, *, ignore_index: int = -100, reduction: Literal["none"], label_smoothing: float = 0.0) -> Shaped[Tensor, "n *D"]:
    assert c >= 1
    assert target.max() < c
@overload
def nll_loss(input: Shaped[Tensor, "c"], target: Shaped[Tensor, ""], weight: Optional[Shaped[Tensor, "c"]] = None, *, ignore_index: int = -100, reduction: Literal["mean", "sum", "none"] = "mean") -> Shaped[Tensor, ""]:
    assert c >= 1
    assert target.max() < c
@overload
def nll_loss(input: Shaped[Tensor, "n c *D"], target: Shaped[Tensor, "n *D"], weight: Optional[Shaped[Tensor, "c"]] = None, *, ignore_index: int = -100, reduction: Literal["mean", "sum"] = "mean") -> Shaped[Tensor, ""]:
    assert c >= 1
    assert target.max() < c
@overload
def nll_loss(input: Shaped[Tensor, "n c *D"], target: Shaped[Tensor, "n *D"], weight: Optional[Shaped[Tensor, "c"]] = None, *, ignore_index: int = -100, reduction: Literal["none"]) -> Shaped[Tensor, "n *D"]:
    assert c >= 1
    assert target.max() < c

# stride defaults to the kernel size. a batch may be empty, but nothing else
@overload
def max_pool2d(input: Shaped[Tensor, "c h w"], kernel_size: int, stride: int = kernel_size, padding: int = 0) -> Shaped[Tensor, "c (h+2*padding-kernel_size)//stride+1 (w+2*padding-kernel_size)//stride+1"]:
    assert c >= 1 and h >= 1 and w >= 1 and kernel_size >= 1 and stride >= 1
    assert 0 <= padding and 2 * padding <= kernel_size
    assert kernel_size <= h + 2 * padding and kernel_size <= w + 2 * padding
@overload
def max_pool2d(input: Shaped[Tensor, "n c h w"], kernel_size: int, stride: int = kernel_size, padding: int = 0) -> Shaped[Tensor, "n c (h+2*padding-kernel_size)//stride+1 (w+2*padding-kernel_size)//stride+1"]:
    assert c >= 1 and h >= 1 and w >= 1 and kernel_size >= 1 and stride >= 1
    assert 0 <= padding and 2 * padding <= kernel_size
    assert kernel_size <= h + 2 * padding and kernel_size <= w + 2 * padding
@overload
def avg_pool2d(input: Shaped[Tensor, "c h w"], kernel_size: int, stride: int = kernel_size, padding: int = 0) -> Shaped[Tensor, "c (h+2*padding-kernel_size)//stride+1 (w+2*padding-kernel_size)//stride+1"]:
    assert c >= 1 and h >= 1 and w >= 1 and kernel_size >= 1 and stride >= 1
    assert 0 <= padding and 2 * padding <= kernel_size
    assert kernel_size <= h + 2 * padding and kernel_size <= w + 2 * padding
@overload
def avg_pool2d(input: Shaped[Tensor, "n c h w"], kernel_size: int, stride: int = kernel_size, padding: int = 0) -> Shaped[Tensor, "n c (h+2*padding-kernel_size)//stride+1 (w+2*padding-kernel_size)//stride+1"]:
    assert c >= 1 and h >= 1 and w >= 1 and kernel_size >= 1 and stride >= 1
    assert 0 <= padding and 2 * padding <= kernel_size
    assert kernel_size <= h + 2 * padding and kernel_size <= w + 2 * padding

def elu(input: Shaped[Tensor, "*A"], alpha: float = 1.0) -> Shaped[Tensor, "*A"]: ...
def selu(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def celu(input: Shaped[Tensor, "*A"], alpha: float = 1.0) -> Shaped[Tensor, "*A"]: ...
def mish(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def hardswish(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def hardsigmoid(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def relu6(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def logsigmoid(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def leaky_relu(input: Shaped[Tensor, "*A"], negative_slope: float = 0.01) -> Shaped[Tensor, "*A"]: ...
def softsign(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def tanhshrink(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def normalize(input: Shaped[Tensor, "*A"], p: float = 2.0, dim: int = 1, eps: float = 1e-12) -> Shaped[Tensor, "*A"]:
    assert -max(rank(A), 1) <= dim and dim < max(rank(A), 1)
# halves dim
def glu(input: Shaped[Tensor, "*A"], dim: int = -1) -> Shaped[Tensor, "*setat(A,dim,A[dim]//2)"]:
    assert rank(A) >= 1 and 2 * (A[dim] // 2) == A[dim]
def one_hot(tensor: Shaped[Tensor, "*A"], num_classes: int) -> Shaped[Tensor, "*A num_classes"]:
    assert num_classes >= 1
    assert tensor.max() < num_classes
def embedding(input: Shaped[Tensor, "*A"], weight: Shaped[Tensor, "n d"]) -> Shaped[Tensor, "*A d"]:
    assert input.max() < n

# the last dims first: left and right, then top and bottom. torch crops for a
# negative one, which isn't stubbed. the modes that copy entries need enough
@overload
def pad(input: Shaped[Tensor, "*A n"], pad: Shape["l r"], mode: Literal["constant"] = "constant", value: float = 0.0) -> Shaped[Tensor, "*A n+l+r"]: ...
@overload
def pad(input: Shaped[Tensor, "*A m n"], pad: Shape["l r t b"], mode: Literal["constant"] = "constant", value: float = 0.0) -> Shaped[Tensor, "*A m+t+b n+l+r"]: ...
@overload
def pad(input: Shaped[Tensor, "*A k m n"], pad: Shape["l r t b f e"], mode: Literal["constant"] = "constant", value: float = 0.0) -> Shaped[Tensor, "*A k+f+e m+t+b n+l+r"]: ...

# torch broadcasts the two, with a warning, which isn't stubbed
@overload
def mse_loss(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["mean", "sum"] = "mean") -> Shaped[Tensor, ""]: ...
@overload
def mse_loss(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["none"]) -> Shaped[Tensor, "*A"]: ...
@overload
def l1_loss(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["mean", "sum"] = "mean") -> Shaped[Tensor, ""]: ...
@overload
def l1_loss(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["none"]) -> Shaped[Tensor, "*A"]: ...
@overload
def smooth_l1_loss(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["mean", "sum"] = "mean") -> Shaped[Tensor, ""]: ...
@overload
def smooth_l1_loss(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["none"]) -> Shaped[Tensor, "*A"]: ...
@overload
def huber_loss(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["mean", "sum"] = "mean") -> Shaped[Tensor, ""]: ...
@overload
def huber_loss(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["none"]) -> Shaped[Tensor, "*A"]: ...
@overload
def binary_cross_entropy(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["mean", "sum"] = "mean") -> Shaped[Tensor, ""]: ...
@overload
def binary_cross_entropy(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["none"]) -> Shaped[Tensor, "*A"]: ...
@overload
def binary_cross_entropy_with_logits(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["mean", "sum"] = "mean") -> Shaped[Tensor, ""]: ...
@overload
def binary_cross_entropy_with_logits(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["none"]) -> Shaped[Tensor, "*A"]: ...

# to a size, or a whole number of times larger
@overload
def interpolate(input: Shaped[Tensor, "b c h w"], size: int | tuple[int, int], *, mode: Literal["nearest", "nearest-exact", "bilinear", "bicubic", "area"] = "nearest") -> Shaped[Tensor, "b c size_h size_w"]:
    assert b >= 0 and c >= 1 and h >= 1 and w >= 1 and size_h >= 1 and size_w >= 1
@overload
def interpolate(input: Shaped[Tensor, "b c h w"], *, scale_factor: int | float, mode: Literal["nearest", "nearest-exact", "bilinear", "bicubic", "area"] = "nearest") -> Shaped[Tensor, "b c h*scale_factor w*scale_factor"]:
    assert c >= 1 and h >= 1 and w >= 1 and scale_factor >= 1
@overload
def interpolate(input: Shaped[Tensor, "b c l"], size: int, *, mode: Literal["linear"]) -> Shaped[Tensor, "b c size"]:
    assert b >= 0 and c >= 1 and l >= 1 and size >= 1
@overload
def interpolate(input: Shaped[Tensor, "b c l"], *, scale_factor: int | float, mode: Literal["linear"]) -> Shaped[Tensor, "b c l*scale_factor"]:
    assert c >= 1 and l >= 1 and scale_factor >= 1
@overload
def adaptive_avg_pool2d(input: Shaped[Tensor, "b c h w"], output_size: int | tuple[int, int]) -> Shaped[Tensor, "b c output_size_h output_size_w"]:
    assert c >= 1 and h >= 1 and w >= 1 and output_size_h >= 0 and output_size_w >= 0
@overload
def adaptive_avg_pool2d(input: Shaped[Tensor, "c h w"], output_size: int | tuple[int, int]) -> Shaped[Tensor, "c output_size_h output_size_w"]:
    assert c >= 1 and h >= 1 and w >= 1 and output_size_h >= 0 and output_size_w >= 0
