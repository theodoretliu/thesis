# Shapes of torch.nn.functional; see ../__init__.pyi for the stub syntax.

from typing import Literal, Optional, overload

from jaxtyping import Float, Shaped
from shapecheck.stubs import Shape
from torch import Tensor, dtype

def relu(input: Shaped[Tensor, "*A"], *, inplace: bool = False) -> Shaped[Tensor, "*A"]: ...
def gelu(input: Shaped[Tensor, "*A"], approximate: Literal["none", "tanh"] = "none") -> Shaped[Tensor, "*A"]: ...
def silu(input: Shaped[Tensor, "*A"], *, inplace: bool = False) -> Shaped[Tensor, "*A"]: ...
def softplus(input: Shaped[Tensor, "*A"], beta: float = 1.0, threshold: float = 20.0) -> Shaped[Tensor, "*A"]: ...
def sigmoid(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def tanh(input: Shaped[Tensor, "*A"]) -> Shaped[Tensor, "*A"]: ...
def softmax(input: Shaped[Tensor, "*A"], dim: int, dtype: Optional[dtype] = None) -> Shaped[Tensor, "*A"]:
    assert -max(rank(A), 1) <= dim and dim < max(rank(A), 1)
def log_softmax(input: Shaped[Tensor, "*A"], dim: int, dtype: Optional[dtype] = None) -> Shaped[Tensor, "*A"]:
    assert -max(rank(A), 1) <= dim and dim < max(rank(A), 1)
# normalized_shape is one dim, the last: torch allows several
def layer_norm(
    input: Float[Tensor, "*B n"],
    normalized_shape: Shape["n"],
    weight: Optional[Float[Tensor, "n"]] = None,
    bias: Optional[Float[Tensor, "n"]] = None,
    eps: float = 1e-5,
) -> Float[Tensor, "*B n"]: ...
def dropout(input: Shaped[Tensor, "*A"], p: float = 0.5, training: bool = True, inplace: bool = False) -> Shaped[Tensor, "*A"]: ...
def dropout2d(input: Shaped[Tensor, "b c *A"], p: float = 0.5, training: bool = True, inplace: bool = False) -> Shaped[Tensor, "b c *A"]: ...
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
def conv1d(
    input: Shaped[Tensor, "b c l"],
    weight: Shaped[Tensor, "o k w"],
    bias: Optional[Shaped[Tensor, "o"]] = None,
    stride: int = 1,
    padding: int = 0,
    dilation: int = 1,
    groups: int = 1,
) -> Shaped[Tensor, "b o (l+2*padding-dilation*(w-1)-1)//stride+1"]:
    assert o >= 1 and w >= 1 and l >= 1 and stride >= 1 and padding >= 0 and dilation >= 1
    assert c >= 1 and groups >= 1 and c == groups * k and groups * (o // groups) == o
    assert dilation * (w - 1) + 1 <= l + 2 * padding
def conv2d(
    input: Shaped[Tensor, "n c h w"],
    weight: Shaped[Tensor, "o k kh kw"],
    bias: Optional[Shaped[Tensor, "o"]] = None,
    stride: int | tuple[int, int] = 1,
    padding: int | tuple[int, int] = 0,
    dilation: int | tuple[int, int] = 1,
    groups: int = 1,
) -> Shaped[Tensor, "n o (h+2*padding_h-dilation_h*(kh-1)-1)//stride_h+1 (w+2*padding_w-dilation_w*(kw-1)-1)//stride_w+1"]:
    assert o >= 1 and kh >= 1 and kw >= 1 and stride_h >= 1 and stride_w >= 1
    assert padding_h >= 0 and padding_w >= 0 and dilation_h >= 1 and dilation_w >= 1
    assert h >= 1 and w >= 1
    assert c >= 1 and groups >= 1 and c == groups * k and groups * (o // groups) == o
    assert dilation_h * (kh - 1) + 1 <= h + 2 * padding_h
    assert dilation_w * (kw - 1) + 1 <= w + 2 * padding_w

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
def selu(input: Shaped[Tensor, "*A"], *, inplace: bool = False) -> Shaped[Tensor, "*A"]: ...
def celu(input: Shaped[Tensor, "*A"], alpha: float = 1.0) -> Shaped[Tensor, "*A"]: ...
def mish(input: Shaped[Tensor, "*A"], *, inplace: bool = False) -> Shaped[Tensor, "*A"]: ...
def hardswish(input: Shaped[Tensor, "*A"], *, inplace: bool = False) -> Shaped[Tensor, "*A"]: ...
def hardsigmoid(input: Shaped[Tensor, "*A"], *, inplace: bool = False) -> Shaped[Tensor, "*A"]: ...
def relu6(input: Shaped[Tensor, "*A"], *, inplace: bool = False) -> Shaped[Tensor, "*A"]: ...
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
@overload
def pad(input: Shaped[Tensor, "*A n"], pad: Shape["l r"], mode: Literal["reflect"]) -> Shaped[Tensor, "*A n+l+r"]:
    assert l < n and r < n
    assert 1 <= rank(A) and rank(A) <= 2 and A[-1] >= 1 and n >= 1 and l >= 0 and r >= 0
@overload
def pad(input: Shaped[Tensor, "*A m n"], pad: Shape["l r t b"], mode: Literal["reflect"]) -> Shaped[Tensor, "*A m+t+b n+l+r"]:
    assert l < n and r < n and t < m and b < m
    assert 1 <= rank(A) and rank(A) <= 2 and A[-1] >= 1 and m >= 1 and n >= 1 and l >= 0 and r >= 0 and t >= 0 and b >= 0
@overload
def pad(input: Shaped[Tensor, "*A n"], pad: Shape["l r"], mode: Literal["circular"]) -> Shaped[Tensor, "*A n+l+r"]:
    assert l <= n and r <= n
    assert 1 <= rank(A) and rank(A) <= 2 and n >= 1 and l >= 0 and r >= 0
@overload
def pad(input: Shaped[Tensor, "*A m n"], pad: Shape["l r t b"], mode: Literal["circular"]) -> Shaped[Tensor, "*A m+t+b n+l+r"]:
    assert l <= n and r <= n and t <= m and b <= m
    assert 1 <= rank(A) and rank(A) <= 2 and m >= 1 and n >= 1 and l >= 0 and r >= 0 and t >= 0 and b >= 0
@overload
def pad(input: Shaped[Tensor, "*A n"], pad: Shape["l r"], mode: Literal["replicate"]) -> Shaped[Tensor, "*A n+l+r"]:
    assert 1 <= rank(A) and rank(A) <= 2 and A[-1] >= 1 and n >= 1 and l >= 0 and r >= 0
@overload
def pad(input: Shaped[Tensor, "*A m n"], pad: Shape["l r t b"], mode: Literal["replicate"]) -> Shaped[Tensor, "*A m+t+b n+l+r"]:
    assert 1 <= rank(A) and rank(A) <= 2 and A[-1] >= 1 and m >= 1 and n >= 1 and l >= 0 and r >= 0 and t >= 0 and b >= 0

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
def interpolate(input: Shaped[Tensor, "b c h w"], size: int | tuple[int, int], *, mode: Literal["nearest", "nearest-exact", "area"] = "nearest") -> Shaped[Tensor, "b c size_h size_w"]:
    assert b >= 0 and c >= 1 and h >= 1 and w >= 1 and size_h >= 1 and size_w >= 1
@overload
def interpolate(input: Shaped[Tensor, "b c h w"], size: int | tuple[int, int], *, mode: Literal["bilinear", "bicubic"], align_corners: Optional[bool] = None, antialias: bool = False) -> Shaped[Tensor, "b c size_h size_w"]:
    assert b >= 0 and c >= 1 and h >= 1 and w >= 1 and size_h >= 1 and size_w >= 1
@overload
def interpolate(input: Shaped[Tensor, "b c h w"], *, scale_factor: int | float, mode: Literal["nearest", "nearest-exact", "area"] = "nearest") -> Shaped[Tensor, "b c h*scale_factor w*scale_factor"]:
    assert c >= 1 and h >= 1 and w >= 1 and scale_factor >= 1
@overload
def interpolate(input: Shaped[Tensor, "b c h w"], *, scale_factor: int | float, mode: Literal["bilinear", "bicubic"], align_corners: Optional[bool] = None, antialias: bool = False) -> Shaped[Tensor, "b c h*scale_factor w*scale_factor"]:
    assert c >= 1 and h >= 1 and w >= 1 and scale_factor >= 1
@overload
def interpolate(input: Shaped[Tensor, "b c l"], size: int, *, mode: Literal["linear"], align_corners: Optional[bool] = None) -> Shaped[Tensor, "b c size"]:
    assert b >= 0 and c >= 1 and l >= 1 and size >= 1
@overload
def interpolate(input: Shaped[Tensor, "b c l"], *, scale_factor: int | float, mode: Literal["linear"], align_corners: Optional[bool] = None) -> Shaped[Tensor, "b c l*scale_factor"]:
    assert c >= 1 and l >= 1 and scale_factor >= 1
@overload
def adaptive_avg_pool2d(input: Shaped[Tensor, "b c h w"], output_size: int | tuple[int, int]) -> Shaped[Tensor, "b c output_size_h output_size_w"]:
    assert c >= 1 and h >= 1 and w >= 1 and output_size_h >= 0 and output_size_w >= 0
@overload
def adaptive_avg_pool2d(input: Shaped[Tensor, "c h w"], output_size: int | tuple[int, int]) -> Shaped[Tensor, "c output_size_h output_size_w"]:
    assert c >= 1 and h >= 1 and w >= 1 and output_size_h >= 0 and output_size_w >= 0

# ---- more ----

def grid_sample(input: Shaped[Tensor, "n c h w"], grid: Shaped[Tensor, "n oh ow 2"], mode: Literal["bilinear", "nearest", "bicubic"] = "bilinear", padding_mode: Literal["zeros", "border", "reflection"] = "zeros", align_corners: Optional[bool] = None) -> Shaped[Tensor, "n c oh ow"]:
    assert h >= 1 and w >= 1
def cosine_similarity(x1: Shaped[Tensor, "*A"], x2: Shaped[Tensor, "*A"], dim: int = 1, eps: float = 1e-8) -> Shaped[Tensor, "*drop(A,dim)"]: ...
def pairwise_distance(x1: Shaped[Tensor, "*A n"], x2: Shaped[Tensor, "*A n"], p: float = 2.0) -> Shaped[Tensor, "*A"]: ...
def gumbel_softmax(logits: Shaped[Tensor, "*A"], tau: float = 1, hard: bool = False, eps: float = 1e-10, dim: int = -1) -> Shaped[Tensor, "*A"]:
    assert -max(rank(A), 1) <= dim and dim < max(rank(A), 1)
# each block of the image as a column
def unfold(input: Shaped[Tensor, "n c h w"], kernel_size: int | tuple[int, int], dilation: int | tuple[int, int] = 1, padding: int | tuple[int, int] = 0, stride: int | tuple[int, int] = 1) -> Shaped[Tensor, "n c*kernel_size_h*kernel_size_w ((h+2*padding_h-dilation_h*(kernel_size_h-1)-1)//stride_h+1)*((w+2*padding_w-dilation_w*(kernel_size_w-1)-1)//stride_w+1)"]:
    assert c >= 1 and h >= 1 and w >= 1 and kernel_size_h >= 1 and kernel_size_w >= 1
    assert stride_h >= 1 and stride_w >= 1 and dilation_h >= 1 and dilation_w >= 1
    assert padding_h >= 0 and padding_w >= 0
    assert dilation_h * (kernel_size_h - 1) + 1 <= h + 2 * padding_h
    assert dilation_w * (kernel_size_w - 1) + 1 <= w + 2 * padding_w
def pixel_shuffle(input: Shaped[Tensor, "*A c h w"], upscale_factor: int) -> Shaped[Tensor, "*A c//(upscale_factor*upscale_factor) h*upscale_factor w*upscale_factor"]:
    assert upscale_factor >= 1
    assert upscale_factor * upscale_factor * (c // (upscale_factor * upscale_factor)) == c
def pixel_unshuffle(input: Shaped[Tensor, "*A c h w"], downscale_factor: int) -> Shaped[Tensor, "*A c*downscale_factor*downscale_factor h//downscale_factor w//downscale_factor"]:
    assert downscale_factor >= 1
    assert downscale_factor * (h // downscale_factor) == h and downscale_factor * (w // downscale_factor) == w
def group_norm(input: Shaped[Tensor, "n c *D"], num_groups: int, weight: Optional[Shaped[Tensor, "c"]] = None, bias: Optional[Shaped[Tensor, "c"]] = None, eps: float = 1e-5) -> Shaped[Tensor, "n c *D"]:
    assert prod(D) >= 1 and n >= 1 and c >= 1
    assert num_groups >= 1 and num_groups * (c // num_groups) == c
def rms_norm(input: Shaped[Tensor, "*B n"], normalized_shape: Shape["n"], weight: Optional[Shaped[Tensor, "n"]] = None, eps: Optional[float] = None) -> Shaped[Tensor, "*B n"]: ...
@overload
def kl_div(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["mean", "sum", "batchmean"] = "mean", log_target: bool = False) -> Shaped[Tensor, ""]: ...
@overload
def kl_div(input: Shaped[Tensor, "*A"], target: Shaped[Tensor, "*A"], *, reduction: Literal["none"], log_target: bool = False) -> Shaped[Tensor, "*A"]: ...
def hardtanh(input: Shaped[Tensor, "*A"], *, inplace: bool = False) -> Shaped[Tensor, "*A"]: ...
