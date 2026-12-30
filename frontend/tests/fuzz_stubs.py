"""Compare the stubs with torch and einops, on random calls with known shapes.

    uvx --python 3.12 --with torch --with numpy --with einops \\
        python -m tests.fuzz_stubs [SEED] [CALLS]

Each call runs in torch. If it works, a function that declares the shape it gave
should check, and one that declares another shape must not. If it raises, the
function must not check, unless a note says what's assumed. It prints the calls
that break a "must", and exits with 1 if there are any, and counts the calls
that should check but don't, by operation. unittest doesn't run it, since torch
is needed.
"""

import collections
import inspect
import math
import random
import re
import sys
import tempfile
import warnings
from pathlib import Path

import torch
import torch.nn as nn
import torch.nn.functional as F
from einops import rearrange, reduce, repeat

from shapecheck import batches, training
from shapecheck.cli import DEFAULT_STUBS, check_file, checker_path
from shapecheck.translate import load_stubs
from tests import test_calls

HEADER = """\
import math
import torch
import torch.nn as nn
import torch.nn.functional as F
from einops import rearrange, reduce, repeat
from jaxtyping import Float
from torch import Tensor
"""
SIZES = [0, 1, 1, 2, 2, 3, 4, 6]
pick = random.choice
Call = "tuple[list[list[int]], str]"  # the shapes of a, b, c and d, and the call


def shape(rank=None, least=0):
    return [pick(SIZES) for _ in range(random.randint(least, 4) if rank is None else rank)]


def broadcastable(s):
    """A shape that often broadcasts with s."""
    t = [d if random.random() < 0.6 else pick([1, d, pick(SIZES)]) for d in s]
    return t[random.randint(0, len(t)) :] if random.random() < 0.4 else t


def dim():
    return random.randint(-4, 4)


def one_array() -> Call:
    calls = """a.relu() | torch.exp(a) | a.T | a.mT | a.flatten() | a.sum() | a.mean() | a.any()
        | torch.zeros_like(a) | a.triu(1) | torch.tril(a) | a[None] | a[..., None] | a[0] | a[-1]
        | a[:, 1] | a[1:] | a[:, :-1] | a[..., -1] | a[::2] | a[:, [0, -1]] | a[..., 1:3]"""
    return [shape()], pick(calls.split("|")).strip()


def along_a_dim() -> Call:
    calls = """a.sum(D K) | a.mean(D K) | a.amax(D K) | a.argmax(D) | a.softmax(D) | a.cumsum(D)
        | torch.sort(a, D)[0] | a.unsqueeze(D) | torch.unsqueeze(a, D) | F.log_softmax(a, dim=D)
        | torch.argsort(a, dim=D) | a.flatten(D) | torch.flatten(a, D) | a.flatten(D, D)
        | a.transpose(D, D) | torch.topk(a, N, dim=D)[0] | torch.log_softmax(a, D)
        | a.split(N, D)[-1] | a.chunk(N, D)[-1] | torch.split(a, N, D)[0] | a.split([N, N], D)[1]"""
    call = pick(calls.split("|")).strip()
    call = call.replace(" K", pick(["", ", keepdim=True", ", keepdim=False"]))
    call = re.sub("D", lambda _: str(dim()), call)
    return [shape()], re.sub("N", lambda _: str(random.randint(0, 3)), call)


def permutation() -> Call:
    s = shape()
    dims = random.sample(range(len(s)), len(s))
    dims = [d - len(s) if random.random() < 0.3 else d for d in dims]
    if dims and random.random() < 0.15:
        dims[0] = dim()
    return [s], f"a.permute({', '.join(map(str, dims))})"


def two_arrays() -> Call:
    s = shape()
    calls = """a + b | a * b | b - a | a > b | torch.maximum(a, b) | torch.where(a > 0, a, b)
        | a.masked_fill(b > 0, 1.0) | a.add_(b) | a.copy_(b) | a / b | a.expand(b.shape)"""
    return [s, broadcastable(s)], pick(calls.split("|")).strip()


def product() -> Call:
    s, t = shape(least=1), shape(least=1)
    if random.random() < 0.6:
        t = broadcastable(s[:-2]) + [s[-1], pick(SIZES)]
    calls = "a @ b | torch.matmul(a, b) | torch.bmm(a, b) | F.linear(a, b.T) | torch.outer(a, b)"
    return [s, t], pick(calls.split("|")).strip()


def new_shape() -> Call:
    s = shape()
    t = random.sample(s, len(s))
    if len(t) >= 2 and random.random() < 0.6:
        t = [t[0] * t[1], *t[2:]]
    for size, chance in [(-1, 0.4), (random.randint(-1, 3), 0.2)]:
        if t and random.random() < chance:
            t[random.randrange(len(t))] = size
    f = pick(["a.reshape(T)", "a.view(T)", "torch.reshape(a, [T])", "a.expand(T)"])
    return [s], f.replace("T", ", ".join(map(str, t)))


def joined() -> Call:
    s, d = shape(), dim()
    t = list(s)
    if s and random.random() < 0.8:
        t[d % len(s)] = pick(SIZES)
    calls = """torch.cat([a, b], D) | torch.stack([a, b], D) | torch.cat([a, b, a], D)
        | torch.hstack([a, b]) | torch.vstack([a, b]) | torch.gather(a, D, (b * 0).long())"""
    return [s, t], pick(calls.split("|")).strip().replace("D", str(d))


def image() -> Call:
    k = random.randint(0, 4)
    if random.random() < 0.5:
        return [shape(random.randint(2, 5))], pick(["F.max_pool2d", "F.avg_pool2d"]) + f"(a, {k})"
    c = pick([1, 2, 4])
    x = [pick(SIZES), pick([c, c, c, 3]), pick([*SIZES, 7, 8]), pick([*SIZES, 7, 8])]
    stride, padding = random.randint(0, 3), random.randint(-1, 2)
    call = f"F.conv2d(a, b, stride={stride}, padding={padding})"
    return [x, [pick([0, 1, 2, 3]), c, k, pick([k, 1, 2])]], call


def pattern() -> Call:
    return [shape(random.randint(2, 4))], pick(
        [
            'rearrange(a, "a b c -> c (a b)")',
            'rearrange(a, "a (b k) c -> k a b c", k=2)',
            'rearrange(a, "... c -> c ...")',
            'rearrange(a, "a b c d -> (a b) (c d)")',
            'repeat(a, "a b c -> a k b c", k=3)',
            'reduce(a, "a b c -> a c", "mean")',
            'reduce(a, "a b c -> b", "max")',
            'reduce(a, "a (b k) c -> a b c", "max", k=2)',
            'torch.einsum("abc,abd->cd", a, a)',
            'torch.einsum("ab,cb->ac", a, a)',
            'torch.einsum("...a,...a->...", a, a)',
        ]
    )


def reduction() -> Call:
    calls = """a.max() | a.min() | a.max(D K)[0] | a.min(D K)[1] | torch.max(a, D K)[0]
        | a.std(D K) | a.var(D K) | a.prod(D K) | torch.std(a) | a.logsumexp(D K) | a.argmin(D)
        | a.any(D K) | a.all(D K)
        | a.squeeze(D) | a.flip(D) | torch.roll(a, 2, D) | a.repeat_interleave(N, dim=D)
        | torch.index_select(a, D, torch.zeros(0).long()) | a.cumprod(D) | a.sort(D)[0]
        | a.argsort(dim=D) | a.topk(N, D)[1] | F.normalize(a, dim=D) | F.glu(a, D)
        | torch.squeeze(a, D) | F.one_hot((a * 0).long(), N) | a.isnan() | F.leaky_relu(a, 0.2)"""
    call = pick(calls.split("|")).strip()
    call = call.replace(" K", pick(["", ", keepdim=True", ", keepdim=False"]))
    call = re.sub(r"\bD\b", lambda _: str(dim()), call)
    return [shape()], re.sub(r"\bN\b", lambda _: str(random.randint(0, 3)), call)


def grid() -> Call:
    n = pick([2, 2, 3])
    sizes = [[pick(SIZES)] for _ in range(n)]
    arrays = ", ".join("abc"[:n])
    order = pick(["", ', indexing="ij"', ', indexing="xy"'])
    call = f"torch.meshgrid({pick([arrays, f'[{arrays}]', f'({arrays})'])}{order})"
    return sizes, pick([f"{call}[{random.randint(0, 2)}]", f"torch.stack({call})"])


def rolled() -> Call:
    dims = tuple(dim() for _ in range(pick([1, 2, 2, 3])))
    shifts = tuple(random.randint(-3, 3) for _ in range(len(dims) + (random.random() < 0.1)))
    return [shape()], f"torch.roll(a, shifts={shifts}, dims={dims})"


def pairs_module() -> Call:
    """Conv2d and MaxPool2d with another size for the height and the width."""

    def some(low: int, high: int) -> str:
        i, j = random.randint(low, high), random.randint(low, high)
        return pick([str(i), f"({i}, {j})", f"({i}, {j})"])

    c, k = pick([1, 2, 4]), some(1, 3)
    s, p, d = some(1, 3), some(0, 1), some(1, 2)
    x = [pick(SIZES), pick([c, c, c, 3]), pick([*SIZES, 7, 8]), pick([*SIZES, 7, 8])]
    rest = f"{k}, stride={s}, padding={p}, dilation={d}"
    return [
        x
    ], f"nn.{pick([f'Conv2d({c}, 4, {rest})', f'MaxPool2d({rest})', f'MaxPool2d({k})'])}(a)"


def permuted6() -> Call:
    s = [random.randint(1, 3) for _ in range(pick([6, 6, 6, 5]))]
    dims = random.sample(range(6), 6)
    return [s], f"a.permute({', '.join(map(str, dims))})"


def several_dims() -> Call:
    dims = [dim() for _ in range(pick([1, 2, 2, 2, 3]))]
    if random.random() < 0.7:
        dims = [abs(d) if dims[0] >= 0 else -abs(d) for d in dims]
    dims = pick([str(tuple(dims)), str(dims)])
    calls = """a.mean(D K) | a.sum(dim=D K) | torch.mean(a, D K) | torch.sum(a, dim=D K)
        | a.norm(dim=D K) | a.norm(2, D) | torch.linalg.norm(a, dim=D K)
        | a.amax(D K) | a.std(D K) | a.var(dim=D K) | a.logsumexp(D K) | a.flip(D)
        | torch.flip(a, D) | a.flip(dims=D)"""
    call = pick(calls.split("|")).strip()
    call = call.replace(" K", pick(["", ", keepdim=True", ", keepdim=False"]))
    return [shape()], call.replace("D", dims)


def made_from() -> Call:
    s = shape(least=1)
    k = dim()
    t = list(s)
    if random.random() < 0.8:
        t[k % len(s)] = pick(SIZES)
    n, m, d = random.randint(0, 3), random.randint(0, 3), dim()
    calls = f"""a.new_zeros({n}, {m}) | a.new_ones(({n}, {m})) | a.new_full(({n},), 1.0)
        | a.new_empty(b.shape) | a.unfold({d}, {n}, {m}) | a.unfold({d}, {n}, 1)
        | a.scatter({k}, (b * 0).long(), b) | a.scatter({k}, (b * 0).long(), 1.0)
        | a.scatter_({k}, (b * 0).long(), b) | a.scatter_add({k}, (b * 0).long(), b)
        | torch.stack([a * i for i in range({n})], {d}) | torch.cat([a for _ in range({n})], {d})
        | torch.cat([a[i:] for i in range(2)], {d}) | torch.stack([a[i] for i in range({n})])"""
    return [s, t], pick(calls.split("|")).strip()


def repeated() -> Call:
    s = shape()
    n = max(len(s) + pick([-1, 0, 0, 0, 1]), 0)
    sizes = ", ".join(str(random.randint(0, 3)) for _ in range(n))
    return [s], pick([f"a.repeat({sizes})", f"torch.eye({pick(SIZES)}, {pick(SIZES)})"])


def padded() -> Call:
    s = shape()
    sizes = [random.randint(0, 3) for _ in range(pick([2, 2, 4, 4, 6]))]
    mode = pick(["", "", ", value=1.0", ', mode="constant"', ', mode="reflect"'])
    return [s], f"F.pad(a, {tuple(sizes)}{mode})"


def compared() -> Call:
    s = shape()
    name = pick(["mse_loss", "l1_loss", "smooth_l1_loss", "huber_loss"])
    name = pick([name, "binary_cross_entropy", "binary_cross_entropy_with_logits"])
    reduction = pick(["", ', reduction="none"', ', reduction="sum"'])
    return [s, pick([s, s, broadcastable(s)])], f"F.{name}(a, b{reduction})"


def image_module() -> Call:
    """A module's forward, through a class, since they're made in __init__."""
    k, s, p = random.randint(0, 4), random.randint(0, 3), random.randint(0, 2)
    c = pick([1, 2, 4])
    calls = f"""AvgPool2d({k}, {s}, {p}) | AvgPool2d({k}, {s}, {p}, ceil_mode=True)
        | AvgPool2d({k}, ceil_mode=True) | AvgPool2d({k}, {s}, {p}, True)
        | MaxPool2d({k}, {s}, {p}) | ConvTranspose2d({c}, {k}, {k}, {s}, {p})
        | ConvTranspose2d({c}, 4, {k}, {s}, {p}, output_padding={p}, groups={pick([1, 2])})
        | GroupNorm({pick([0, 1, 2, 3])}, {c}) | Upsample(scale_factor={s}) | BatchNorm2d({c})
        | Conv2d({c}, 4, {k}, {s}, {p}) | AdaptiveAvgPool2d(({s}, {p})) | Softmax({dim()})
        | BatchNorm1d({c}) | AdaptiveAvgPool1d({s}) | RMSNorm({c}) | LayerNorm({c})"""
    x = [pick(SIZES), pick([c, c, c, 3]), pick([*SIZES, 7, 8]), pick([*SIZES, 7, 8])]
    if random.random() < 0.3:
        x = x[: pick([2, 3])] if random.random() < 0.5 else x[1:]
    return [x], f"nn.{pick(calls.split('|')).strip()}(a)"


def resized() -> Call:
    size = pick([f"({pick(SIZES)}, {pick(SIZES)})", str(random.randint(0, 3))])
    calls = [
        f"F.interpolate(a, size={size})",
        f'F.interpolate(a, size={size}, mode="bilinear")',
        f"F.interpolate(a, scale_factor={random.randint(0, 3)})",
        f"F.adaptive_avg_pool2d(a, {size})",
    ]
    return [shape(pick([3, 4, 4, 4]))], pick(calls)


def numbers() -> Call:
    calls = """torch.arange(N, N) | torch.arange(N, N, N) | torch.zeros(N, N) | a[N:N] | a[:, N:N]
        | torch.zeros(N // M) | torch.zeros(N % M + 2) | a[N:N:N] | a[N] | a[..., N:]
        | torch.ones(max(N, N), min(N, 3)) | torch.zeros(int(N / M) + 3)
        | torch.zeros(math.ceil(N / M) + 3) | F.layer_norm(a, (N,))"""
    call = pick(calls.split("|")).strip()
    call = re.sub(r"\bN\b", lambda _: str(random.randint(-3, 6)), call)
    return [shape()], re.sub(r"\bM\b", lambda _: str(pick([-3, -2, -1, 1, 2, 3])), call)


def loss() -> Call:
    s = shape(least=1)
    return [s, s[:1] + s[2:]], "F.cross_entropy(a, (b * 0).long())"


def attention() -> Call:
    q = shape(3)
    k = [pick([q[0], q[0], 1]), pick(SIZES), q[2]]
    mask = broadcastable([q[0], q[1], k[1]])
    call = "F.scaled_dot_product_attention(a, b, c" + pick([")", ", d > 0)"])
    return [q, k, [*k[:2], pick(SIZES)], mask], call


def elementwise() -> Call:
    calls = """torch.atan2(a, b) | torch.fmod(a, b) | a.remainder(b) | a.lerp(b, 0.5) | a.mul(2)
        | torch.lerp(a, b, c) | torch.addcmul(a, b, c, value=2) | a.addcdiv(b, c) | torch.eq(a, 1)
        | a.logaddexp(b) | torch.logical_and(a, b) | a.clamp(b, c) | torch.clamp(a, max=b)
        | torch.pow(2.0, a) | a.pow(b) | torch.div(a, b) | torch.max(a, b) | a.min(b) | a.max(b)
        | a.nan_to_num(0.0) | torch.clip(a, 0, 1) | a.clamp_min(0) | a.new_tensor(1.0)
        | torch.floor_divide(a, 2) | torch.greater(a, b) | torch.div(a, b, rounding_mode="floor")
        | a.where(b > 0.5, c) | a.masked_scatter(b > 2, c)"""
    s = shape()
    return [s, broadcastable(s), broadcastable(s)], pick(calls.split("|")).strip()


def one_dim() -> Call:
    calls = """a.any(D K) | torch.all(a, D K) | a.amin(D K) | a.median(D K)[0] | a.cummax(D)[1]
        | torch.quantile(a, 0.5, D K) | a.mode(D K).values | a.kthvalue(N, D K)[0] | a.diff(dim=D)
        | a.count_nonzero(D) | a.narrow(D, N, N) | a.std(D K) | a.var(D, True) | a.max(D, True)[0]
        | torch.fft.fft(a, dim=D) | torch.fft.rfft(a, dim=D).abs() | torch.fft.irfft(a, dim=D)
        | torch.fft.fftshift(a, dim=D) | F.gumbel_softmax(a, dim=D) | F.cosine_similarity(a, a, D)
        | a.index_fill(D, torch.tensor([0]), 1.0) | a.sum(D K, dtype=torch.float64)
        | a.max(D)[1] | F.softmax(a, D, dtype=torch.float64) | a.median()
        | torch.count_nonzero(a)"""
    call = pick(calls.split("|")).strip()
    call = call.replace(" K", pick(["", ", keepdim=True", ", keepdim=False"]))
    call = re.sub(r"\bD\b", lambda _: str(dim()), call)
    return [shape()], re.sub(r"\bN\b", lambda _: str(random.randint(0, 3)), call)


def moved() -> Call:
    calls = """a.movedim(D, D) | a.unflatten(D, (N, N)) | a.unflatten(D, (-1, N)) | a.tile(N, N)
        | torch.tile(a, (N,)) | a.tile(N, N, N) | a.swapaxes(D, D) | a.broadcast_to(N, N, N)
        | torch.diag(a) | torch.diagonal(a) | a.diagonal(dim1=-2, dim2=-1) | torch.diag_embed(a)
        | a.t() | torch.trace(a) | a.movedim(D, D).reshape(-1) | a.tile(N)"""
    call = re.sub(r"\bD\b", lambda _: str(random.randint(-2, 2)), pick(calls.split("|")).strip())
    return [shape()], re.sub(r"\bN\b", lambda _: str(random.randint(0, 3)), call)


def into() -> Call:
    """Writing b into some places of a."""
    s, d = shape(least=1), dim()
    n = random.randint(0, 3)
    t = [n if k == d % len(s) else x for k, x in enumerate(s)]
    if random.random() < 0.3:
        t = broadcastable(t)
    at = f"torch.zeros({pick([n, n, n, 1])}, dtype=torch.long)"
    calls = f"""a.index_add({d}, {at}, b) | a.index_copy({d}, {at}, b)
        | a.scatter_reduce({d}, (b * 0).long(), b, reduce="sum") | a.scatter({d}, (b * 0).long(), b)
        | torch.take_along_dim(a, (b * 0).long(), {d})"""
    return [s, t], pick(calls.split("|")).strip()


def square() -> Call:
    n, m, batch = pick(SIZES), pick(SIZES), shape(random.randint(0, 2))
    a = [*batch, n, pick([n, n, n, m])]
    calls = """torch.linalg.pinv(a) | torch.linalg.det(a) | torch.linalg.qr(a)[0] | a.mm(b)
        | torch.linalg.qr(a)[1] | torch.linalg.svdvals(a) | torch.linalg.svd(a)[2] | a.mv(b)
        | torch.linalg.svd(a, full_matrices=False)[0] | torch.linalg.eigvalsh(a) | a[0].dot(b[0])
        | torch.linalg.solve(a + 9 * torch.eye(a.shape[-1]), b) | torch.cdist(a, b)
        | torch.baddbmm(c, a, b) | torch.linalg.inv(a + 9 * torch.eye(a.shape[-1]))"""
    b = [*batch, pick([a[-1], a[-1], m]), pick(SIZES)]
    if random.random() < 0.3:
        b = [*batch, pick(SIZES), a[-1]]
    return [a, b, [*batch, n, b[-1]]], pick(calls.split("|")).strip()


def image_more() -> Call:
    c, g = pick([1, 2, 4]), pick([1, 1, 2, 4])
    size = [*SIZES, 7, 8]
    x = [pick([0, 1, 2]), c, pick(size), pick(size)]

    def n(least=0):
        return random.randint(least, 3)

    calls = f"""F.conv2d(a, b, groups={g}, dilation=({n()}, {n(1)}), padding={n()})
        | F.conv1d(a[0], b[0], padding={n()}, stride={n()}, dilation={n(1)})
        | F.conv1d(a[:, 0], b[:, 0], groups={g}) | F.unfold(a, {n()}, padding={n()}, stride={n()})
        | F.unfold(a, ({n(1)}, {n(1)}), dilation={n(1)}) | F.pixel_unshuffle(a, {n()})
        | F.pixel_shuffle(a, {n()}) | F.group_norm(a, {n()})
        | F.pad(a, ({n()}, {n()}, {n()}, {n()}), mode="reflect")
        | F.pad(a, ({n()}, {n()}), mode="replicate") | F.pad(a[0], ({n()}, {n()}), mode="circular")
        | F.pad(a, ({n()}, {n()}, {n()}, {n()}), mode="circular") | F.pad(a, ({n()}, -{n()}))
        | F.pad(a, (-{n()}, {n()}, {n()}, -{n()})) | F.pad(a[0], ({n()}, {n()}), mode="reflect")
        | F.interpolate(a, size=({n()}, {n(1)}), mode="bilinear", align_corners=False)
        | F.interpolate(a, scale_factor={pick([0.5, 0.25])}, mode="{pick(["nearest", "bicubic"])}")
        | F.grid_sample(a, torch.zeros({x[0]}, {n()}, {n()}, 2), align_corners=False)"""
    w = [pick([0, 1, 2, 4]), pick([c // g, c // g, c, 1]), n(), n(1)]
    return [x, w], pick(calls.split("|")).strip()


NEW = [elementwise, one_dim, one_dim, moved, moved, into, square, image_more, image_more]
CALLS = NEW + [
    one_array, along_a_dim, along_a_dim, permutation, two_arrays, two_arrays, product, product,
    new_shape, new_shape, joined, image, pattern, numbers, numbers, loss, attention,
    reduction, reduction, reduction, repeated, padded, compared,
    image_module, image_module, resized, several_dims, made_from,
    grid, rolled, pairs_module, pairs_module, permuted6,
]  # fmt: skip


def annotation(s) -> str:
    return f'Float[Tensor, "{" ".join(map(str, s))}"]'


def function(name, params, returns, call) -> str:
    """A function that makes the call. A module's is a class named after it."""
    body = f"y = {call}" if returns is None else f"return {call}"
    if not call.startswith("nn."):
        return f"def {name}({params}) -> {returns}:\n    {body}\n"
    made = call[: -len("(a)")]
    return (
        f"class {name}(nn.Module):\n    def __init__(self):\n        super().__init__()\n"
        f"        self.f = {made}\n\n    def forward(self, {params}) -> {returns}:\n"
        f"        {body.replace(made, 'self.f')}\n"
    )


def main() -> int:
    seed, count = (int(x) for x in [*sys.argv[1:], "0", "400"][:2])
    random.seed(seed)
    modules = dict(
        torch=torch, nn=nn, F=F, math=math, rearrange=rearrange, reduce=reduce, repeat=repeat
    )
    source, expected = [HEADER], {}
    for i in range(count):
        shapes, call = pick(CALLS)()
        arrays = {n: torch.rand(s) for n, s in zip("abcd", shapes)}
        params = ", ".join(f"{n}: {annotation(s)}" for n, s in zip("abcd", shapes))
        try:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                given = list(eval(call.replace(")(a)", ").eval()(a)"), {**modules, **arrays}).shape)
        except Exception as e:
            if "index 0 is out of bounds" in str(e) or "* 0).long()" in call and 0 in shapes[0]:
                continue  # gather's index is one of values, not of shapes
            if "more than 1 value per channel" in str(e):
                continue  # a limitation: see docs/65-more-calls.md
            if ("index_copy" in call or "index_fill" in call) and 0 in shapes[0]:
                continue  # so is this one's
            source.append(function(f"raises{i}", params, None, call))
            expected[f"raises{i}"] = (shapes, call, str(e).splitlines()[0])
            continue
        declared = {f"right{i}": given}
        if given:
            j = random.randrange(len(given))
            declared[f"wrong{i}"] = [d + (k == j) for k, d in enumerate(given)]
        for name, s in declared.items():
            source.append(function(name, params, annotation(s), call))
            expected[name] = (shapes, call, f"gives {given}, and {s} is declared")
    with tempfile.TemporaryDirectory() as d:
        path = Path(d) / "calls.py"
        path.write_text("\n".join(source))
        report = check_file(path, load_stubs([DEFAULT_STUBS]), checker_path())
    parts = collections.Counter(n.split(".")[0] for n in report.passed)
    passed = {n for n in expected if parts[n] == (2 if expected[n][1].startswith("nn.") else 1)}
    checked = passed - {n for n in expected if f" {n} assumes " in str(report.notes)}
    bad = [n for n in expected if n in checked and not n.startswith("right")]
    for name in bad:
        shapes, call, why = expected[name]
        print(f"checks, but shouldn't: {call} for {shapes}: {why}")
    missed = collections.Counter(
        re.sub(r"-?\d+", "N", expected[n][1])
        for n in expected
        if n.startswith("right") and n not in passed
    )
    kinds = collections.Counter(re.sub(r"\d", "", n) for n in expected)
    print(f"seed {seed}: {dict(kinds)}, {len(bad)} wrongly checked")
    print("not checked, though right:", ", ".join(f"{c} ({n})" for c, n in missed.most_common()))
    return 1 if bad else 0


def optimizers() -> int:
    """Compare what's known of optimizers and schedulers with torch: how many
    have other arguments there."""
    wrong = 0
    known = {q: names for q, (_, names) in training.CONSTRUCTORS.items()}
    known.update((q, n) for q, n in batches.CONSTRUCTORS.items() if not q.endswith("random_split"))
    del known["torch.device"]  # its signature can't be read
    for q, names in known.items():
        module, _, name = q.rpartition(".")
        params = inspect.signature(getattr(eval(module), name).__init__).parameters
        there = [
            n + "*" * (p.kind == p.KEYWORD_ONLY) + "!" * (p.default is p.empty)
            for n, p in list(params.items())[1:]
        ]
        if there != names:
            wrong += 1
            print(f"{q} takes {there}, not {names}")
    print(f"{len(known)} optimizers and the like, {wrong} with other arguments")
    return wrong


def written_out() -> int:
    """How many of the calls in calls.txt don't give what it says."""
    names = dict(torch=torch, nn=nn, F=F, math=math)
    for name, annotation in test_calls.ARRAYS.items():
        r = torch.rand([int(d) for d in annotation.split('"')[1].split()])
        kinds = {"Float": r, "Int": (r * 4).long(), "Bool": r > 0.5}
        names[name] = kinds[annotation.split("[")[0]]
    wrong = 0
    for given, call in test_calls.calls():
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            try:
                got = " ".join(map(str, eval(call, dict(names)).shape))
            except Exception as e:
                got = f"error: {e}"
        if got != given:
            wrong += 1
            print(f"{call}: {got}, not {given}")
    print(f"{len(test_calls.calls())} calls written out, {wrong} wrong")
    return wrong


if __name__ == "__main__":
    sys.exit(main() or optimizers() > 0 or written_out() > 0)
