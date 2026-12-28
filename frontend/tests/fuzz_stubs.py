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
import math
import random
import re
import sys
import tempfile
from pathlib import Path

import torch
import torch.nn.functional as F
from einops import rearrange, reduce, repeat

from shapecheck.cli import DEFAULT_STUBS, check_file, checker_path
from shapecheck.translate import load_stubs

HEADER = """\
import math
import torch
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


CALLS = [
    one_array, along_a_dim, along_a_dim, permutation, two_arrays, two_arrays, product, product,
    new_shape, new_shape, joined, image, pattern, numbers, numbers, loss, attention,
]  # fmt: skip


def annotation(s) -> str:
    return f'Float[Tensor, "{" ".join(map(str, s))}"]'


def main() -> int:
    seed, count = (int(x) for x in [*sys.argv[1:], "0", "400"][:2])
    random.seed(seed)
    modules = dict(torch=torch, F=F, math=math, rearrange=rearrange, reduce=reduce, repeat=repeat)
    source, expected = [HEADER], {}
    for i in range(count):
        shapes, call = pick(CALLS)()
        arrays = {n: torch.rand(s) for n, s in zip("abcd", shapes)}
        params = ", ".join(f"{n}: {annotation(s)}" for n, s in zip("abcd", shapes))
        try:
            given = list(eval(call, {**modules, **arrays}).shape)
        except Exception as e:
            if "index 0 is out of bounds" in str(e):
                continue  # gather's index is one of values, not of shapes
            source.append(f"def raises{i}({params}) -> None:\n    y = {call}\n")
            expected[f"raises{i}"] = (shapes, call, str(e).splitlines()[0])
            continue
        declared = {f"right{i}": given}
        if given:
            j = random.randrange(len(given))
            declared[f"wrong{i}"] = [d + (k == j) for k, d in enumerate(given)]
        for name, s in declared.items():
            source.append(f"def {name}({params}) -> {annotation(s)}:\n    return {call}\n")
            expected[name] = (shapes, call, f"gives {given}, and {s} is declared")
    with tempfile.TemporaryDirectory() as d:
        path = Path(d) / "calls.py"
        path.write_text("\n".join(source))
        report = check_file(path, load_stubs([DEFAULT_STUBS]), checker_path())
    checked = set(report.passed) - {n for n in expected if f" {n} assumes " in str(report.notes)}
    bad = [n for n in expected if n in checked and not n.startswith("right")]
    for name in bad:
        shapes, call, why = expected[name]
        print(f"checks, but shouldn't: {call} for {shapes}: {why}")
    missed = collections.Counter(
        re.sub(r"-?\d+", "N", expected[n][1])
        for n in expected
        if n.startswith("right") and n not in report.passed
    )
    kinds = collections.Counter(re.sub(r"\d", "", n) for n in expected)
    print(f"seed {seed}: {dict(kinds)}, {len(bad)} wrongly checked")
    print("not checked, though right:", ", ".join(f"{c} ({n})" for c, n in missed.most_common()))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
