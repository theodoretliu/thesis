"""Compares x[...] with torch's, for random indices, and what dtypes.py says of
arrays with their dtypes. Not a test, as it needs torch:

    python tests/fuzz_index.py [SEED] [COUNT]

Run it with a Python that has torch. Each index is used in a function whose return
type is the shape that torch gives, which should check, and in one with a wrong
shape, which must not. An index that torch rejects must not check either."""

import ast
import random
import re
import sys
import tempfile
from pathlib import Path

import torch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from shapecheck import dtypes  # noqa: E402
from shapecheck.cli import DEFAULT_STUBS, check_file, checker_path  # noqa: E402
from shapecheck.translate import Translator, load_stubs  # noqa: E402

STUBS = load_stubs([DEFAULT_STUBS])

SIZES = {"a": 29, "b": 31, "c": 37, "e": 41, "p": 11, "q": 13, "k": 19}
NAMES = {v: k for k, v in SIZES.items()}
HEADER = "import torch\nfrom jaxtyping import Bool, Float, Int\nfrom torch import Tensor\n"


def item(r, params, dims):
    """The source of a random item, which takes the first of dims, and how many it takes."""
    n = r.random()
    if n < 0.25:
        return ":", 1
    if n < 0.37:
        return r.choice(["0", "-1"]), 1
    if n < 0.45:
        return "None", 0
    if n < 0.53:
        return r.choice(["[0]", "[0, -1]"]), 1
    name = f"i{len(params)}"
    if n < 0.65 and dims:
        taken = dims[: r.choice([1, 1, 2])]
        if r.random() < 0.1:
            taken = taken[::-1]
        params[name] = ("Bool", taken)
        return name, len(taken)
    params[name] = ("Int", r.choice([[], ["p"], ["p"], ["1"], ["q", "p"], ["q", "1"], ["1", "p"]]))
    return name, 1


def index(r):
    dims = ["a", "b", "c", "e"][: r.randint(1, 4)]
    params = {}
    items, left, rest = [], list(dims), False
    for _ in range(r.randint(1, 5)):
        if not rest and r.random() < 0.12:
            items.append("...")
            rest = True
            left = left[r.randint(0, len(left)) :]
            continue
        text, n = item(r, params, left)
        items.append(text)
        left = left[n:]
    return dims, params, ", ".join(items)


def run(dims, params, items):
    """The shape that torch gives, by name, or None if it rejects the index."""
    size = lambda d: SIZES.get(d) or int(d)  # noqa: E731
    values = {"x": torch.zeros([size(d) for d in dims], dtype=torch.int8)}
    for name, (kind, shape) in params.items():
        shape = [size(d) for d in shape]
        if kind == "Int":
            values[name] = torch.zeros(shape, dtype=torch.long)
        else:
            m = torch.zeros(shape, dtype=torch.bool)
            m.view(-1)[: SIZES["k"]] = True
            values[name] = m
    try:
        y = eval(f"x[{items}]", {}, values)
    except (IndexError, RuntimeError):
        return None
    return [NAMES.get(n, str(n)) for n in y.shape]


def function(name, dims, params, items, shape):
    given = [f'x: Float[Tensor, "{" ".join(dims)}"]']
    given += [f'{n}: {kind}[Tensor, "{" ".join(s)}"]' for n, (kind, s) in params.items()]
    ret = " ".join(shape)
    return f'def {name}({", ".join(given)}) -> Float[Tensor, "{ret}"]:\n    return x[{items}]\n'


def indices(seed, count):
    r = random.Random(seed)
    source, want, shown = [HEADER], {}, {}
    for n in range(count):
        dims, params, items = index(r)
        shape = run(dims, params, items)
        cases = {f"f{n}": shape, f"g{n}": wrong(r, shape or dims)}
        for name, s in cases.items():
            # a wrong shape may be right by the name of an unknown size
            f = function(name, dims, params, items, s if s is not None else dims)
            source.append(f)
            want[name] = shape is not None and name[0] == "f"
            shown[name] = f
    with tempfile.TemporaryDirectory() as d:
        path = Path(d, "fuzz.py")
        path.write_text("\n".join(source))
        report = check_file(path, STUBS, checker_path())
    assert report.checked == len(want), (report.checked, len(want))
    failed = {re.search(r"in ([fg]\d+)\b", e)[1]: e for e in report.errors}
    counts = {"right": 0, "wrongly accepted": 0, "wrongly rejected": 0}
    for name, ok in want.items():
        got = name not in failed
        kind = "right" if got == ok else "wrongly accepted" if got else "wrongly rejected"
        counts[kind] += 1
        if kind != "right":
            print(f"{kind}:\n{shown[name]}{failed.get(name, '')}\n")
    accepts = sum(want.values())
    print(f"seed {seed}: {counts}, of which torch accepts {accepts}")
    return counts["wrongly accepted"]


def wrong(r, shape):
    """Another shape: with a dim more, or two swapped."""
    pairs = [(i, j) for i in range(len(shape)) for j in range(i) if shape[i] != shape[j]]
    if not pairs or r.random() < 0.2:
        return [*shape, "7"]
    i, j = r.choice(pairs)
    out = list(shape)
    out[i], out[j] = out[j], out[i]
    return out


# expressions of the arrays f (floats), i and j (ints), m (bools) and n (a number)
EXPRESSIONS = """
i + 1 ; i + n ; 1 - i ; i * j ; i // 2 ; i % n ; -i ; ~i ; ~m ; i / 2 ; i + 0.5 ; i * m ; m + m
m + 1 ; m & m ; m | m ; m ^ m ; i & 1 ; i | j ; m & 1 ; i == j ; f > 0 ; i != 0 ; f + i ; f * m
i ** 2 ; m * i ; f.argmax(dim=-1) ; f.argmin(dim=0) ; f.argsort() ; f.sort()[1] ; f.sort()[0]
f.topk(1)[1] ; f.topk(1)[0] ; f.max(dim=0)[1] ; i.max(dim=0)[0] ; i.max() ; f.max()
torch.max(i, j) ; torch.max(f, 0)[1] ; m.any() ; m.all() ; torch.max(f, f) ; torch.maximum(i, j)
torch.minimum(f, f) ; m.sum() ; m.sum(dim=0) ; i.sum(-1) ; f.sum() ; m.cumsum(0) ; i.long()
f.long() ; m.long() ; m.int() ; i.bool() ; f.bool() ; i.float() ; m.float() ; i.to(torch.long)
f.to(torch.long) ; i.to(torch.float32) ; i.to(m.dtype) ; m.to(i.dtype) ; i.to("cpu") ; i.to(f)
f.to(i) ; i.to(dtype=torch.bool) ; i.view(-1) ; i.reshape(1, -1) ; m.unsqueeze(0) ; m[None] ; i[0]
i.T ; i.transpose(0, 1) ; m.flatten() ; i.expand(-1, -1) ; i.clamp(0, 1) ; i.clamp(min=0)
i.clamp(0, 0.5) ; f.clamp(0, 1) ; i.clamp(max=n) ; i.abs() ; i.flip(0) ; i.roll(1, 0)
i.masked_fill(m, 0) ; m.masked_fill(m, False) ; f.masked_fill(m, 0) ; i.gather(0, j)
f.gather(0, j) ; i.tril() ; m.tril() ; torch.arange(3) ; torch.arange(n) ; torch.arange(0, n, 2)
torch.arange(0.5, 3) ; torch.arange(3, dtype=torch.float32) ; torch.arange(3, dtype=torch.long)
torch.arange(3.0) ; torch.zeros(3) ; torch.zeros(3, dtype=torch.long)
torch.ones(3, dtype=torch.bool) ; torch.zeros_like(i) ; torch.ones_like(m)
torch.zeros_like(i, dtype=torch.float32) ; torch.zeros(3, dtype=torch.uint8)
torch.ones(2, dtype=torch.uint8).view(-1) ; i.to(torch.uint8) ; i.byte() ; torch.tensor([1, 2])
torch.tensor([1.0, 2]) ; torch.tensor(n) ; torch.tensor([True]) ; torch.tensor([[1], [2]])
torch.full((2,), 1) ; torch.full((2,), 1.0) ; torch.full((2,), True) ; torch.full((2,), n)
torch.randperm(3) ; torch.cat([i, j]) ; torch.cat((m, m)) ; torch.stack([i, j])
torch.cat([f, i]) ; torch.stack(torch.meshgrid(i[0], j[0])) ; torch.meshgrid(i[0], j[0])[0]
i.split(1)[0] ; m.chunk(2)[1] ; f.split(1)[0] ; torch.stack(i.split(1)) ; torch.where(m, i, j)
torch.where(m, i, 0) ; torch.where(m, f, 0) ; torch.where(m, 1, 0) ; torch.where(m, i, 0.5)
torch.where(m, m, False) ; f.nonzero() ; f.nonzero(as_tuple=True)[0] ; torch.isnan(f)
torch.isin(i, j) ; f.isinf() ; torch.logical_not(i) ; torch.logical_and(m, m) ; f.eq(0)
i.repeat(2, 1) ; i.contiguous() ; i.clone().add_(1) ; m.clone().fill_(True)
torch.multinomial(f.abs() + 1, 1) ; torch.randint(0, 3, (2,)) ; torch.nn.functional.one_hot(i)
i.index_select(0, j[0]) ; torch.triu(m) ; torch.eye(3) ; torch.tril_indices(2, 2)
i.mean(dtype=torch.float32) ; i.sum(dtype=torch.float32) ; f.sum(dtype=torch.long)
i if n > 0 else j ; torch.sort(i)[0] ; torch.sort(f)[1] ; torch.topk(f, 1)[1]
torch.argmax(f, dim=0) ; i.unfold(0, 1, 1) ; torch.min(i, j) ; i.min(0)[1] ; i.remainder(2)
i.fmod(2) ; i.add(1) ; i.add(0.5) ; i.mul(m) ; i.repeat_interleave(2) ; f.round()
torch.add(i, 1) ; torch.sub(i, j) ; torch.mul(m, m) ; i.squeeze() ; i.permute(1, 0)
m.permute(1, 0) ; f.permute(1, 0) ; i.bincount()
"""


def check_dtypes():
    wrong = unknown = 0
    names = {"f": torch.rand(2, 2), "i": torch.tensor([[0, 1], [1, 0]]), "n": 1}
    names["j"], names["m"] = names["i"].clone(), names["i"] > 0
    expressions = [s for line in EXPRESSIONS.split("\n") for s in line.split(" ; ") if s.strip()]
    t = Translator(STUBS, "")
    t.aliases = {"torch": "torch"}
    t.locals = {n: n for n in names}
    t.dtypes = {"i": dtypes.INTS, "j": dtypes.INTS, "m": dtypes.BOOLS, "n": dtypes.NUMBER}
    for s in expressions:
        said = t.dtype(ast.parse(s.strip(), mode="eval").body)
        try:
            y = eval(s, {"torch": torch}, names)
        except (RuntimeError, IndexError, TypeError) as e:
            print(f"{s}: torch rejects it: {str(e)[:60]}")
            continue
        d = y.dtype
        ints = d in (torch.int64, torch.int32, torch.int16, torch.int8)
        real = dtypes.INTS if ints else dtypes.BOOLS if d == torch.bool else None
        if said is not None and said != real:
            wrong += 1
            print(f"wrong: {s} has {d}, not {said}")
        elif said != real:
            unknown += 1
            print(f"not known: {s} has {d}")
    print(f"{len(expressions)} expressions: {wrong} wrong, {unknown} not known")
    return wrong


if __name__ == "__main__":
    seed = int(sys.argv[1]) if len(sys.argv) > 1 else 0
    count = int(sys.argv[2]) if len(sys.argv) > 2 else 200
    sys.exit(1 if check_dtypes() + indices(seed, count) else 0)
