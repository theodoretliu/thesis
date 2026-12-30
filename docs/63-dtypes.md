# What dtypes an array may have

**Gap:** the checker knew which arrays hold ints and which hold bools only where it needed it, for an index. These have the right shapes, and PyTorch refuses all of them:

```python
(logits.argmax(1) == labels).mean()     # a mean of bools
F.softmax(labels, dim=0)                # softmax of ints
x * (1 - mask)                          # bools can't be subtracted
net(x.double())                         # float64, and the weights are float32
embed(idx / 2)                          # dividing ints gives floats
labels /= 2                             # which don't fit in an array of ints
```

## How

The pass of [62-kinds.md](62-kinds.md) now keeps, for each array, the set of dtypes that it may have (`frontend/shapecheck/elements.py`). An operation is an error only if PyTorch refuses every dtype in the set, so `Float[Tensor, "n"]`, which may be float16 to float64, isn't refused by a layer whose weights are float32. Where nothing's known, or something else could change it, nothing is said.

**What functions take and give** is measured, not written by hand. `scripts/names.py` calls each function of `torch`, `torch.linalg`, `torch.nn.functional` and `Tensor` with arrays of bool, int32, int64, float32 and float64, and writes what each gives, or that it's refused, in `stubs/names.json`. What takes several arrays is in `elements.py`: how two dtypes are joined, `@` and `einsum`, which need the same one in both, indices, losses, and masks.

**Networks:** a `Linear` or a convolution takes the dtype of its weights, and an `Embedding` takes ints. A file that calls `torch.set_default_dtype`, or converts a network with `.double()` or `.to(dtype)`, has weights that aren't known. One that uses `autocast` has none of the errors about mixed dtypes.

**Annotations** say what a parameter has, and an argument that can't have it is an error, as `Float` is for an array of int64.

The core, the IR and the proofs are the same.

## Also changed

- The target of `cross_entropy` may be the probability of each class, as floats, with the shape of the input. That was an error, because the stubs only had the target as labels. Which one it is depends on its dtype.
- `torch.arange(0, 1, 0.1)`, with a float, was an error. Now it's an array whose length isn't known.
- A test of our own was wrong: it gave `BCEWithLogitsLoss` an array of ints as its target, which PyTorch refuses.

## Results

- 90 lines that PyTorch refuses for a dtype: 89 are errors here. 56 lines that it runs: none is.
- Random changes of dtypes (converting an array, or changing or removing a conversion) and of operators, in eight of the examples. Of 600 changed scripts, 460 fail in PyTorch. 358 of those are errors here (78%), and 282 were before (61%). Of the 140 that run, the same 8 are rejected as before.
- The fuzzers of [62-kinds.md](62-kinds.md), with the same changes: 577 of the 598 scripts that fail in PyTorch are errors (it was 569), and 554 of the 614 in seven other scripts (547). None that runs is rejected for a dtype.
- Over 6,061 files of installed libraries, the pass reports the same 7 uses as before, and nothing about dtypes.

## Limitations

- Of the changed scripts that still get through, many have a dtype that isn't followed: through what a method of `self` gives, an attribute, or an item of a dataset. [66-followed-dtypes.md](66-followed-dtypes.md) follows those.
- `nn.LayerNorm` with an array of float64 isn't an error, since PyTorch refuses that only on a CPU.
- The dtypes were measured on a CPU, so what only a GPU refuses isn't found.
- `x[mask]` and `y[mask]` have the same number of rows, but the checker doesn't know that, and rejects `x[mask] == y[mask]`. That's a gap in shapes, found while writing the examples, and closed in [64-same-masks.md](64-same-masks.md).
