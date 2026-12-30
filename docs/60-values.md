# Token ids, positions and labels that are too large

**Gap:** shapes were checked, and values weren't. So the most common index errors were accepted:

```python
model = TokenModel(vocab=50, block=16, dim=8)
model(torch.randint(0, 65, (4, 16)))   # no embedding for token 64
model(torch.randint(0, 50, (4, 17)))   # no embedding for position 16

labels = torch.randint(0, 11, (40,))
F.cross_entropy(nn.Linear(6, 10)(x), labels)   # no class 10
```

On a GPU, these end in a device-side assert that doesn't say where. Now they're errors:

```
in the top level, `model(tokens)`: TokenModel.forward: this call can fail: what it calls needs idx.max() = 64 < vocab = 50
in the top level, `model(...)`: TokenModel.forward: this call always fails: what it calls asserts t - 1 = 16 < block = 16
in the top level, `F.cross_entropy(classify(x), y)`: ... this call can fail: it needs target.max() = 10 < c = 10
```

## How

It's in `frontend/shapecheck/values.py`.

- **What's known:** the largest value of `torch.randint`, `arange` and `randperm`. It's kept through indexing, views, moves to a device, `stack` and `cat`, `+` and `-` of an int, lists that are filled in a loop, the batches of a `DataLoader`, and functions that are followed.
- **Parts:** a part of random ints may have the largest too, but `torch.arange(100)[:16]` has nothing above 15. So there are two bounds, for an array and for parts of it, and `arange` only has the first.
- **What's needed:** stubs say it, as `assert input.max() < num_embeddings`. `nn.Embedding`, `F.embedding`, `F.one_hot`, `F.cross_entropy`, `F.nll_loss` and their modules do. The last two are new. Nothing's said of labels if `ignore_index` may be a class.
- **Across functions:** a function that relies on the values in a parameter `idx` gets more int parameters in the IR, `idx.max()` and `idx[...].max()`. What it needs of them is inferred and passed on to its callers, like any assert in it, also through several modules. A caller that doesn't know the values passes -1, for which nothing is wrong. Only functions that need them get these parameters.
- **What's forgotten:** all that's known of an array which something writes into, or that shares memory with one, or whose values an `if` or an `assert` tests.

## The core and the proofs

The IR and the proofs are the same. The core doesn't guess `x.max() >= 0` as a requirement of a function, as it does for sizes, since that would make -1 an error.

What's proven about shapes now assumes that an array has the largest value that it may have. `torch.randint(0, n, (4,))` may not draw `n - 1`, and then an embedding for fewer than `n` can still work, while the checker goes on as if `n` weren't larger. That only matters where the sizes aren't known numbers: if they are, it's an error.

## Another fix

After an error at the top level, the rest is checked without that statement. That second check had forgotten what the bodies of functions need, so a later call that breaks one of their asserts wasn't an error until the first one was fixed. Now both are found at once.

## Results

- Of 750 random changes to `examples/pass/values.py`, 610 fail in PyTorch, and 515 of those are errors here. Of the other 95, 23 are ids that are out of range: 19 after arithmetic, most of them negative or after `*`, and 4 where a method crops its input to the wrong size and then makes positions for it. The rest are misused types and attributes, like calling an array.
- Of the 140 that run, 27 are errors here, and none of them is about values. Nearly all are return types that are wrong, or an index that a shorter input wouldn't have.
- 1,500 files of PyTorch, NumPy and einops, and 145 installed files that have scripts or datasets, have no false alarms at their top level.

## Limitations

- The smallest value isn't tracked, so negative ids are accepted.
- The values that an annotated function returns aren't known, nor those of a dataset class's items, of attributes and buffers, or of data that's read from a file.
- What's needed of the length of a slice isn't passed on to callers, like `idx[:, -n:]` with an `n` that's larger than the number of positions.
- `gather`, `scatter_` and `table[ids]` don't check their indices' values.
- After `ids % n` or `ids * n` nothing is known.
