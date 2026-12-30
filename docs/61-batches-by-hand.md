# Batches taken by hand, and joined afterwards

**Gap:** the usual loop over batches without a `DataLoader` was skipped, with a note, since its range has a step:

```python
for i in range(0, len(x), batch_size):
    loss = F.cross_entropy(model(x[i : i + batch_size]), y[i : i + batch_size])
```

And so was the usual way to collect predictions, if the last batch may be smaller. That was an error, also with a `DataLoader`, though the code is right:

```python
outs = []
for i in range(0, len(x), batch_size):
    outs.append(model(x[i : i + batch_size]))
return torch.cat(outs)
```

Now both are checked. In a method that's annotated to return `"n classes"`, that `n` is the same as `x`'s is proved for any batch size.

## How

- **A step:** the loop is over an index `k` from 0, and `i = start + k * step`. The checker's also told that `start <= i < stop`, or for a negative step that `stop < i <= start`. A step of 0 is an error.
- **Lists of what's made of each batch** (`frontend/shapecheck/gather.py`): the core's lists hold arrays of one shape. So instead of an item's number of rows, such a list keeps a mark, which is the same each time: that it has as many rows as its batch, that it has one, or neither. If all have as many as their batches, `torch.cat` gives as many rows as the data has. If each has one, it gives as many as there are batches. Else how many isn't known.
- That's done for a list that starts as `[]`, that a loop over batches appends to in one place, and that's then only given to `torch.cat` along dim 0, or to `len`. If the loop has a `break` or a `continue`, or appends in an `if`, the number of rows isn't known.

The core, the IR and the proofs are the same.

## Also new

- `for i in tqdm(range(n))`, `trange(n)` and `enumerate(range(n))`.
- `xs, ys = [], []`, and other tuples that are written out, like `a, b = Net(8), Net(9)`, are an assignment for each.
- `torch.cat` of a list that nothing is ever added to is an error.
- A statement that's only an expression, like `x[3]` or `a + b`, is checked.

## Results

- Of 750 random changes to `examples/pass/batches_by_hand.py`, 603 fail in PyTorch, and 491 of those are errors here. Of the other 112, none is a wrong shape. In 8, `torch.cat` gets an empty list in a way that isn't found. The rest are misused types and attributes, like `range[i]` or calling an array.
- Of the 147 that run, none is an error here.
- 1,500 files of PyTorch, NumPy and einops, and 145 installed files that have scripts or datasets, have no false alarms at their top level.

## Limitations

- In a list, items that have as many rows as their batch in some iterations and not in others are an error, like `x[: i + 4]`.
- A list of batches that's used in another way, like `torch.stack(outs)` or `outs[0]`, must hold arrays of one shape, as before.
- `range(a, b, step)` where the step is a variable that's negative is an error, since a step that isn't written as `-1` or similar is taken to be positive.
