# Rows that one mask selects

**Gap:** how many of a mask are true isn't known until the code runs, so the checker gave each `x[mask]` a new dim for it. Two uses of one mask had two dims that weren't known to be equal, and these were errors, though they're right and in most training code:

```python
F.cross_entropy(logits[keep], labels[keep])
out[mask] = new[mask]
logits[mask, labels[mask]]
```

## How

Indexing with a mask is the same as indexing with the positions where it's true. So where a mask is used more than once, the frontend (`masks.py`) puts a hidden local before the first use, which has those positions: an array of ints with one dim, `count of mask`. Each `x[mask]` is then `x`'s rows at them, by a stub, and they all have that dim. `x[mask] = value` checks that the value broadcasts to those rows. That was only allowed for a number.

It works for a name and for an expression, like `labels != -100`, that's made of names and functions that always give the same. It covers `x[mask]`, `x[mask, i]`, `x[:, mask]` and `x[..., mask]`, and masks with several dims.

**When a mask is no longer the same:** the positions are forgotten when a name that the mask is made of is assigned or written into:

- `mask = ...`, `mask[0] = ...`, `mask &= ...`, `mask.logical_not_()`, `out=mask`
- by another name of the same array, like `flat = mask.view(-1)`
- by one of the file's functions that writes into what it's given, or calls one that does
- anywhere in a loop, before the loop, and in a branch, after it

A message says which count is which: `[count of mask, d]` and `[count of mask (line 31), d]`.

The IR and the proofs are the same: `confirm` checks the hidden local like any other. In the core, only the names of dims in messages changed.

## Also changed

- An array of ints or bools that a loop assigns is still one inside the loop, if every assignment to it gives one. `x[mask]` was an error after `mask = mask & (x[:, 0] > i)`.
- `x.max(dim=1).values` and `.indices`, also of `min`, `sort`, `topk` and others, on a call or a name.
- `x.norm(...)`, `torch.norm`, `torch.linalg.norm` and `torch.linalg.vector_norm`, over all dims, one or several.

## Results

- 2,000 random functions that make, change, rename and use masks again, in loops and branches, each run in PyTorch on 60 inputs. 895 fail for some input, and all of those are errors here. Of the 1,105 that run, 1,075 are accepted. In the first 500, that's 286 of 292, and before this 49 were accepted.
- The fuzzers of the earlier steps give the same as before, and so do the library files.

## Limitations

- Two names for one mask, `v = mask`, are taken for two masks. That was the reason for most of the right programs that were rejected.
- `mask.sum()` isn't known to be the count, so `torch.zeros(mask.sum(), d)` doesn't have the shape of `x[mask]`. Neither does `x.masked_select(mask)`.
- Two parameters are taken to be different arrays. A function that writes into one, and is given the same array for both, isn't followed.
