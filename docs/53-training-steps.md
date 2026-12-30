# Training steps

**Gap:** a function could make a model and call it ([docs/51](51-modules-made-in-functions.md), [docs/52](52-configs-made-in-functions.md)), but an optimizer, `loss.backward()` or a random
batch stopped the check. So the script around a model wasn't checked, and that's where the model meets its data.

```python
def get_batch(data: Int[Tensor, "n"], block_size: int, batch_size: int) -> Int[Tensor, "batch_size block_size"]:
    ix = torch.randint(len(data) - block_size, (batch_size,))
    return torch.stack([data[i : i + block_size] for i in ix])
```

This now checks, and the checker finds that it needs `block_size < n`. With `torch.randint(len(data), ...)` it's an error, as the last batch may be cut short.

## What's checked

- **Optimizers, schedulers and gradient scalers** (`frontend/shapecheck/training.py`). They have no shapes, so what's checked is how they're used: the names of their arguments,
  that an optimizer gets parameters, and a scheduler an optimizer. The arguments of all 27 are compared with PyTorch's by `tests/fuzz_stubs.py`.
- **`loss.backward()` and `loss.item()`** need a single value, so forgetting to reduce the loss is an error.
- **Losses as modules** (`nn.CrossEntropyLoss()` and six others), and `F.cross_entropy` with `reduction` and `weight`.
- **Random indices.** Each `i` in `for i in ix` is between the low and high of the `torch.randint` that made `ix`. That's only used if the function does nothing with
  `ix` but go over it, so nothing can have changed it.
- **A local that's used after its loop**, like the last `loss` of `for micro_step in range(accum):`. Python raises an error if the loop never runs, so `accum >= 1`
  is needed, and inferred. The first iteration is checked on its own, and then the others.
- **A loss that isn't `None`.** nanoGPT's `forward` returns `Optional` loss, which is only `None` without targets. A caller that gives targets now gets an array.
- Learning rates that are read or set, `torch.save` and `load_state_dict`, counting parameters, and strings like `split == "train"`, whose value isn't known.

## Other fixes

Random changes to the training example, run in PyTorch, showed two mistakes that were accepted and have nothing to do with training:

- `assert x <= n` for a whole array was ignored. It's an error now, as it was in an `if`.
- A module whose `__init__` never calls `super().__init__()` is an error.

Lean now confirms lists of slices too. `lists.windows` was on the list of unconfirmed functions for that.

## Results

- A script like nanoGPT's `train.py`, written around `examples/goal/gpt.py`, checks: batches, the learning rate's schedule, evaluation, gradient accumulation, and checkpoints. Each of 20 wrong versions of it is an error.
- `examples/pass/training.py` checks and also trains in PyTorch. Of 1,000 random changes to it, 691 fail when they run, and 683 of those are errors here. The other 8 are the first two limitations below.
  Of the 309 that run, 42 are errors here. Many of those are statements that do nothing, like `optimizer` for `optimizer.step()`.
- The goals take as long as before.

## Limitations

- Values aren't tracked, so a token that's outside the vocabulary, or an array of indices that's out of range, isn't found (some are since [docs/60](60-values.md)).
- A parameter that's in two groups of an optimizer isn't found.
- `randint(n - 3, ...)` needs `assert n > 3`. Only a bound between two variables is inferred.
- If the use after a loop is itself in an `if`, the loop must run all the same.
- A local assigned in a loop with a `break`, or in a loop inside another, still isn't known after the outer one. (It is since [docs/58](58-after-loops.md).)
- `DataLoader`, `DistributedDataParallel`, `torch.compile` and `argparse` aren't supported. (Code at the top level of a file is checked since [docs/54](54-top-level-code.md).)
