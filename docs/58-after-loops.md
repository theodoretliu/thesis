# Names that are read after a loop

**Gap:** a name that a loop assigns was only known after it if the loop was over a `range`, had no `break`, and wasn't around another loop that assigns the name. So the last loss, the last batch, or `i` weren't checked:

```python
for x, y in loader:
    logits = model(x)
print(logits.view(-1, 7))
```

All five of the wrong shapes that the random changes of [docs/56](56-dataset-classes.md) and [docs/57](57-followed-calls.md) got past the checker were of this kind.

## How

What a loop leaves is what its last iteration leaves. So if something after the loop reads it, the loop is checked as all iterations but the last, as before, and then the body once more, for the last one (`whole_loop` in `frontend/shapecheck/translate.py`).

- **The values are those of the last iteration:** after `for i in range(n): y = torch.zeros(i + 1)`, `y` has size `n`. Before, the first iteration was the one checked by itself, and then `y` had to have the same shape in each.
- **With a `break`,** the last iteration may be any of them, so what's known of `i` is that it's in the range. In the last iteration, `if c: break` and then more is `if not c:` more.
- **The loop must run,** or the name may not be defined. In a function that's an error or a requirement, as before (`f requires k >= 1`). At the top level sizes often aren't known, like `int(0.9 * len(data))`, so there the loop is assumed to run, and it's only an error if it can't: ``the loop never runs, so `z` isn't defined after it``. This is the one addition to the core, a statement `Must`: an assumption that's an error where it can't hold.
- **A name that has a value before the loop,** like `loss = 0`, may get one of another shape. If the loop may not run, both must agree. This is for the top level, and in functions for a number that becomes an array.

This works for loops over ranges, loaders, module lists and lists of arrays, with `enumerate` or without.

## Other fixes

- **A mistake that was accepted:** a name that's `None` before a loop, and gets a value in it, was taken to be `None` in every iteration. So the `if` was never checked here:

  ```python
  prev = None
  for x, y in loader:
      if prev is not None:
          prev.view(999)
      prev = x
  ```

  Now such a test is an error in a function, and is skipped with a note at the top level, as it isn't known which it is.
- `break` outside a loop, and other mistakes that Python finds when it compiles a file, are errors.
- The variable of a comprehension is no longer mistaken for a name that's read after a loop.

## Results

- Of 750 random changes to `examples/pass/after_loops.py`, 587 fail in PyTorch, and 584 of those are errors here. The other 3 call an array's method on a float.
- Of the 163 that run, 33 are errors here. In most, broadcasting gives an array another shape than the function's annotation says, which PyTorch doesn't check. In a few, the code only runs for some sizes.
- 900 random programs of nested loops, over ranges and loaders, with `break`, `continue`, `None` and numbers:

  | | error | skipped with a note | accepted |
  |---|---|---|---|
  | fails in PyTorch | 164 | 37 | 2 |
  | gives a value the wrong shape at the end | 318 | 32 | 0 |
  | right | 70 | 62 | 215 |

  The two accepted ones use a float as an array (`q = 0.0`, then `q.sum()`), which has nothing to do with loops. Those that are right and rejected mostly change a name's shape from one iteration to the next, or need the exact size of the last batch or the iteration of a `break`.
- 1,500 files of PyTorch, NumPy and einops, and 145 installed files that have scripts or datasets, have no false alarms at their top level.

## Limitations

- After `prev = None`, a loop that tests `prev` isn't checked in full, as above.
- A name whose shape differs between iterations is only known in the last. In the others it must keep its shape, or grow evenly, if an iteration reads what the one before left.
- The last batch is only known to be no larger than the others, though its size could be worked out.
- A float isn't told from an array without dims, so `(0.0).sum()` is accepted.
- With a `break`, a test like `if i == 2: break` says nothing about `i` after the loop.
- At the top level, it isn't said that a loop was assumed to run.
