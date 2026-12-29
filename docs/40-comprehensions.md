# Lists of arrays made by a comprehension, and other small gaps

**Gap:** the solutions of [docs/37](37-agents.md) that got past their optional layers ([docs/39](39-optional-layers.md)) were stopped by
small things. Mixtures of experts and multi-token heads are written `torch.stack([f(x) for f in self.experts], dim=2)`,
and squeeze-and-excitation `x.mean((2, 3))`.

## Decisions

- **A comprehension is rewritten as a loop** that appends to a list, before translation (`comprehensions.py`), so that nothing
  after it is new: loops over module lists and ranges, and lists that grow, were already checked and confirmed in Lean. The
  loop's variable gets a name that the program doesn't have. Only a comprehension that's evaluated whenever its statement is,
  and that joins arrays or is assigned to a local, is rewritten.
- **A reduction over several dims is several reductions.** `x.mean((2, 3))` has the shape of `x.mean(3).mean(2)`. The dims must be
  written out, distinct, and counted from the same end, since `(3, -1)` may be the same dim twice, which torch rejects.
- **New stubs:** `new_zeros`, `new_ones`, `new_empty`, `new_full`, `scatter`, `scatter_add`, `nonzero`, `unfold`, and `any` and `all` over a dim.
  `tests/fuzz_stubs.py` compares all of these with torch, including the comprehensions: about 1,200 random calls of the
  new kinds that should not check, none of which did.

## Results

12 of our 24 solutions check, from 10, and 10 of the agents' 54 solutions to the harder tasks, from 7. As before, these are what the checker is
developed on. What still stops the others is in the list of docs/37: classes that take classes and also have optional layers,
annotations that depend on a setting, indexing with an array, and sizes that need more arithmetic than is proved.

## Limitations

- A comprehension with an `if`, with two `for`s, or inside another one isn't rewritten, and neither is a generator.
- `scatter`'s index must have the array's shape but for the one dim, while torch lets it be smaller.
