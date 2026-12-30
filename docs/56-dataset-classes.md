# Dataset classes

**Gap:** a `DataLoader` was only known over a `TensorDataset` ([docs/55](55-arguments-and-loaders.md)). Many projects write a class instead, and those were skipped, with the loops over their batches. This was `ok`, and stops at the last item, whose `y` is one token short:

```python
class Blocks(Dataset):
    def __init__(self, data: Int[Tensor, "n"], block_size: int):
        self.data = data
        self.block_size = block_size

    def __len__(self):
        return len(self.data) - self.block_size + 1

    def __getitem__(self, i: int) -> Tuple[Int[Tensor, "block_size"], Int[Tensor, "block_size"]]:
        return self.data[i : i + self.block_size], self.data[i + 1 : i + 1 + self.block_size]

for x, y in DataLoader(Blocks(tokens, 8), batch_size=4): ...
```

## How

A subclass of `Dataset` is checked if the return type of its `__getitem__` gives shapes. It's checked like a module, which is known by the ints that its `__init__` is given (`frontend/shapecheck/datasets.py`).

- **Arrays:** `__init__` may take arrays too. Their sizes become ints of the instance: `n` is `data_n` in messages. `self.data = data` keeps the shape, and so do `data.float()`, `.long()` and the like. Any other array attribute must be declared in the class.
- **Names of dims:** a dim in what a method returns, that none of its parameters has, is the one of `__init__` with that name. (For jaxtyping it could be anything.)
- **Indices:** `__getitem__` is checked for the indices from 0 to `len(self)`, as `__len__` states it, since those are what a loader gives. Where a loader is made, each of them must be one that `__getitem__` can take.
- **Batches** stack the items, whose types are the ones that `__getitem__` declares. An `int` gives an array of ints.

**Datasets that read files.** Most of their code isn't supported. That isn't an error in a dataset, but a note, and what `__getitem__` declares is taken to hold. How many items there are isn't known. So this is enough to check the loops over its batches:

```python
def __getitem__(self, i: int) -> Tuple[Float[Tensor, "3 224 224"], int]: ...
```

`x.argmax()` without a dim, and datasets in an `assert` or a `print`, work now too.

## Results

- Of 750 random changes to `examples/pass/datasets.py`, 631 fail in PyTorch, and 473 of those are errors here. Three of the other 158 are wrong shapes: they read a name after the loop that assigns it, which isn't supported, so the line is skipped with a note. The rest are values, dtypes, undefined names and other mistakes that aren't about shapes.
- Of the 119 that run, 4 are errors here: three give 100 rows more than 100 labels, which breaks `__init__`'s annotations, and one has a wrong `__getitem__` that the change leaves unused.
- The 65 files of the installed packages with a `Dataset` class, a `DataLoader` or `argparse` have no false alarms at their top level.

## Limitations

- `__getitem__` must have annotations with shapes. It may only return arrays and ints, and not a dict.
- An item's sizes must be numbers, or ints that `__init__` is given: a loader can't stack items of different sizes, and whether they differ isn't known.
- `IterableDataset`, a `Dataset` that subclasses another of the file's, and `data[-1]` aren't supported.
- Modules can't be given arrays like this yet.
