# Arguments and DataLoaders

**Gap:** the top level of a file is checked ([docs/54](54-top-level-code.md)), but most training scripts are a `main` function that reads its settings from `argparse` and its batches from a `DataLoader`. None of that was known, so the training loop was skipped. This was `ok`, and stops at the last batch, which has 8 images and not 32:

```python
def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--batch-size", type=int, default=32)
    args = parser.parse_args()
    data = TensorDataset(torch.randn(1000, 8), torch.randint(0, 10, (1000,)))
    net = nn.Linear(8, 10)
    for x, y in DataLoader(data, batch_size=args.batch_size):
        rows = net(x).view(args.batch_size, 2, 5)
```

## `main()`

If the last statement of the top level is `main()`, and nothing else uses `main`, its body is checked in its place. So what isn't supported in it is skipped, as it is at the top level. It may take arguments, if it doesn't annotate them. It can't return early.

## Arguments

What a script is given isn't known, and some of it is bound to fail, like a number of heads that doesn't divide the width. So **the script is checked as it runs without arguments**, and a note says so: `args.dim` is its default (`frontend/shapecheck/arguments.py`).

- Both branches of an `if` are checked if it's on a flag, or on an argument whose default is `None`.
- An argument without a default isn't known, nor is one that the file assigns (`args.dim = ...`).
- Reading an argument that there isn't is an error: `` `args` has no argument `hiden` ``.
- The parser may be made in a function of its own, `args = parse_args()`.
- Functions can read `args.dim` too, if `args` is given at the top level of the file and not in `main`.

## Batches

A `TensorDataset` is known by its arrays, and a `DataLoader` by its dataset and batch size (`frontend/shapecheck/batches.py`). Each batch has the batch size, but for the last, which has what's left. Its size is only known if the batch size divides the dataset's, or with `drop_last=True`.

- `for x, y in loader`, `for batch in loader`, `enumerate(loader)`, `tqdm(loader)`, `next(iter(loader))`, `len(loader)` and `loader.dataset` work.
- `random_split` with lengths checks their sum. With fractions, and for a `Subset`, the size isn't known.
- The arrays of a `TensorDataset` must have as many rows as each other.

The stubs for these are in `frontend/stubs/builtins.pyi`, so Lean confirms what's checked, like any call. It doesn't prove that they say what PyTorch does.

## A mistake in docs/53

`sum(p.numel() for p in net.parameters())` was taken to be 0, when it should have been an int that isn't known. So `if n > 5:` hid what was in it. That's fixed, and tested.

## Results

- Of 750 random changes to `examples/pass/loader.py`, 481 fail in PyTorch, and 359 of those are errors here. None of the other 122 is a wrong shape. They're mostly misused names and missing arguments, on lines that are skipped; the rest are labels out of range, and lengths that come from floats.
- Of the 269 that run, 32 are errors here: annotations that the change breaks, names that aren't defined where they're used, and mistakes under `if args.norm:`, which doesn't run by default.
- The 80 files of PyTorch, NumPy and the other installed packages that use `argparse`, a `DataLoader` or `main()` have no false alarms at their top level.

## Limitations

- Mistakes that need other arguments than the defaults aren't found, except under a flag.
- Only a `TensorDataset`, or an array, is known as a dataset. What torchvision's give isn't, so a loop over their batches is still skipped. (Nor was a class that the file defines, until [docs/56](56-dataset-classes.md).)
- A function without annotations, like `def train(model, loader, optimizer)`, isn't checked, and neither are calls to it. (They are since [docs/57](57-followed-calls.md).)
- `batch_sampler`, `collate_fn` and `batch_size=None` aren't supported, and nor is a loop over a dataset without a loader.
