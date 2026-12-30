# Functions without annotations

**Gap:** only functions with annotations were checked. Most scripts have their training loop in one without any, or whose annotations don't say what the shapes are, and that was skipped, or an error:

```python
def train(model, loader, optimizer):
    for x, y in loader:
        loss = F.cross_entropy(model(x), y)
        ...

def evaluate(model: nn.Module, loader: DataLoader) -> float: ...
```

## How

What such a function takes isn't stated, but a call shows it. So where the top level calls one, its body is checked in place of the call, for what it's given (`frontend/shapecheck/calls.py`). An error names the function:

```
in train, `logits = model(x)`: torch.nn.Linear.forward: Could not type check: parameter input (...): expected in_features = 8, got 9
```

- It's checked again for each call, so a second one with other shapes is checked too. Calls in the functions that are called are followed as well, up to 5 deep.
- What isn't supported in the body is skipped with a note, as it is at the top level.
- A name that a function reads and nothing defines is an error. That includes the ones that only `main` has, which look defined when one reads the file.
- A function whose annotations have shapes is checked as before: by itself, for any arguments that they allow.

The rule for which functions are followed: no annotation has a shape, and a parameter has no annotation, or has a general one like `nn.Module` or `DataLoader`. This used to be an error (`parameter device needs an annotation`). If the top level never calls the function, or it can't be followed, a note says that it isn't checked.

`argmax` and `argmin` with `keepdim`, `view_as`, `reshape_as`, `eq`, `ne`, `lt`, `le`, `gt`, `ge` and `torch.device(...)` work now too.

## Results

- Of 750 random changes to `examples/pass/functions.py`, 516 fail in PyTorch, and 323 of those are errors here. Two of the other 193 are wrong shapes. Both move a statement out of a loop, where it reads names that only the loop assigns: that isn't supported, so the line is skipped with a note. The rest are dtypes, values, and misused attributes and types.
- Of the 234 that run, 2 are errors here: undefined names in a function that the change stops from being called, as it sets the number of epochs to 0.
- 1,500 files of PyTorch, NumPy and einops, and the 80 installed files with `argparse`, a `DataLoader` or `main()`, have no false alarms at their top level.
- The new stubs were compared with PyTorch in 343 small cases. They differ in 8, which are all `argmax` or `argmin` over a dim of an array that has none: that's an error here, and PyTorch allows it.

## Limitations

- A function isn't followed if it returns before its end (it is since [docs/59](59-early-returns.md)), is a generator, takes `*` or `**` arguments, defines functions, imports, or calls itself.
- Only calls from the top level, or from `main`, are followed, and not those in annotated functions or in `while` and `try`.
- What's found is about these calls. The function may still be wrong for other arguments.
- The value that a loop leaves in a name isn't known after it. (It is since [docs/58](58-after-loops.md).)
