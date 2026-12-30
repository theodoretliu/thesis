# What kind of thing each name holds

**Gap:** the checker's types are the shapes of arrays. Code that uses something as an array when it isn't one, or that calls what PyTorch doesn't have, was only "not supported". At the top level of a file that's a note, not an error, so these were accepted:

```python
model.view(5, 10)          # a Linear has no view
torch.view(x, 5, 10)       # and neither does torch
loss.item().backward()     # nor has a number a backward
outs = [net(x), net(y)]
outs.mean()                # nor a list a mean
train(x, model)            # where train's parameters are (model, x)
```

After the last steps, most of the broken scripts that random changes make and that still got through were like this.

## How

`frontend/shapecheck/kinds.py` goes through a file before it's translated, and keeps what kind of thing each name holds: a module, a function, a class, a network, a number, a string, a shape, a tuple, a list, `None`, an array, or an object such as an optimizer. An error is a use that can't work for that kind:

- an attribute that it doesn't have
- calling it, indexing it, looping over it, or taking its `len`
- arithmetic
- giving it to a function of PyTorch that takes an array or an int there (by the stubs), or to one of the file's functions with an array's annotation
- a call with too many arguments, too few, or one that's not a parameter
- a name that PyTorch, NumPy, `math` or `time` doesn't have

Where a kind isn't certain, nothing is said. Two branches that give different kinds make it unknown, and so does a test like `isinstance(x, nn.Module)`, a `try`, or an attribute that's set anywhere in the file. A loop is gone through until its kinds don't change.

**Calls:** a function without annotations is gone through for each call, with the kinds of its arguments. If they decide an `if`, as in `if labels is None:` or `if name == "mlp":`, only that branch is. What's in another `if` may not run for that call, so nothing is said of it.

**Names:** `frontend/stubs/names.json` has the names in PyTorch 2.16, NumPy 2.5 and Python 3.12, and what each class of `torch.nn` and `torch.optim` has. `scripts/names.py` writes it from what's installed. NumPy's names that version 2 removed are in it too, since code for version 1 is right to use them. In a file that asks for a `__version__` no name is said to be missing, and neither is one that the file gives to `hasattr`.

The core, the IR and the proofs are the same.

## Also changed

- A line with such an error has one message, and isn't also in the note of what wasn't checked.
- `nn.LayerNorm(x.shape)`, and a `total = 0` that a loop adds arrays to, were errors at the top level. Both are right, so now they're notes.

## Results

- Random changes to `examples/pass/batches_by_hand.py`: of 750, 598 fail in PyTorch, and 569 of those are errors here (95%). Before this, with other random changes, it was 491 of 603 (81%).
- Of 840 random changes to seven other scripts, 614 fail in PyTorch, and 547 of those are errors here. The rest are mostly wrong values and dtypes, and items of a dataset that aren't what they should be.
- Of the changed scripts that run, none has an error from this pass.
- On its own, over 6,061 files of installed libraries (PyTorch, NumPy, SymPy and others), it reports 7 uses in 4 files. One is a false alarm, in a file in Triton's own language. The others are in SymPy, and look right: `_fma(arg)` and `_hypot(arg)` leave out arguments that those functions need.

## Limitations

- Dicts, and what's in a list, have no kinds.
- What a method of `self` gives isn't known without an annotation, since a subclass may have another.
- What's wrong with an array's dtype isn't found, like `mean` of an array of bools. (It is since [63-dtypes.md](63-dtypes.md).)
- A name that a later version of PyTorch adds is an error until `names.json` is written again.
