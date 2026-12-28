# ResNet milestone 2: `nn.Sequential`

**Gap:** modules composed in a list ([34-resnet-goal.md](34-resnet-goal.md), G7):

```python
self.features = nn.Sequential(nn.Conv2d(c, 16, 3, padding=1), nn.BatchNorm2d(16), nn.ReLU(), nn.MaxPool2d(2))
self.head = nn.Sequential(nn.Linear(256, d), *[Block(d) for _ in range(depth)], nn.Linear(d, classes))
```

## A call is its modules' calls

`nn.Sequential` has no signature that a stub could state: its shapes are its modules'. The frontend knows them from the
constructor call, so `self.head(x)` is translated to a call to each module's `forward`, given what the one before it
returns. An error is about the module that fails.

`*[Block(d) for _ in range(depth)]` is any number of modules built alike. A call to them is a loop: the first is
checked, and it must give back the shape it was given. There may be none, so nothing that `Block` asserts is known
afterwards. That uses the core's rule for loops as it is.

It works in every place where a module does: an attribute, an entry of an `nn.ModuleList` or an `nn.ModuleDict`,
another `nn.Sequential`, and what a function annotated `-> nn.Sequential` returns.

## Also new

`nn.Flatten()`, `nn.Identity`, `nn.SiLU`, `nn.Sigmoid`, `nn.Tanh`.

## Tests

`Sequentials` in `frontend/tests/test_checks.py`; `examples/pass/sequential.py`, which runs under the runtime checker,
and `examples/fail/sequential.py`.

## Limitations

- A call that repeats a module needs a statement of its own, not one side of `a if c else b`.
- The modules of `*[...]` can't use the loop's variable (`nn.Linear(2 ** i, 2 ** (i + 1))`).
- `self.net[0]`, a loop over an `nn.Sequential`, and an `OrderedDict` of modules aren't supported.
- `nn.Sequential(*layers)`, for a list that the constructor fills, came with [36-resnet.md](36-resnet.md).
