# Following dtypes through a program

**Gap:** [63-dtypes.md](63-dtypes.md) knew what an array holds within a function, and lost it when the array was kept somewhere else. PyTorch refuses all of these, and none was an error:

```python
for x, y in DataLoader(Windows(tokens / 2, 8)):   # the dataset keeps its tokens in self.tokens
    embed(x)                                      # float32, and an Embedding takes int64
Stack(4)(x.double())                              # for layer in self.layers: x = layer(x)
def forward(self, x) -> Float[Tensor, "n 4"]:
    return self.out(x).long()                     # the caller takes it for floats
```

## How

It's all in the pass that keeps the kind of each name (`frontend/shapecheck/kinds.py`), which now also follows:

- **Attributes.** An object has the arrays that its constructor was given. `self.x` is known if one statement sets it for objects of that class. It used to be one statement in the whole file, so two classes with a `self.out` lost it.
- **Datasets.** An item is what `__getitem__` gives, and a batch of a `DataLoader` has the same dtypes. That also goes for `TensorDataset`, `Subset` and `random_split`.
- **Lists of networks**, in an `nn.ModuleList` that nothing is added to later, and an `nn.Sequential` with the file's own networks in it.
- **`model.to(device)`, `.eval()`** and others that give the network itself.
- **Results.** A function whose annotation says `Float` and that returns ints is an error, like an argument is. The annotation is used where the body doesn't say.
- **The first time around a loop**, before what the loop changes makes it unsure.

**Converted networks.** After `net.double()` the weights are float64, so a file that converts a network has none of the errors about weights. `x.double()` in a function without annotations was taken for that too, since `x` might be a network. Now the calls of the function say what `x` is.

The core, the IR and the proofs are the same.

## Results

- 600 new random changes of dtypes and operators in eight of the examples. 468 of the scripts fail in PyTorch: 410 of those are errors here (88%), and 381 were before (81%). Of the 132 that run, the same 10 are rejected as before.
- The fuzzers of the earlier steps find 8 more errors than before (in changed copies of `datasets.py`, `loader.py` and `functions.py`), and the others give the same.
- 11 small scripts that PyTorch refuses are all errors, and 11 that it runs are all accepted (`tests/test_followed_dtypes.py`).
- Over 6,061 files of installed libraries, the pass reports the same uses as before.

## Limitations

- The dtype of a converted network isn't kept: `model.half()` and then `model(x)` is accepted. That was the most common of the errors that still get through, and [67-converted-networks.md](67-converted-networks.md) finds it.
- Labels that are floats, given to a `cross_entropy` that gets ints in another call of the same function.
- An attribute that's set in two places, or from outside the class, isn't known.
- `self.x` in a method that's checked by itself has only the dtype that the constructor's annotation says.
