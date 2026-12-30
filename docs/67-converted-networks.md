# The dtype of a converted network

**Gap:** the weights of a network are float32 until something converts it. [66-followed-dtypes.md](66-followed-dtypes.md) didn't keep to what, so a file with one `model.half()` had no errors about weights at all. These were the most common of the dtype errors that got through:

```python
model.half()
model(x)                                    # float32, and the weights are float16
fast = prepare(model)                       # converts it in another function
model(x)                                    # the same network
nn.Linear(4, 4, dtype=torch.float64)(x)
```

And nothing in a `try` was looked at by the pass that finds these, not even a training loop with an `except KeyboardInterrupt`.

## How

It's all in the pass that keeps the kind of each name. The new part is `frontend/shapecheck/weights.py`.

- **Which network it is.** Each network that a file makes has an identity: the call that made it, and the calls that led there. So `other = net` is the same network, and `make()` twice gives two. The dtypes of the weights are kept by identity, in the order that the statements run.
- **When it isn't sure.** After an `if` that may have converted a network, its weights have both dtypes, and only an input that neither takes is an error. A loop is the same: its first time around is known exactly.
- **Networks in networks.** `Wrap(net).half()` converts `net` too. What's converted may be in any network that's kept in something else, so those have the new dtype as well as their own.
- **When it isn't known.** `x.half()` where `x` may be any network turns off the errors about weights for the whole file, as before. That's now rarer: a function's calls say what `x` is, and one that nothing in the file mentions converts none of its networks. A function of another library that's given a network and is named like one that converts it (`amp.initialize`, `prepare_model_for_kbit_training`) makes that network's weights unknown.
- **`dtype=` and `device=`** are arguments of the layers with weights, in the stubs too.
- **`try`.** A mistake in one is an error, unless a handler catches what it raises: `except RuntimeError` does, and `except KeyboardInterrupt`, `except OSError` and a handler that ends with `raise` don't.

The core, the IR and the proofs are the same.

## Results

- 1,500 random programs that make, wrap, rename, convert and call networks. 1,303 of them fail in PyTorch, and 937 of those are errors here (72%). On the 300 of one run, that's 201 of 263, and it was 22. 4 of the 197 that run are rejected, each for a mistake in a branch of an `if` that isn't taken.
- 800 random changes of dtypes and operators in eight of the examples: 542 of the 616 that fail are errors here (88%), and 535 were before. The same 15 of the 184 that run are rejected.
- The fuzzers of the earlier steps give the same as before.
- 40 small scripts, each run in PyTorch, give the same answer here (`tests/test_converted_networks.py`).
- Over 6,061 files of installed libraries, the pass reports the same uses as before, now with the code in each `try`.

## Limitations

- `self.model.half()` in a method, and a conversion in a function within a function, turn off the errors about weights for the file.
- A network made in a loop has no identity, so converting one does that too.
- `self.half()` and `self.layer = nn.Linear(4, 4).half()` in `__init__` aren't supported.
- The shapes in a `try` aren't checked here: only this pass goes into one. [68-tries.md](68-tries.md) does that.
