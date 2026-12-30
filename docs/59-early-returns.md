# Functions without annotations that return early

**Gap:** a call to a function without annotations was only followed ([docs/57](57-followed-calls.md)) if the function had one `return`, at its end. Many have more:

```python
def make_model(name, d_in, d_out):
    if name == "linear":
        return nn.Linear(d_in, d_out)
    raise ValueError(name)

def run(model, x, labels=None):
    logits = model(x)
    if labels is None:
        return logits, None
    return logits, F.cross_entropy(logits, labels)
```

## How

It's all in `frontend/shapecheck/calls.py`, and the core and the proofs are the same.

- **Returns:** `if c: return a`, and then more, is `if c: result = a`, and else more. So each path ends by giving the result a value, and the checker's own rules for an `if` do the rest. That includes a `return` inside a `with`.
- **Tests that a call decides:** the names that are given constants, like `name = "linear"` or `labels = None`, decide tests like `name == "linear"`, `labels is None`, `not verbose` or `how in ("sum", "max")`. Only the branch that's taken is checked, so the same function may return a model of one shape for one call, and of another for the next.
- **A call that always gets to a `raise`** is an error, which names the line of the call.
- **Results with parts:** in `logits, loss = run(net, x)` each part is known by itself, also if one is `None`. So is `run(net, x)[0]`.

## Other fixes

- An `if` in a loop may leave a name with two shapes, if nothing reads the name later.
- A function that reads a name which the file only defines after the call is an error, as it is in Python.

## Results

- Of 750 random changes to `examples/pass/early_returns.py`, 583 fail in PyTorch, and 408 of those are errors here. Of the other 175, 11 are wrong shapes. All of these compare an array with a string (`x == "mean"`), which isn't supported, so the lines are skipped with a note. The rest are misused types and attributes, dtypes and values, like 5 where a label is larger than the number of classes.
- Of the 167 that run, 10 are errors here. In 6 of them, what's wrong is in a branch that the data doesn't take. Three take an `argmax` over a dim of a single number, which PyTorch allows, and one gives `F.cross_entropy` probabilities as the target.
- 1,500 files of PyTorch, NumPy and einops, and 145 installed files that have scripts or datasets, have no false alarms at their top level.

## Limitations

- A function that returns from inside a loop or a `try` isn't followed, and neither is one that takes `*args`, defines functions, or calls itself.
- What an argument from the command line decides isn't used: both branches are checked, as before.
- A result that's `None` in one branch and an array in the other isn't known after the call, if the call doesn't decide which.
