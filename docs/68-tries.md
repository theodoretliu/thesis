# Shapes in a `try`

**Gap:** a function with a `try` in it was an error, "`try` isn't supported yet", and at the top level all of its lines were skipped. [67-converted-networks.md](67-converted-networks.md) looks for wrong dtypes in one, and this is about shapes. Training scripts often have their whole loop in one:

```python
try:
    for step in range(steps):
        loss = net(x.T).sum()        # not checked
        ...
except KeyboardInterrupt:
    print(f"stopped at {step}")
```

## How

`frontend/shapecheck/tries.py` rewrites each `try` before the file is translated, so the core, the IR and the proofs are the same.

- **An `if` that isn't known.** What's in the `try` is one branch and each handler is another. After it a name has either branch's value, as after any `if`.
- **Statements one after another**, if no handler does anything but print or raise, and nothing after it reads what the `try` sets. Then each statement at the top level is checked by itself, as it would be without the `try`.
- **`finally`** comes after, and before each `return`, `break` and `continue` that leaves the `try`.

A `try` may be stopped anywhere. After `y = a`, `f()` and `y = b`, a handler may find `y` with its old value, `a` or `b`. So a `try` isn't supported, and the message names the name, if:

- a handler or a `finally` reads a name that the `try` sets, or
- something after it reads a name that the `try` sets more than once or in a loop, and a handler goes on to there.

One with `except RuntimeError`, `except Exception` or a bare `except` that doesn't raise again isn't supported either: the script may be there to try a shape that doesn't work, and then it's no mistake.

## Results

- 1,500 random programs with nested `try`, `finally`, loops and returns, run in PyTorch with an exception at each of up to 9 places, and at pairs of them. None that's accepted fails. The first version accepted one: a `finally` sees names from halfway too, when an exception goes through it.
- 415 of the 533 that always run are accepted, and 94 have something that isn't supported. The other 24 are rejected; those that were looked at are wrong only in code that can't be reached, or return in a loop.

## Limitations

- A `try` with an import in it is skipped, as before.
- What a handler does with its exception (`except KeyError as e`), other than print it or raise it, isn't supported.
- A handler is checked even if nothing in the `try` can raise what it catches.
