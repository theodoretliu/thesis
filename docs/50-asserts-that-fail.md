# Asserts that always fail

**Gap:** a function whose asserts contradict each other, from [docs/49](49-networks-and-cases.md).

```python
def halves(x: Float[Tensor, "b n"]) -> Float[Tensor, "b n"]:
    b, n = x.shape
    assert n % 4 == 0
    assert n % 4 == 2
    return x.view(7)
```

What follows an assert may rely on it. After these two everything holds, so the rest of the body was as good as unchecked, and
the function was accepted. Now:

```
in halves, `assert n % 4 == 2`: this assert always fails
```

## Decisions

- **Only an assert that's always reached counts.** One in a branch or a loop, or after a `return` in a branch, may be there to say that the code
  can't be reached. `assert False` is like `raise`.
- **It has to fail in every case.** A setting that rules a value out with an assert is fine if it may have another. The case that can't work is
  passed over, as before.
- **It says what else was assumed.** What the body needs may have been inferred, like `t <= n` for `x[:, :t]`, which Python runs without. Then the message
  goes on: "given that the function requires t <= n".
- **The solver is asked quickly.** It gets 150 ms for each such assert. If that's not enough, nothing is reported.
- **The core only notes it.** A function that never returns never gets a shape wrong, so it isn't a type error, and Lean confirms it. The checker's
  output has it as `fails`, apart from `error`, and the CLI decides whether it's an error. When the core rejected such functions, Lean could no longer confirm
  four cases in the goals that can't happen.

A function that makes a network may also name it now: `net = Net(...)` and then `return net` was an error, and is read as `return Net(...)`.

## Results

- `tests/fuzz_asserts.py` also runs each function that's said to always fail, on up to 5,000 settings and arguments. Of 1,059 such functions in
  5,500 programs, none returned. In the 44,000 calls there, none that runs is reported.
- The goals and the same 46 benchmark solutions are accepted, in about the same time.

## Limitations

- An assert that contradicts what a call before it made sure of is found too, but the message doesn't say which call.
- `net = Net(...)`, then something else, like `net.eval()`, and then `return net` was still an error, and so was making a module in a function that
  uses it. Neither is since [docs/51](51-modules-made-in-functions.md).
