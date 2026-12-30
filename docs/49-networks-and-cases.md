# Checking the networks that a file makes

**Gap:** a mistake that only fails for the sizes that a network is made with, from [docs/48](48-sam-goal.md).

```python
class Layer(nn.Module):
    ...
    def forward(self, x: Float[Tensor, "b h size"]) -> Float[Tensor, "b h size"]:
        if self.window > 0:
            x = windows(x, self.window)     # asserts h % n == 0
        return self.proj(x)

def small() -> Net:
    return Net(224, 16, 5)      # 14 patches a side, in windows of 5
```

`forward` is right for some settings, and `small` makes a `Net` that has others. Nothing in the file calls `forward` with them. Now:

```
in small: what this makes can't run: `return Net(224, 16, 5)`: Net.forward: this call always fails:
what it calls asserts (size // patch) % window == 0 (size // patch = 14, window = 5)
```

It took two things: checking what `small` makes, and passing on what only one case of a function asserts.

## Networks

- For a function that only returns one of the file's modules, as `small` does, perhaps after some asserts, there's one more function to check: a call of `forward` with the
  settings that it's made with, on an input of the shape that `forward` declares. If `forward` has optional arguments, there's one for each way to call it.
- It's an error if no way to call `forward` works. A network that can't be given a mask may still be fine without.
- The function may have parameters: `Net(7 * n + 1, 7)` fails for any `n`.
- What such a call requires, beyond that, isn't reported. Neither is it one of the functions that the CLI counts.

## Facts with a condition

[Docs/46](46-asserts-through-calls.md) passed on what's known at every `return`, so a function with a case that asserts nothing passed on nothing.

- **A fact may have a condition:** `h % window == 0 if 0 < window`. It comes from a branch, from what follows an early `return`, or from
  one case of a setting. The tests that lead to each `return` are kept. A fact that only some returns have is passed on with
  the tests that rule the others out.
- **An assert in a branch is passed on** too, and not only what calls assert.
- **Conditions are only for finding calls that fail.** If a caller shows the condition at once, the fact is one like any other. If it
  shows the opposite, there's no fact. Otherwise the caller passes it on with its condition. The solver isn't told of it, since implications
  about products and quotients made everything after them slow: one wrong version of `sam.py` took over 100 seconds.
- **Only what's literally the opposite rules a case out**, like `k < 3` and `3 <= k`. So a fact may be dropped, but a wrong one isn't made.
- **A test in a loop is forgotten after it.** One iteration that got to `continue` says nothing about the code after the loop.
- **Lean proves them.** They're implications in what a function ensures. `proofs/examples.py` also leaves the condition out of such claims, and
  Lean has to refuse them. Where the condition is that a divisor is positive it may be left out, since a quotient is only known then.

## Results

- Of the 46 edits to `sam.py`, 38 are found, from 36. The two that confuse the padded size with the original are now errors in `sam_vit_b`, `sam_vit_l` and
  `sam_vit_h`. The networks that the goals make are all accepted.
- `tests/fuzz_asserts.py` also makes modules now, with a layer, settings, and functions that make them, and runs `forward` of each. In 40,000 calls,
  half of them of networks, none that runs is reported. Of the networks that fail, 27% are found. The rest mostly fail by
  asserts that contradict each other, an assert with `!=`, or one in a loop.
- The goals take as long as before, and the same 46 solutions to our benchmark's tasks are accepted.
- `examples/fail/padding.py` was accepted about once in 150 runs on a busy machine, before this too. `F.pad(x, (0, 0, 0, t % n))` is right if `n` divides `t`, and
  that was sometimes inferred as a requirement, if the solver was quick enough to see it. The example rules that out now.

## Limitations

- Only a function whose body is asserts and one `return` of a constructor is looked at. (`net = Net(...)` and then `return net` is the same since
  [docs/50](50-asserts-that-fail.md). It was an error.) A network that's made at the top level of a file isn't.
- `if a or b:` gives no condition, and neither does a test of a float, a string or a tensor.
- Two asserts that contradict each other make a function that never returns, and that wasn't reported. It is since
  [docs/50](50-asserts-that-fail.md).
- For a wrong program, Lean can be left with a step that it can't prove in functions that the checker accepts. In one of the edits to `sam.py`, there are four.
