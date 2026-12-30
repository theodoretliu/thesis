# Asserts through calls

**Gap:** a call that breaks what's asserted further down, from [docs/45](45-asserts-at-calls.md).

```python
def windows(x: Float[Tensor, "b h w"], n: int) -> Float[Tensor, "b h w"]:
    b, h, w = x.shape
    assert n > 0 and h % n == 0, "whole windows"
    ...

def layer(x: Float[Tensor, "b h w"], n: int) -> Float[Tensor, "b h w"]:
    return windows(x + 1, n)

def f(x: Float[Tensor, "b 56 w"]) -> Float[Tensor, "b 56 w"]:
    return layer(x, 11)
```

`windows` asserts it, but `f` calls `layer`, which said nothing about it. Now:

```
in f, `return layer(x, 11)`: layer: this call always fails: what it calls asserts h % n == 0 (h = 56, n = 11)
```

## Decisions

- **It's inferred, as requirements are.** Each call offers what its callee asserts, said with the names of the caller's own
  signature: `windows(x, 2 * k)` gives `h % (2 * k) == 0`. The driver's rounds pass it on, one call further in each. A signature
  calls these `passes`.
- **Only what's known at every `return` is kept.** That needs no rules about what always runs. After a call in a branch,
  in a loop, or after an early `return`, the fact isn't known at all of the returns, and so it's dropped. A call in both
  branches counts. (Since [docs/49](49-networks-and-cases.md) it's passed on with a condition, except from a loop.)
- **Asserts come before requirements.** No requirement is inferred until the asserts have settled. A body that relies on what its own calls
  check would otherwise require it of its callers too, who can't always show it.
- **It ends.** A fact that a round no longer finds is given up for good, and one can't grow past a size, as it could with recursion. If 20 rounds aren't
  enough, asserts aren't passed on at all, and requirements are inferred as before.
- **Lean is given them, and proves them.** A derivation lists each function's `passes`. `confirm` adds them to what the function ensures, so it
  has to prove them of the body before a caller can rely on them. With forged ones, it refuses the functions that they're claimed of.
- **"Always fails" isn't something that Lean checks.** It proves that a function never gets a shape wrong. One that always stops at an
  assert doesn't, so Lean says yes to it, even though the checker reports it. `proofs/examples.py` counts these apart from the wrong functions, all of
  which it must refuse.

## Results

- Swin Transformer: 37 of 40 single edits are found, from 35. The other 3 keep every shape right. A window's size of 11 is now an error, and
  so is dividing the image by 3 in each stage.
- `tests/fuzz_asserts.py` makes chains of functions that assert things about ints, with branches, loops and early returns, and compares calls
  of them with Python. In 25,200 calls, none that runs is reported. In programs with no branch or loop, and no error elsewhere, every call that fails is
  reported, except where an assert has `!=`.
- The goals take as long as before, and the same solutions to our benchmark's tasks are accepted.

## Limitations

- `assert n != m` isn't passed on, or known of a call at all. Signatures can only state `=`, `<=` and `<`.
- What an assert says has to be about ints and dims in the caller's signature, or arithmetic on them. One about a size that the caller works out in some
  other way, like the output of a convolution, is dropped.
- A call in a loop is never counted, even in one that always runs, as in `for i in range(3)`.
