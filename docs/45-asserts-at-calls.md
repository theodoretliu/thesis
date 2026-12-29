# Asserts at calls

**Gap:** a call that breaks what the function asserts, from [docs/44](44-swin-goal.md).

```python
def windows(x: Float[Tensor, "b h w"], n: int) -> Float[Tensor, "b h//n n w"]:
    b, h, w = x.shape
    assert n > 0 and h % n == 0, "whole windows"
    return x.view(b, h // n, n, w)

def f(x: Float[Tensor, "b 56 w"]) -> Float[Tensor, "b 5 11 w"]:
    return windows(x, 11)
```

An `assert` was only something that the body may rely on, so `f` was accepted, and never ran. Now:

```
in f, `return windows(x, 11)`: windows: this call always fails: it asserts h % n == 0 (h = 56, n = 11)
```

## Decisions

- **An assert isn't a precondition.** A caller needn't show that it holds, since asserts often say what only the data can
  tell. But a call that returned has passed it. So it's an `ensures` of the function, as a constructor's asserts already were: the
  body proves it, callers may rely on it, and a call that contradicts it is an error.
- **Only one that always runs, about what the signature names.** It has to be a statement of the function itself, with no `return`
  before it, and not in an `if` or a loop. Its ints have to be parameters, dims of the arrays that are given, the
  instance's ints, or locals that are assigned from these: `b, h, w = x.shape`, `k = x.size(1) // 2`. Anything else is
  left out, which only reports less.
- **A case of a class that nothing makes, and that can't run, is a note.** A class is checked for each choice of what decides its
  modules, such as Swin's last stage with a layer that halves its 7 by 7 image. No call in the file makes that, so it
  isn't a mistake. Another error in such a case is still one.

## Results

- Swin Transformer: 35 of 40 single edits are found, from 33. An image of another size than the network was made for, and windows that aren't
  square, are now reported.
- Lean needed no change. It confirms these facts as it does any other `ensures`.

## Limitations

- **Only the call itself is looked at.** `f` calls `g`, which asserts something about what `f` was given: a call of `f` that breaks it isn't
  reported, unless `f` asserts it too. That's how a window's size of 11 in Swin still gets through.
- What a requirement that's inferred says is checked at calls as before. This is only about asserts.
