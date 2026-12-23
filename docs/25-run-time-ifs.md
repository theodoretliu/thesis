# Llama milestone 2: `if` statements decided at run time

**Gap:** Llama's `repeat_kv` returns early `if n_rep == 1` ([23-llama-goal.md](23-llama-goal.md), L4). `if` was
only supported on tests known statically: whether a variable is `None`, and flags. A conditional expression
could have any test ([22-generation.md](22-generation.md)), and now a statement can too.

```
llama.py:100: note: repeat_kv requires n_rep >= 0 (inferred from its body)
```

## How it's checked

The core has a new statement, `Cond (test, body, orelse, names)`. Like the term `If`, each branch is checked in a
scope that assumes its side of the test, and what it asserted is kept as an implication. Then:

- **Both branches go on:** each local that either assigned is joined, as a conditional expression's value is.
  Equal dims stay, and others become `a if test else b`. Different numbers of dims are an error.
- **One returns or raises:** what follows only runs after the other, so it assumes that side of the test. After
  `if n_rep == 1: return x`, `n_rep != 1` holds.
- **Both return:** nothing may follow.
- **A branch that can't run,** given what's known, isn't checked.

A path that falls off the end is "missing return", unless the function returns `None`.

### `None` in one branch

```python
mask = None
if t > 1:
    mask = torch.full((t, t), float("-inf")).triu(diagonal=1)
return self.attend(x, mask)
```

`None` is known statically, since it selects which case of `attend` is called. After this `if` it isn't. So the
frontend translates what follows once after each branch, as if it were written in both (`split`). `attend` is
then checked with a mask for `t > 1`, and without one for `t <= 1`. That's exact, and nothing new is
needed for values that may be `None`. It doubles the code after the `if`, so at most four may nest. An `if` that leaves
the same kinds of values doesn't split, so a function's `if`s don't multiply in general.

A name that only one branch assigns can't be used afterwards.

### `raise`

`raise` ends a path. `if d % h != 0: raise ValueError(...)` is translated as `assert d % h == 0`, so in a
constructor it's part of the class invariant, as an assert is. An assert inside a run-time branch of
`__init__` holds only if the branch ran, so it isn't.

## Other changes

- `%` on ints and arrays: `a % b` is `a - b * (a // b)`, so `if d % 2 == 0:` is a fact about `d`.

## Alternatives

- **Translating the rest of the function in both branches always.** It needs no joins, but every `if` would double
  the work, and a dim that differs would be reported once per path instead of where the branches meet.
- **A value that may be `None`** in the core, for the mask. A call would have to be checked against two cases
  of its callee and join their results, which splitting does without new rules.

## Tests

`examples/pass/branches.py` and `examples/fail/branches.py`, and `RunTimeIfs` in `frontend/tests/test_checks.py`.

## Limitations

- `return` inside a loop still isn't supported.
- An attribute that `__init__` assigns under a run-time test can't be read by other methods.
- An annotation inside a branch (`y: Float[Tensor, "k"] = ...`) binds its new names only there.
