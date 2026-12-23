# nanoGPT milestone 5: generation

**Gap:** `GPT.generate` ([17-nanogpt-goal.md](17-nanogpt-goal.md)) appends a token to `idx` in each iteration
of a loop (N10, N13), crops the context with a test that's only known at run time, and assigns through a
boolean mask. It checks now, so all 11 of nanoGPT's methods do, and the goal is met.

```
gpt.py:206: note: GPT.generate requires t >= 1, vocab_size >= 1, top_k >= 1, n_embd >= 1 (inferred from its body)
```

`top_k >= 1` is a real precondition that nanoGPT doesn't state: with `top_k=0`, `v[:, [-1]]` raises an
`IndexError`.

## Loops that grow

```python
for _ in range(max_new_tokens):
    ...
    idx = torch.cat((idx, idx_next), dim=1)
```

A loop over an `nn.ModuleList` is checked once, with the invariant that each local keeps its shape. Here
`idx` has `t + i` columns when iteration `i` starts, which is an invariant that names the iteration. The
checker finds and proves it (`For` in `typing.ml`):

1. **Guess.** It checks the first iteration from the shapes before the loop, and compares each reassigned
   local before and after. A dim that changed must have grown by a constant, or by an int from before the
   loop (`k` for a `y: "b k"` appended each time). `growth` turns that into a function of `i`: `t + i*k`.
2. **Prove.** It checks the body again for an unknown `i` with `0 <= i < n`, starting from the guess at `i`,
   and proves that each local ends with the guess at `i + 1`. By induction the guess holds in every
   iteration, so a wrong guess is rejected and never assumed.
3. **Afterwards**, each local has the guess at `n`, or at `max(0, n)` if `n` may be negative, as an empty
   range runs nothing.

Appending `x` to itself is rejected: `t` columns become `2 * t`, and the guess `t + i*t` fails at step 2.

```
loop_growth.py:9: in extend, `for _ in range(n): ...`: `idx` must keep its shape in the loop, or grow by the same amount in each iteration: ...
```

The loop variable is an int in `[a, b)`, so `x[i]` for `i` in `range(n)` is in range.

`generate` is annotated `"b n"`, since jaxtyping can't evaluate `t + max_new_tokens`. The checker knows it,
and `examples/pass/generate.py` states it as an annotation in the body, `out: Int[Tensor, "b t+steps"] = idx`.

### Alternatives

- **Annotating the invariant.** Nothing in jaxtyping can state it, since `i` isn't a dim.
- **Forgetting the dim** (it's some unknown size after the loop). It checks nanoGPT's annotation, but in the
  body `t` would be unknown too, so `x[:, -1]` couldn't be proved in range from the second iteration on.
- **Solving a recurrence** for any growth. `t + i*k` covers appending, and code that grows otherwise is rare.

## Conditionals decided at run time

```python
idx_cond = idx if idx.size(1) <= self.config.block_size else idx[:, -self.config.block_size :]
```

Tests on `None` and flags are decided in each case, so the frontend picks a branch. This one goes to the
checker, as a new term `If` with a test (`cond`). Each branch is checked in its own scope, assuming its
side of the test (`given`). Everything the branch asserted (definitions of its dims, callees' ensures) is
then kept as an implication, so it holds only if the branch ran. The result (`merge`) keeps the dims
that are equal and makes the others `ite(test, a, b)`. So `idx_cond` has `t if t <= block_size else ...`
columns, which the solver knows is at least 1 when `t` is.

- A comparison of ints is a fact. Any other test, like `p > 0` for a float, is an unknown bool: both
  branches are checked, and neither learns anything.
- A test on an array with more than one element is an error, as it is in torch.
- Branches with different numbers of dims are an error. If one is `None`, the result is "None or v", as an
  `Optional` result is.
- A branch that can't run, given what's known, isn't checked.

`if` statements on such tests came later ([25-run-time-ifs.md](25-run-time-ifs.md)).

## Other changes

- **`torch.cat` and `torch.stack`.** A stub parameter `tensors: tuple[T, U]` takes that many arrays, passed
  separately, with an overload per count (1 to 4). The second array of `cat` is
  `*setat(A,dim,n)`: `A` with any size at `dim`. In a parameter, a list function's new dim is now bound by
  matching, as `n` in `"b n"` is, so no new kind of constraint was needed.
- **`min` and `max`** are entries of the core's arithmetic, and `builtins.pyi` stubs Python's.
- **`x[mask] = v`** goes to `operator.setmask`, which takes a mask with exactly `x`'s leading dims and a
  single value. The checker doesn't know dtypes, and `x[i]` for an array of ints means something else, so
  the frontend tracks what's a mask by syntax: a comparison, a `Bool[...]` parameter, a local assigned
  one, or `~`, `&`, `|`, `^` of those.
- **Inferring a declared bound:** `multinomial` requires `num_samples <= d`. For `num_samples=1` that's
  `1 <= d`, a sign fact, so it may be inferred. `n >= 1` now replaces `n >= 0` in what's reported.
- `@torch.no_grad()`, `@torch.enable_grad()`, `@torch.inference_mode()` and `@jaxtyped(...)` are allowed on
  methods, `torch.topk` and `torch.multinomial` are stubbed, and conditions print as `a if c else b`.

## Soundness notes

- **Loops:** the invariant is proved from an arbitrary iteration, so a guess can't be wrong. Assuming that
  `t + i*k` is a valid size in iteration `i` is sound: it's the size the previous iteration produced.
- **Inferred facts** from a loop's body or a branch are requires, so they're kept after its scope ends.
- **Conditionals:** a fact from a branch is only ever used under its test.
- **`x[mask]`:** a local reassigned in a loop isn't a mask in its body unless the body makes it one, since
  a later iteration may start with something else.

## Tests

- `frontend/tests/test_checks.py` is new: small functions checked end to end, with what they infer, or the
  message they must fail with. `RangeLoops`, `Conditionals` and `Sampling` cover this milestone.
- `checker/test/test_bodies.ml`: the same at the level of the core.
- `examples/pass/generate.py` runs under jaxtyping's runtime checker for several prompts, steps and `top_k`.
  `examples/fail/loop_growth.py` and `crop_context.py` fail.
- 14 mutations of `gpt.py`'s `generate` (the wrong `dim` for `cat`, `v` for `v[:, [-1]]`, `top_k` for
  `min(top_k, ...)`) are each rejected.

## Limitations

- **Growth is linear,** by a constant or an int known before the loop. `range` has no step, and `break`,
  `continue` and `return` in a loop aren't supported.
- **`torch.cat` of a list variable** (`outs.append(x)`, then `cat(outs)`) isn't supported.
- **Reading through a mask** (`x[mask]`) isn't supported: its length depends on the data.
