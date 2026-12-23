# Llama milestone 6: decoding

**Gap:** `sample_top_p` and `generate` ([23-llama-goal.md](23-llama-goal.md), L10). `generate` feeds the model a window
of tokens, which is the whole prompt the first time and one token from then on, and stops when every sequence has
ended:

```python
prev_pos = 0
eos_reached = torch.tensor([False] * bsz, device=tokens.device)
for cur_pos in range(min_prompt_len, total_len):
    logits = model.forward(tokens[:, prev_pos:cur_pos], prev_pos)
    if temperature > 0:
        ...                                          # next_token: bsz 1
    else:
        next_token = torch.argmax(logits[:, -1], dim=-1)          # bsz
    next_token = next_token.reshape(-1)
    ...
    tokens[:, cur_pos] = next_token
    eos_reached |= (~input_text_mask[:, cur_pos]) & (torch.isin(next_token, stop_tokens))
    prev_pos = cur_pos
    if all(eos_reached):
        break
return tokens
```

**All 17 functions of Llama 3 now check, so the third goal is met.** `generate` gets the preconditions that Meta's
own caller has to establish:

```
llama.py:307: note: generate requires min_prompt_len >= 1, total_len - 1 <= model.max_seq_len,
  bsz <= model.max_batch_size, model.n_heads % model.n_kv_heads == 0, ...
```

## Loops

- **A first iteration unlike the others.** A carried local could keep its shape or grow by the same amount each time.
  `prev_pos` goes from 0 to `min_prompt_len` and then advances by one. If the first rule fails, the first iteration is
  now checked on its own, and the rule applied from the second. Afterwards, the local is its first value if the loop
  never ran.
- **`break` and `continue`.** A `continue` must leave what the next iteration starts with. After a loop with a
  `break`, a dim that isn't the same at every way out is some dim (printed `?`), and one that's the same is known.
- **Counts.** An int that changes in some other way (`skipped += 1` under an `if`) is some int from then on.
- **Bounds.** `cur_pos` isn't something a caller knows, but it's at most `total_len - 1`. So where `cur_pos <=
  max_seq_len` is needed, `total_len - 1 <= max_seq_len` is what's inferred.

## Branches with different numbers of dims

`next_token` has two dims after one branch and one after the other, until it's reshaped. The branches can't be joined, so
what follows is checked after each, as for `None` ([25-run-time-ifs.md](25-run-time-ifs.md)). The frontend doesn't
know shapes, so the core does this one. An error says why it was checked twice.

## In place

- `x += v` on an int is an assignment. On an array it writes into `x`, so `x + v` must have `x`'s shape: `x += v`
  never broadcasts `x`. The same goes for attributes and slices.
- `x.div_(v)` is `x.div(v)`, written into `x`, for any method the stubs have. A method like `unsqueeze_` that would
  change the shape is an error.
- A call can be a statement. Nothing that's supported can change the shape of an array that others see, so its
  effects needn't be tracked.

## Arrays from lists

`torch.tensor([[1, 2], [3, 4]])`, `[False] * n` and `[0 for _ in range(n)]` have their lists' lengths. The entries must
be numbers.

## Tests

- `Decoding` in `frontend/tests/test_checks.py`; `examples/pass/decode.py`, which runs under the runtime checker, and
  `examples/fail/decode.py`.
- 23 mutations of `generate` and `sample_top_p`: 20 are rejected. The others are right about shapes: with
  `prev_pos` never advanced the whole sequence is read each time, with `prev_pos + 1` a longer window, and with `cur_pos` as
  the start the cache is filled in the wrong place, which needs a larger cache.

## Limitations

- `while` isn't supported, nor is `return` in a loop.
- An index `y[i]` doesn't infer that `y` is long enough, as a slice `y[:i]` does.
- `gather`'s index must have the input's other dims. PyTorch lets them be smaller.
