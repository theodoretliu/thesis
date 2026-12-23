# Llama milestone 4: the key/value cache

**Gap:** Llama's `Attention` keeps the keys and values it has seen in attributes, which `forward` reassigns, writes a
window of, and reads back ([23-llama-goal.md](23-llama-goal.md), L7):

```python
self.cache_k = self.cache_k.to(xq)
self.cache_k[:bsz, start_pos : start_pos + seqlen] = xk
keys = self.cache_k[:bsz, : start_pos + seqlen]
```

`Attention.forward` now checks, with everything the code relies on and doesn't say:

```
llama.py:144: note: Attention.forward requires start_pos >= 0, start_pos + seqlen <= max_seq_len,
  bsz <= max_batch_size, bsz >= 1, seqlen >= 1, n_heads % n_kv_heads == 0, (dim // n_heads) % 2 == 0
```

`TransformerBlock.forward` requires the same, since it calls it. A caller that knows the numbers proves them, so
decoding past the end of the cache is an error where it happens.

## Attributes that methods assign

Every method reads an attribute's shape from `__init__` ([14-modules.md](14-modules.md)). So an assignment in another
method must keep that shape: `self.f = v` is a call to the stub `operator.setattr(old, new)`, whose parameters are both
`*A`. Reads need no order of calls, and a method can be checked alone. It follows that:

- the attribute must be assigned in `__init__` too
- one that's `None` there can't become an array, or the other way around
- ints, flags and modules can't be reassigned, since methods rely on their values and not only on their shapes
- only a class's own methods can assign its attributes

`self.f[a:b] = v` writes in place, as for a local.

## Inferring the window

- **Signs:** `start_pos >= 0` is now offered when a slice's bound needs it, and so is `stop <= dim` for a stop that's
  only known to be nonnegative with it. As before, a fact is inferred only if the statement fails without it.
- **Sums:** `start_pos + seqlen` was named, so that a precondition can be about it, only if the signature mentions it or
  one particular path of the checker computed it. Now every int the body computes is, and so is one that only
  a callee's precondition computes.

A mistake doesn't become a precondition when no caller could be meant to meet it. `self.cache_k[:, a:b] = xk` would need
`bsz == max_batch_size`, and equations between dims are never inferred.

## Speed

`llama.py` took 23 s, since a statement that fails is tried again under each relation offered. Most of that
was the solver answering the same questions, two thirds of them to print types in errors of overloads that were
then discarded. Now `Z3utils` numbers the solver's states, and remembers answers per state. `pop` returns to the
earlier state's number, so a retry finds them. A model of the state is kept too, and a claim that's false in it
isn't sent to the solver. The same input takes 5 s, with the same output.

## Tests

- `UpdatedAttributes` in `frontend/tests/test_checks.py`; `examples/pass/cache.py`, `examples/fail/cache.py`.
- 14 mutations of `Attention`: 11 are rejected. The others are right about shapes: skipping the last `transpose`
  before a `view` of as many elements, projecting with `wq`, which has `wo`'s shape if `n_heads` divides `dim` (which
  is then inferred), and a shorter cache (which is then the bound).
