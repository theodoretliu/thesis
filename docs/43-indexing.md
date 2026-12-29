# Arrays as indices

**Gap:** "`self.rel[:, r]`, indexing with an array" of [docs/37](37-agents.md). Until now an index was a slice, an int, or
one list of ints.

```python
def last_tokens(x: Float[Tensor, "b t d"], lengths: Int[Tensor, "b"]) -> Float[Tensor, "b d"]:
    rows = torch.arange(x.shape[0])
    return x[rows, lengths - 1]
```

## Decisions

- **torch's rule, as torch does it.** The arrays of indices broadcast to one shape. It goes where they are if they're next
  to each other, and first otherwise: `x[:, i, :, i]` of `[a, b, c, d]` is `[n, a, c]`. An int isn't one of them, so
  `x[0, :, i]` is `[b, n]`. That's unlike numpy, and [docs/21](21-the-model.md) was wrong to say that torch moves dims for an int with a list.
  Lists follow the same rule now, so there may be several, and ints beside them.
- **What an array holds must be known.** `x[i]` has another shape if `i` holds bools: `i`'s dims are replaced by one, as long
  as the number of trues. The core has no dtypes, so `dtypes.py` works out from the code which it is: from annotations, from what always returns
  one or the other (`argmax`, a comparison, `arange` of ints), and from what keeps its input's (`view`, `cat`). It says so only
  if it's sure, and the checker rejects the index otherwise, asking for an annotation. An array of `uint8` is never taken
  for ints, since torch takes it for a mask.
- **A mask given for ints is an error.** Annotations now decide shapes, so calling `f(i: Int[Tensor, "n"])` with an array that's
  known to be bools is rejected, and so is the reverse, and annotating a local as the wrong one.
- **A mask's count is a new size** that equals nothing else. `x[mask]` can be returned as `Float[Tensor, "k d"]`, whose `k` only the
  return type mentions, and reduced over it.

### Alternatives

- **Dtypes in the core's types.** It would find more mistakes, like an array of floats as an index. But every signature and
  proof would carry them, and only this feature needs them for a shape.
- **Taking an array for ints unless it's known to be a mask.** It would need no annotations, and accept wrong code: a mask
  whose origin isn't followed would give a wrong shape.

## Verified

- `tests/fuzz_index.py` compares random indices with torch, each with the shape that torch gives and with a wrong one. Of
  12,000 functions no wrong one is accepted. 32 right ones are rejected, all for two masks in one index, which only work if they have as many trues.
  The first version returned the dims between two arrays in reverse, which the unit tests missed and this found.
- It also compares `dtypes.py` with torch on 179 expressions: none is wrong, and 4 aren't known.
- Lean's `confirm` works out the same rule on its own. Of 600 of those functions it confirms 166 of the 169 right ones, and
  none of the 431 wrong ones, also when the checker's answers are forged.
- 14 of our 24 solutions of [docs/37](37-agents.md) are accepted, from 13.

## Limitations

- **Whether an array's values are in range isn't checked**, as for `nn.Embedding`. An int or a list still is.
- The dtype of an attribute, a call or an expression that `dtypes.py` doesn't know has to be annotated. That an annotation is
  right isn't checked, unless the value's dtype is known.
- Two masks in one index, `nonzero(as_tuple=True)`, and a mask with no dims aren't supported.
- With `...` or an array of any number of dims between or among several arrays, where the result's dims go may depend on how many
  dims there are. That's an error.
