# Layers that are only made when a setting is on

**Gap:** the first in [docs/37](37-agents.md)'s list. A new feature is usually off by default, so the layers for it are made
under a condition on a setting, and the checker only took such conditions on `bool` parameters and `Optional` settings:

```python
self.up = nn.Linear(c.d_emb, c.dim) if c.d_emb != 0 else None
```

Now a comparison of ints that are fixed once a module is made splits a method into cases, as a flag does.
`forward[d_emb!=0]` is checked with the layer and `forward[d_emb=0]` without it.

## Decisions

- **A condition is a flag with a meaning.** `conditions.py` gives each condition a key that's the same for
  each way to write it (`e > 0`, `e >= 1`, `0 < e`), so `__init__` and `forward` needn't agree on the wording. Each
  case starts with an assert of its conditions, which every instance satisfies in one case or the other.
- **Only what an attribute depends on is split.** An `if self.e != 0:` that no attribute's value depends on stays a
  branch that the core checks, so most methods have as many cases as before.
- **What's wrong in a case that can't happen isn't wrong.** Conditions that aren't the same can still be related:
  under `if self.e > 3:`, a layer made for `e > 0` is there. The frontend can't decide that in general, so where a case comes
  to something it can't translate, like a call of `None`, it sends `Never(message)`. The core gives the message as
  an error unless what's known there is contradictory. For Lean's `confirm`, it's a primitive that requires false.
- **`if`s that make modules are rewritten.** `self.f = A if c else B` in `__init__` becomes an `if`, so there's one way
  to assign by case.

## Results

- `tests/fuzz_cases.py` makes random modules whose layers depend on an int, an `Optional` int, a `bool` or a config, and compares
  the checker's answer with running them in torch at 180 settings each. Of 480 modules, 272 run at every setting and 208 don't.
  The checker accepts exactly the 272. Where `__init__` itself fails for a negative setting, that setting isn't counted, as `__init__` is
  inferred to require a size.
- 10 of the 24 solutions of docs/37 that we wrote are accepted, from 9. The conditions were in the way in more of them, but
  something else is too: `Tensor.size` of a shape that isn't known, indexing with arrays, lists of arrays made from modules, missing stubs.
  These solutions are now what the checker is developed on, so the number no longer estimates how it does on new code.

## Limitations

- A specialised class, whose constructor takes classes or lists ([docs/36](36-resnet.md)), still needs to know which
  modules it makes: `if se_ratio != 0:` there is an error.
- An annotation can't depend on a condition: neither `{self.width}`, for `self.width = c.emb if c.emb != 0 else c.dim`, nor a size
  that depends on whether an `Optional` setting is `None`.
- The conditions count towards the 4 flags that a function may test.
