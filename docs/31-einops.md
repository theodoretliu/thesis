# Mamba milestone 1: einops

**Gap:** calls whose shapes are in a string ([30-mamba-goal.md](30-mamba-goal.md), G1):

```python
x = rearrange(x, "b l d_in -> b d_in l")
A = repeat(torch.arange(1, args.d_state + 1), "n -> d n", d=args.d_inner)
deltaB_u = einsum(delta, B, u, "b l d_in, b l n, b l d_in -> b l d_in n")
```

## A pattern is a signature

No stub can say what `rearrange` returns, but its pattern does. So the frontend makes a signature from the pattern
(`frontend/shapecheck/patterns.py`), and the call is checked against it as against any stub. The core needs nothing
new for this. `rearrange(x, "b n (h d) -> b h n d", h=heads)` is checked like a call to

```python
def rearrange(x: Shaped[Tensor, "b n hd"], *, h: int) -> Shaped[Tensor, "b h n hd//h"]:
    assert h >= 1 and h * (hd // h) == hd
```

and an error names the pattern's own axes:

```
einops.rearrange('b n (h d) -> b h n d', h): Precondition not provable: (h d) % h == 0 ((h d) = 64, h = 3)
```

- A group in the argument may leave out one length, which is the quotient. If the checker can't prove that the rest
  divide the dim, `d % h == 0` is inferred as a precondition.
- `...` is a run of dims, also inside a group in the result (`(... d)`).
- `reduce` may drop axes, and `repeat` add them. einops's own rules are enforced: an axis on one side only, twice on a
  side, or given a length but not in the pattern.
- `einops.einsum` and `torch.einsum`, including torch's operands in a list, repeated letters (`ii`) and no `->`. The
  runs that `...` stands for broadcast.

`x.chunk(k, dim)` is new too, for `k` up to 4 that divide the dim.

## Dividing a product

The usual attention block makes `d * h * 3` columns, takes three chunks, and splits `(h d)` by `h`. That needs `(d * h
* 3) // 3 // h = d`, which is nonlinear, and Z3 often fails at it. The core already cancelled equal factors to find a
`-1` in a shape. Now it does so for every `//`, and it sees through dims that were computed as products.

## Tests

- `Patterns` in `frontend/tests/test_checks.py`; `examples/pass/patterns.py`, which runs under the runtime checker, and
  `examples/fail/patterns.py`.
- 1,500 random calls with fixed sizes, compared with what einops and torch do. All 242 that raise are rejected.
  Of the other 1,258, 1,251 are accepted with the right shape, and a wrong shape is always rejected. The other 7 are
  the first limitation below.

## Limitations

- An axis must have the same length wherever it's named in an einsum. torch also takes 1 and broadcasts it, which is
  more often a mistake.
- A pattern must be written out in the call. `rearrange` of a list of arrays isn't supported, and neither are the
  layers in `einops.layers`.
- `chunk` of a dim that the count doesn't divide is rejected.
