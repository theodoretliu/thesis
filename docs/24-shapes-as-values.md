# Llama milestone 1: shapes as values

**Gap:** Llama's rotary embeddings compute with shapes: `xq.shape[:-1]`, `view(*shape)`, and a shape built by
a comprehension ([23-llama-goal.md](23-llama-goal.md), L1 to L3). `x.shape` was only allowed as a whole
argument. RMSNorm and the three rotary functions check now, 6 of Llama's 17.

```
llama.py:86: note: apply_rotary_emb requires d % 2 == 0, b >= 1, hq >= 1, s >= 1, hk >= 1 (inferred from its body)
```

## A type for shapes

The core has a type `TypeShape` and a value `Sizes`: a list of dims, like an array's, that is a tuple of ints
and not an array. So a shape can no longer be confused with an array, and a list variable in it (`*b`)
keeps working where the number of dims isn't known:

- `x.shape[:-1]` slices it, if the position is known: `[*b, n, d][:-1]` is `[*b, n]`, but `[1:]` is an error.
- `x.shape[i]` is an int, `a, b = x.shape` unpacks it, and `x.shape == y.shape` compares the dims.
- `(*x.shape[:-1], -1, 2)` splices one into another (`Splat`).
- `[e for i, d in enumerate(x.shape)]` evaluates `e` for each dim, with `i` known, so `d if i == 1 else 1`
  picks a branch each time (`Each`). It needs a known number of dims.

`assert` states any test the checker can evaluate (`Assert`), so also equal shapes and `!=`.

## Expressions in shapes

`{e}` is jaxtyping's syntax for the value of a Python expression over the arguments. The frontend evaluates
`e` as it does in a body, over the int parameters and the instance dims, and turns the result into dim
arithmetic. So `{self.head_dim//2}` is `dim // n_heads // 2`.

## Inferred divisibility

An inferred relation was between two names, `t <= block_size`. Now it's between any two quantities that the
signature states or the body computes from its names (`name_value`), and there's a new one, `a % b == 0`.
Two things offer it, and a statement that fails is checked again with what was offered:

- A quotient the code writes, `d // 2` or `dim // n_heads`, which is usually meant to be exact. One with a sum
  in the dividend isn't: `(h - 1) // 2 + 1` is meant to round.
- A `-1` size with one factor left on each side: `x.view(n, h, -1)` for `x: "n d"` needs exactly `d % h == 0`.
  With more factors left there's no single fact to infer, and it stays an error.

As with other inferred preconditions, callers prove it or infer it in turn, and only facts the statement
needs are kept. If several are needed, each is dropped if the others are enough. A lower bound on an expression,
like `k - 2 >= 0`, still has to be asserted.

## Other changes

- Indexing with `None` (a new dim) and `...`. `x.expand(...)`, whose requires is a new kind of constraint,
  `BroadcastsTo`, and where `-1` keeps a dim.
- A `float` parameter of a constructor can be stored and used (`self.eps`).
- `a // b` infers `b >= 1` when that makes the quotient known.
- **Fix:** a constructor parameter that `__init__` reassigns no longer counts as the instance dim. With `e = 2 * e`
  before `nn.Linear(d, e)`, methods took the layer to have the original `e` outputs, which accepted wrong
  code. It's an error until milestone 3.

## Alternatives

- **Shapes as arrays,** as before. `x.shape + y` would then add tensors, and `torch.relu(x.shape)` would check.
- **Expanding comprehensions in the frontend.** It doesn't know the number of dims, which the checker does.
- **Offering every pair of factors as a divisor.** It "proved" a rotary embedding with its dims swapped, by
  requiring `h % s == 0` and `s % h == 0`. `examples/fail/rope.py` has that mistake.

## Tests

`examples/pass/rope.py` and `examples/fail/rope.py`, `ShapeValues` in `frontend/tests/test_checks.py`, and nine
mutations of `llama.py`'s functions, all rejected.

## Limitations

- A comprehension has one `for` and no `if`, and `enumerate` no start.
- Tuple assignment to attributes (`self.h, self.k = h, d // h`) isn't supported.
