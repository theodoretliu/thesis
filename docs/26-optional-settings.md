# Llama milestone 3: optional settings, and a constructor's arithmetic

**Gap:** Llama's constructors choose sizes from settings that may be `None`, and compute one through a float
([23-llama-goal.md](23-llama-goal.md), L5 and L6):

```python
self.n_kv_heads = args.n_heads if args.n_kv_heads is None else args.n_kv_heads
...
hidden_dim = int(2 * hidden_dim / 3)
if ffn_dim_multiplier is not None:
    hidden_dim = int(ffn_dim_multiplier * hidden_dim)
hidden_dim = multiple_of * ((hidden_dim + multiple_of - 1) // multiple_of)
```

`Optional` wasn't supported on `__init__` or in a config, and a method couldn't use an attribute whose size was a
local of `__init__`. Now `FeedForward`, and the constructors of `Attention` and `TransformerBlock`, check.
`TransformerBlock.forward` does too, since it only relies on `Attention.forward`'s signature. That one has
errors of its own until the next milestone.

## Settings that may be `None`

An `Optional[int]` or `Optional[float]` parameter of `__init__`, or field of a config, is a **setting**. Whether it's
`None` is a flag ([19-flags.md](19-flags.md)), so each body that tests it is checked for both cases:
`Attention.forward[n_kv_heads=None]` and `[n_kv_heads!=None]`.

An `Optional[int]` is still one of the instance dims. Where it's `None` its value is arbitrary, and reading it is an
error, so nothing depends on it. A caller that passes `None` passes 1, which meets the usual requirements
(`n >= 1`, `m % n == 0`). A requirement that 1 doesn't meet is an error at that call, even if the constructor
wouldn't have used the value, which is strict but sound.

A module that passes its setting on (`FeedForward(..., args.ffn_dim_multiplier)`) needn't test it.

`n or m` is `m` if `n` is `None` or 0.

### Facts that hold in one case

An `assert` that only one case of `__init__` reaches isn't a fact about every instance, so it was dropped. Now a
method's case assumes what every case of `__init__` that has its flags asserted.

## Locals of `__init__`

A method knows an attribute by the expression `__init__` assigned it. That expression is now over the parameters,
with locals written out in the order they're assigned (`inlined`), and a local that an `if` changes becomes a
conditional expression. So a constructor may reassign a parameter. One that a loop changes isn't known to methods, which
is an error if they use it.

## `int(...)` of a float

The checker doesn't model floats, so `int(p * n)` is some int: the core's `Opaque (label, key, t)`, printed as its
source. All that matters is when two are the same. One evaluation in `__init__` gives one value to `w1`, `w2` and
`w3`, however many attributes and methods use it, so its key is its place in the source. Two calls are never
known to be equal, and nor are those of two instances.

`int(a / b)` on ints is exact: `a // b`, if `a >= 0`. So are `math.floor(a / b)` and `math.ceil(a / b)`.
(Exact for real division: a float quotient is off for ints past 2**53, which no dim is.)

`nn.Linear(dim, hidden_dim)` needs `hidden_dim >= 0`, which no caller can be asked to prove about `int(p * n)`. It's
assumed, and reported:

```
llama.py:186: note: FeedForward.__init__[ffn_dim_multiplier!=None] assumes
  int(ffn_dim_multiplier * hidden_dim) >= 0, which the checker can't know
```

Only signs are assumed. Using such an int as an index, or to split a dim, is still an error.

## Alternatives

- **An instance dim for each computed size.** Callers would have to pass a value that only `__init__` knows.
- **A separate signature for each choice of `None`,** as for functions. A method would then need its instance's
  choice, which only the constructor's caller knows. A flag is checked for both.

## Tests

- `Settings` in `frontend/tests/test_checks.py`; `examples/pass/settings.py`, which also runs under the runtime
  checker, and `examples/fail/settings.py`.
