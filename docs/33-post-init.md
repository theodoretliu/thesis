# Mamba milestone 3: settings worked out by a dataclass

**Gap:** `ModelArgs` and `generate` ([30-mamba-goal.md](30-mamba-goal.md), G4, G5):

```python
def __post_init__(self):
    self.d_inner = int(self.expand * self.d_model)

    if self.dt_rank == "auto":                       # dt_rank: Union[int, str] = "auto"
        self.dt_rank = math.ceil(self.d_model / 16)

    if self.vocab_size % self.pad_vocab_size_multiple != 0:
        self.vocab_size += (...)
```

**All 11 functions of Mamba now check, so the fourth goal is met.** The checker finds what `generate` needs and
doesn't say: `top_k` can be at most the vocabulary's size, and the prompt can't be empty.

```
mamba.py:216: note: generate requires l >= 1, top_k <= model.vocab_size, top_k >= 1
```

## A field is its value afterwards

Checked code only sees a config that's been built, so a field's name means its value after `__post_init__`.
`frontend/shapecheck/configs.py` runs that method on the fields' kinds:

- A field it adds is an int if its value is: arithmetic on ints, `int(...)`, `math.ceil(...)`, `max(...)`.
- `if self.f is None: self.f = n` makes an `Optional[int]` an int, so its cases needn't be checked apart. So do
  `self.f = self.f or n` and a conditional expression.
- `Union[int, str]` is an int where the string is replaced: the test `self.f == "auto"` tells the two apart. Any other
  string would fail at the first arithmetic on it.
- What isn't modeled (a loop, a call that's given `self`, a method that assigns a field) makes the fields it may change
  unusable, not wrong.

It also collects facts: what it asserts, what it raises an error for, and what each int field equals. A fact is kept
only if it's always reached and no field in it changes later. Every function that takes the config assumes them, and a
module's constructor passes them on to its methods. So after `assert self.dim % self.n_heads == 0` and `self.head_dim =
self.dim // self.n_heads`, `n_heads * head_dim` is `dim` in every method.

## Decoding

- `with torch.no_grad():` and the other modes that don't affect shapes. Other `with`s are still errors.
- `model.eval()` and `model.train()` as statements. In the module's own methods they're errors, since its
  `self.training` would change.
- `axis` and `keepdims` for `dim` and `keepdim`, except on the functions that torch has in Python, which reject them.
- `{model.config.dim}` in an annotation, for a module that's a parameter.

A relation that a stub requires must be proved, unless it's `a % b == 0` (since [31](31-einops.md)). Now an int argument
that a dim bounds, like `topk`'s `k`, may be inferred too.

## Tests

- `PostInit` in `frontend/tests/test_checks.py`; `examples/pass/derived.py`, which runs under the runtime checker, and
  `examples/fail/derived.py`.
- 36 mutations of the rest of `mamba.py`: 32 are rejected. Two of the others have the same shapes. The last two are the
  first limitation below.

## Limitations

- **An inferred `a % b == 0` can hide a mistake.** `nn.Conv1d(d_model, d_inner, ..., groups=d_inner)` is accepted, with
  a note that `d_model % d_inner == 0` is required. That's only true when `expand` is 1, so the code is right for
  hardly any config, and only the note says so.
- A field that's assigned outside the dataclass after it's built isn't noticed, as before.
- Facts from inside an `if`, like the padded `vocab_size` being a multiple, aren't kept.
- Configs couldn't be built in checked code. They can since [docs/52](52-configs-made-in-functions.md).
