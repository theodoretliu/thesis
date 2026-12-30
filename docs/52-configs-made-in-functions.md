# Configs made in functions

**Gap:** GPT, Llama and Mamba take a config, so [docs/51](51-modules-made-in-functions.md) didn't help with them: "building a config (`GPTConfig(...)`) isn't supported yet".

```python
def train(idx: Int[Tensor, "b 64"]) -> None:
    model = GPT(GPTConfig(n_head=5, n_embd=64))
```

```
in train, `GPT(GPTConfig(n_head=5, n_embd=64))`: GPT.__init__: this call always fails: what it calls asserts n_embd % n_head == 0 (n_embd = 64, n_head = 5)
```

## Making a config

- **Each field is a variable of the function's own,** so a config doesn't change when a variable that it was made from does. A config can have a second
  name, be passed on, or be made inside the call that it's for.
- **`__post_init__` runs on those variables,** in the function that makes the config (`Building` in `frontend/shapecheck/configs.py`). A field whose value is written out is
  known, so `if self.rank == "auto":` is decided there, and so is arithmetic on numbers. What depends on a variable is checked like any other code.
- **What it asserts is checked** for this config. Functions that take a config assume it, and are right to, now that configs are made in checked code.
- `hidden = ...` and then `self.hidden = hidden` is followed too. It made the field unusable before.
- If branches make different configs, what follows is checked after each, as for modules.

## Asserts in lists of layers

The error above needed one more thing. `Block`'s assert was passed on to whoever makes a `Block`, but not through `nn.ModuleList([Block(config) for _ in range(n)])`, which is how
these models make them. Now it is, on the condition that `n` is at least 1. If the layers differ by their index, that's done for the first one. Neither the core
nor Lean changed: the list is now sent as an `if` statement, and not as a conditional expression.

## Results

- GPT, Llama and Mamba can each be made from a config and called in a function. Too long an input, a number of heads that doesn't divide the width, and a wrong vocabulary size are errors there.
- `tests/fuzz_configs.py` makes random dataclasses with a random `__post_init__`, and compares the fields with Python's. Of 13,000 wrong sizes none is accepted.
  A quarter of the programs aren't supported, mostly since a field may still be `None`.
- `tests/fuzz_asserts.py` also makes modules with lists of layers. It finds 41% of the functions that fail when they make and call modules, with no false alarm.
  (It was 27% in docs/51, but the programs are different.)
- The goals take as long as before.

## Limitations

- A dataclass with a base class or an `__init__` of its own can't be made, and neither can one whose defaults or `__post_init__` use a value from the top level of the file.
- `config.n_layer = 2` after it's made is an error, and so are `dataclasses.replace`, `Config(**kwargs)`, and a function that returns a config.
- A config can't be made in a module's `__init__`.
- What a constructor asserts of an `Optional` field, where it's given, isn't passed on to whoever makes the config. If `__init__` has `if c.k is not None: assert c.k % 2 == 0`,
  then `Net(Config(k=3))` is accepted.
- `int(1.5 * n)` isn't known if `n` is a variable, as before.
