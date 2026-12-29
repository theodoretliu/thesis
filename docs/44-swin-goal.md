# Goal: check Swin Transformer

**Target:** [`examples/goal/swin.py`](../examples/goal/swin.py), Microsoft's
[`swin_transformer.py`](https://github.com/microsoft/Swin-Transformer/blob/f82860b/models/swin_transformer.py)
with jaxtyping annotations. It classifies images, with attention inside small windows that shift from one layer to the next.

This is the first goal that is about space. An image becomes a sequence of tokens and back many times, so that `L == H * W`
has to hold, and `H` and `W` be multiples of the window's size, in every stage while both are halved. Sizes are pairs, `(height, width)`.
And much of what `__init__` makes depends on numbers: the size of a window that's larger than the image, whether a
layer shifts, which rate of dropout each layer gets.

It differs from the original as its header says. The code is under the MIT License
([copy](../examples/goal/SWIN-LICENSE)). `examples/goal/run_swin.py` runs it under jaxtyping's runtime checker. With
the same weights, three networks give exactly the same outputs as the original code.

```sh
uvx --python 3.12 --with torch --with jaxtyping --with beartype python examples/goal/run_swin.py
```

`frontend/tests/test_swin_goal.py` is the spec test, and has a ratchet over the functions that check.

## What was missing

| Gap | What's done |
|---|---|
| `size: Tuple[int, int]` as a parameter of `__init__` | It's two ints, `size[0]` and `size[1]`, which can be anything, and `self.size[0]` is one of the instance's. `h, w = self.size` works, and so does `{self.size[0]}` in an annotation |
| `Conv2d(..., kernel_size=(4, 8))` | `Conv2d` and `MaxPool2d` take an int or a pair for each setting |
| `norm_layer: Type[nn.Module] = nn.LayerNorm` | The class is checked for each class that the file gives |
| `if drop_path > 0.0`, `if min(self.input_resolution) <= self.window_size` | Conditions on floats, and `min` and `max` in those on ints. Each makes a case |
| `[x.item() for x in torch.linspace(0, rate, sum(depths))]`, `dpr[a:b]` | Worked out where the numbers are known |
| `self.patch_embed.num_patches`, in `__init__` | What a module that's made here was given |
| `relative_coords[:, :, 0] += n` in `__init__` | A write in place keeps the array's shape |
| `torch.roll(x, (-s, -s), (1, 2))`, `torch.meshgrid`, a `permute` of 6 dims, `slice(a, b)` | Stubs, and rewrites to what there was |
| `(h - p) // p + 1` is `h // p` | A rule in the core: a convolution whose stride is its kernel's size gives this, and Z3 can't show it unless `p` is a number |
| `x.view(B, -1, 4 * C)`, after four quarters are joined | What a `-1` stands for is kept as a definition, so that sizes worked out in different ways can be compared |
| `n ** -0.5`, for an int `n` | It's a float, and can't be a size |

An `if` where only one branch can run and returns no longer makes what follows an error.

## Results

- All 22 functions check, in about 17 seconds.
- Lean confirms 130 of the 133 checked cases of them. The other 3 are constructors that make a layer of size
  `int(dim * mlp_ratio)`, which is only assumed to be a size, as in Llama's.
- Of 40 single edits, each a mistake, 33 are found. Three of the other 7 keep every shape right, like swapping
  `H` and `W` in `window_reverse` where the image is cut into the same number of windows. The other 4 only break an `assert`: see below.
- `tests/fuzz_stubs.py` now makes calls of `roll`, `meshgrid`, a 6-dim `permute`, and `Conv2d` and `MaxPool2d` with
  pairs. In 1,500 calls, none is wrongly accepted.

Confirming it found two things to fix:

- The core evaluated an index before the array that it's an index of. The derivation is read in Python's order, so its
  steps didn't match. They're both in Python's order now, and errors are too.
- Z3 gave up on `b * (h // m) * (w // n) = ...` with all the facts at hand. `confirm` now asks an obligation that's left again
  with only the facts about what's in its goal, and a product as one question for each factor. That these are enough is proved
  (`Obl.tries_sound`).

And reading the code again found one: `isinstance(x, list)` was taken as true for a tuple, and `Net([1, 2])` and
`Net((1, 2))` shared a class. Now a class is named for which it's given, as in `Net[mult=(1,2)]`, and a test that can't be decided is an error.

## Limitations

- **What a function asserts isn't checked where it's called.** `PatchEmbed.forward` asserts that the image has the size
  that the network was made for, and a call with `(380, 384)` is accepted: an assert is something that the body may rely on, and it fails when
  it's run. So a window's size of 11 for a 224-pixel image is accepted too, though it can never run. A call whose
  assert can be shown to fail could be reported.
- **Shapes are all that's checked.** Swapping the height and the width in both places where a window is cut and joined gives the right shape
  and the wrong image.
- A `Tuple[int, int]` can only be a parameter of a constructor, not of another function.
