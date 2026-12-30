# Goal: check Segment Anything's image encoder

**Target:** [`examples/goal/sam.py`](../examples/goal/sam.py), Meta's
[`image_encoder.py`](https://github.com/facebookresearch/segment-anything/blob/c1910835a32a05cbb79bdacbec8f25914a7e3a20/segment_anything/modeling/image_encoder.py)
with jaxtyping annotations. It turns an image into features, with attention inside windows in most layers and over the whole image in a few.

It has windows like [Swin](44-swin-goal.md), but its image needn't be a multiple of them. `window_partition` pads the image and returns the padded
size, and `window_unpartition` is given it and cuts the padding off. So what a function returns as ints matters to the shapes that its caller
has, and sizes go from one function to another as pairs.

It differs from the original as its header says. The code is under the Apache License 2.0
([copy](../examples/goal/SAM-LICENSE)). `examples/goal/run_sam.py` runs it under jaxtyping's runtime checker. With
the same weights, three small encoders give exactly the same outputs as the original code.

```sh
uvx --python 3.12 --with torch --with jaxtyping --with beartype python examples/goal/run_sam.py
```

`frontend/tests/test_sam_goal.py` is the spec test, and has a ratchet over the functions that check.

## What was missing

| Gap | What's done |
|---|---|
| `x, pad_hw = window_partition(x, n)`, where `pad_hw` is `(H + pad_h, W + pad_w)` | What the ints that a function returns are is worked out from its body, over its parameters, and callers know it. If two returns differ, nothing is known |
| `q_size: Tuple[int, int]` as a parameter of a function | It's passed as two ints. `h, w = q_size` and `q_size[0]` work, and so does `{q_size[0]}` in an annotation. The argument may be a tuple, `x.shape[1:3]`, or what a function returned |
| `if self.window_size > 0:` twice, where the second uses what the first assigned | The function is checked once for each case of the setting |
| `norm_layer=partial(nn.LayerNorm, eps=1e-6)` | A class with some settings given is a class, for a parameter that's a `Callable[..., nn.Module]` |
| `input_size: Optional[Tuple[int, int]] = None`, and `a if n == 0 else (n, n)` for it | Both are cases of the class |
| `B = windows.shape[0] // (Hp * Wp // n // n)` | After `assert Hp % n == 0`, a product with the factor `Hp` divided by `n` has the factor `Hp // n`. (`cancel_factors` in `typing.ml`) |
| `max(k_size / q_size, 1.0)` | It's a float, and can't be a size |
| `qkv.unbind(0)`, and `F.interpolate(..., mode="linear")` | Stubs |

The derivations have a new field, `returns`. Lean doesn't trust it: it adds the ints to the function's return type, and the body has to have that type.

## It had to be faster

At first a `window_partition` that returned the pair took 8 seconds, and `window_unpartition` over 80. Three things helped:

- **Names are worked out when they're shown.** Each computed size has a name for messages, and to find it the solver was asked whether each part is a
  number. Few names are ever shown.
- **A hard question is tried with numbers.** Z3 can take its full 2 seconds over whether two products of quotients are equal, when they aren't. After 0.15
  seconds, up to 12 choices of small sizes are tried, which it answers at once. If the sizes differ for one of them, that's the answer. If not,
  it gets the 2 seconds. So no answer changes. The 96 solutions to the harder tasks take 16% less time, with the same verdicts.
- **Terms are multiplied out first.** `n + n * k` and `n * (1 + k)` are then the same term, and no question.

A limit on Z3's steps (`rlimit`), rather than on time, looked like a simpler way. After it was used once and lifted, answers to later questions got worse, and
differed from run to run. So it isn't used.

## Results

- All 19 functions check, in 18 seconds.
- Lean confirms all but five of the checked cases. The five are constructors that make a layer of size `int(dim * mlp_ratio)`, which is only assumed to
  be a size, as in Swin's.
- Of 46 single edits, each a mistake, 36 are found. Of the other 10, 7 keep every shape right: a table of positions of the wrong length is resized to the
  right one, for example. Two confuse the padded size with the original, which only fails for images that are padded. And one
  gives an index that's out of range.
- `tests/fuzz_returns.py` makes random functions of ints and pairs, with branches, loops, early returns, settings and calls of each other, and claims about what
  they return. In 15,000 claims, 9,319 of them wrong, none is wrongly accepted. Lean confirms the 374 functions that were accepted in 60 of its programs.

## Limitations

- **A wrong program can be slow.** If `window_partition` returns the size before the padding, the error is found, but it takes over a minute and a half.
- **What `forward` requires isn't checked for the networks that the file makes.** `sam_vit_b()` is known to have 64 by 64 patches and windows of 14, so
  the two edits that fail only for padded images could be found.
- A `Tuple` parameter can only be of ints, and an argument for one has to be written out, or named, where it's inside a comprehension.
- `None if n > 2 else (7, 7)`, for an `n` that isn't known, is an error, since only one of the two makes an array.
