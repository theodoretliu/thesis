# Modules whose structure depends on values

**Gaps:** all of [docs/41](41-unet-goal.md)'s, and "a specialised class still needs to know which modules it makes" from
[docs/39](39-optional-layers.md).

```python
hs = [self.conv_in(x)]
for i_level in range(self.num_resolutions):
    for i_block in range(self.num_res_blocks):
        h = self.down[i_level].block[i_block](hs[-1], temb)
        if len(self.down[i_level].attn) > 0:
            h = self.down[i_level].attn[i_block](h)
        hs.append(h)
```

No loop invariant covers this: each block has other widths, and `hs` holds arrays that all differ. But once the numbers
of levels and blocks are known, it's straight-line code.

## Decisions

- **A class is checked for the structures that the file makes.** Running `__init__` on symbols
  ([docs/36](36-resnet.md)) now asks for a parameter's value when what's made depends on it: a loop's bound, an index, `in`.
  Each call then gives a class like `Net[mult=(1,2),blocks=1]`. A parameter that isn't asked for stays a symbol, so
  `ch` in the U-Net is still any width. A class that no call in the file makes is an error that says so, and not
  silently unchecked.
- **Methods are run too, as far as the structure goes.** `unroll.py` unrolls the loops, decides the `if`s on what's known,
  names each module by where it is, and turns each item of a list into a local. What's left is ordinary code that the core
  checks. An error names the iteration: `(i_level=1, i_block=2)`.
- **An item's local is never reused.** After `xs = [xs[1], xs[0]]` or a `pop` and an `append`, each item still has the
  value it was given. A list changed in one branch gets a local for each item that differs, assigned in both.
  What can't be followed is an error: a second name for a list that changes, a loop over a list that it changes, or a list with
  another length after each branch. A list that's changed in a loop that can't be unrolled is left to
  [docs/32](32-lists-of-arrays.md)'s rules.
- **An `if` on ints that only decides attributes stays an `if`.** Then the translator checks both cases, as in docs/39.
  Only one that decides more, like which list a module goes in, makes two classes. This took one of our ResNet solutions
  from 20 classes to 10, and from 30 seconds to 9.
- **A size that depends on a setting being `None` makes a class for each.** `{self.out_channels}`, for
  `self.out_channels = in_channels if out_channels is None else out_channels`, is one size in each.
- **A parameter that's asserted not to be `None` can't be given `None`.** The case isn't checked, and a call that gives it is an
  error.

Along the way, a bug in the core: after an assert that `e == 0`, it could infer `e >= 1` to prove what needed another
fact, and then reject every caller. A fact that contradicts what's known is no longer considered.

And a slow case: a ResNet's blocks need `(planes * base_width) % 64 == 0`, for `planes` of `width`, `2 * width` and so on.
That's nonlinear, so the solver gave up on each after 2 seconds, and a requirement was inferred for each. Now `64` divides
`2 * width * base_width` because it's required to divide `width * base_width`, by cancelling factors. The ResNet with
squeeze-and-excitation didn't finish in 5 minutes before.

## Results

- All 22 functions of the goal check, in about 25 seconds. Lean confirms the
  54 checked cases of them (2,025 obligations), after two changes to it: a larger limit on a body's length, and
  unreachable points are proved so where they are.
- The goal's networks give the same outputs as latent diffusion's own code with the same weights.
- 30 single edits of the goal: 22 fail in torch and 8 run. The checker rejects the 22 and accepts the 8.
- `tests/fuzz_unroll.py` makes random modules of this kind, with forwards that keep lists of arrays, each of its own
  width. Of 480, 141 run for every input and 339 don't. None of the 339 is accepted, and 20 of the 141 are rejected, mostly
  for a loop over a list that it assigns again.
- 13 of our 24 solutions of [docs/37](37-agents.md) are accepted, from 12, and 14 of the agents' 54 harder ones, from 10. The checker
  is developed on these, so the numbers don't estimate how it does on new code.

## Limitations

- **It's checked for the structures in the file, not for all.** `UNet(dim, mults)` is right for the `mults` that
  something in the file gives. Other ints, like `dim`, can still be anything.
- **Cases multiply.** A class is checked once for each structure, choice of classes, flag that decides a module, and size that
  depends on a setting. Our ResNet with squeeze-and-excitation has 19 classes, and takes about 20 seconds.
- **A case that can't work is an error, even if nothing uses it.** That ResNet's constructor asks whether
  `width != 4 * width`, so `width == 0` is a case, and no convolution there may have 0 channels. `assert width > 0` settles it.
- A list is only popped from its end. `break` in a loop over the structure, `while`, and `del` aren't supported.
- A class that makes a specialised class from its own `Optional` setting or list has to be given a value for it too.
