# Goal: check a diffusion U-Net

**Target:** [`examples/goal/unet.py`](../examples/goal/unet.py), latent diffusion's
[`model.py`](https://github.com/CompVis/latent-diffusion/blob/e66308c7f2e64cb581c6d27ab6fbeb846828253b/ldm/modules/diffusionmodules/model.py)
with jaxtyping annotations: `Model`, the U-Net of DDPM, and `Encoder` and `Decoder`, the two halves of Stable
Diffusion's autoencoder.

In the first five goals a list of modules holds copies of one, and a loop over it keeps its arrays' shapes. Here no two
modules in a list need be alike. How many levels there are, which of them have attention, and how wide each one is come from
the values that the constructor is given. The way down pushes an array on a stack after every block, and the way up pops
them, so whether an array fits depends on a count of blocks on both sides. That's where hand-written U-Nets go wrong.

It differs from the original as its header says. Asserts are added, which say what the original leaves unsaid:

- `Model.forward`: the image's sides are multiples of 2^(levels - 1). Otherwise a skip connection has another size than what it's
  concatenated with. The original has a stricter assert, commented out.
- `Encoder.forward` and `Downsample.forward`: the sides are large enough to be halved.
- `ResnetBlock.forward`: it's only given a timestep embedding if it was made for one.

The code is under the MIT License ([copy](../examples/goal/LATENT-DIFFUSION-LICENSE)).

The spec is correct code. `examples/goal/run_unet.py` runs it under jaxtyping's runtime checker: DDPM's network for
CIFAR-10, the autoencoder, and networks of three other structures. With the same weights, the networks give the same
outputs as the original code.

```sh
uvx --python 3.12 --with torch --with jaxtyping --with beartype python examples/goal/run_unet.py
```

`frontend/tests/test_unet_goal.py` is the spec test, and has a ratchet over the functions that check.

## What was missing

| Gap | Where |
|---|---|
| G1. `nn.Module()` that holds other modules, and lists that `append` and `insert` fill with different ones | the constructors |
| G2. a structure that depends on values: `len(ch_mult)`, `curr_res in attn_resolutions` | the constructors |
| G3. `self.down[i].block[j](x)`, `len(self.down[i].attn)`, and loops over levels | the networks' `forward` |
| G4. a stack of arrays that differ: `hs.append(h)`, `hs[-1]`, `hs.pop()` | the networks' `forward` |
| G5. a size in an annotation that depends on whether a setting is `None`, or on a flag | `ResnetBlock`, `Encoder` |
| G6. an int condition that decides which modules a specialised class makes | `ResnetBlock` |
| G7. an `Optional` parameter that's asserted not to be `None` | `Model.forward` |
| G8. `scale_factor=2.0`, `avg_pool2d` with a stride | `Upsample`, `Downsample` |

All are done: [42-structure.md](42-structure.md).
