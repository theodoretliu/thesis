# Goal: check Mamba

**Target:** [`examples/goal/mamba.py`](../examples/goal/mamba.py), the `model.py` of
[mamba-minimal](https://github.com/johnma2006/mamba-minimal) (commit `03de542`) with jaxtyping annotations, and the
decoding loop of its notebook. It's a state space model, so it isn't built from attention. It adds to Llama 3 the way
that much research code is written: einops, lists of arrays that a loop fills and `stack` joins, a depthwise
convolution, and settings worked out in a dataclass's `__post_init__`.

It differs from the original as its header says: `from_pretrained` is left out, and `generate` takes and gives token
ids instead of text. The code is under the Apache License 2.0
([copy](../examples/goal/MAMBA-MINIMAL-LICENSE)).

The spec is correct code. `examples/goal/run_mamba.py` runs it under jaxtyping's runtime checker, with a vocabulary
that gets padded and one that doesn't, and `dt_rank` both given and worked out. It checks that a prefix's logits are
the same on their own, and decodes with and without sampling.

```sh
uvx --python 3.12 --with torch --with numpy --with einops --with jaxtyping --with beartype \
    python examples/goal/run_mamba.py
```

`frontend/tests/test_mamba_goal.py` is the spec test, and has a ratchet over the functions that check. All 11 do since
milestone 3.

## What was missing

`RMSNorm`, `ResidualBlock` and `Mamba` checked from the start: `Mamba.__init__`'s padded `vocab_size` is just a field.

| Gap | Where |
|---|---|
| G1. einops: `rearrange`, `repeat` and `einsum`, whose shapes are in a string | `MambaBlock` |
| G2. a list of arrays: `ys = []`, `ys.append(y)` in a loop, `torch.stack(ys, dim=1)` | `selective_scan` |
| G3. `split` into a list of sizes, `nn.Conv1d` with groups, `softplus` | `MambaBlock.ssm`, `.forward` |
| G4. `__post_init__`: `d_inner` is a field it adds, and `dt_rank: Union[int, str]` one it replaces | `ModelArgs` |
| G5. `model.eval()`, `with torch.no_grad():`, `topk`, numpy's names for keywords (`axis`, `keepdims`) | `generate` |

## Milestones

| Milestone | Gaps |
|---|---|
| 1. einops (done, [31](31-einops.md)) | G1 |
| 2. Lists of arrays (done, [32](32-lists-of-arrays.md)) | G2, G3 |
| 3. Settings worked out by a dataclass, and decoding (done, [33](33-post-init.md)) | G4, G5 |
