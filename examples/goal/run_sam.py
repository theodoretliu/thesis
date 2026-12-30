"""Run sam.py under jaxtyping's runtime checker, to show the goal is correct
code: the smallest of Segment Anything's encoders, and small ones with other settings.

    uvx --python 3.12 --with torch --with jaxtyping --with beartype \\
        python examples/goal/run_sam.py
"""

import sys
from pathlib import Path

import torch
from jaxtyping import install_import_hook

sys.path.insert(0, str(Path(__file__).parent))
with install_import_hook("sam", "beartype.beartype"):
    import sam as S


@torch.no_grad()
def encode(model: S.ImageEncoderViT, out: int, side: int):
    size = model.img_size
    assert model(torch.rand(1, 3, size, size)).shape == (1, out, side, side)


encode(S.sam_vit_b(), 256, 64)
print("sam_vit_b: ok")

SMALL = dict(img_size=64, patch_size=8, embed_dim=12, depth=3, num_heads=2, out_chans=6)
for kw in [
    dict(),
    # windows of 3 and 5 don't divide the 8 patches, so they're padded
    dict(use_rel_pos=True, window_size=3, global_attn_indexes=(1,)),
    dict(use_abs_pos=False, window_size=5),
    dict(use_rel_pos=True, window_size=4, mlp_ratio=2.5, qkv_bias=False),
]:
    encode(S.ImageEncoderViT(**{**SMALL, **kw}), 6, 8)
print("other settings: ok")

x = torch.rand(2, 7, 10, 3)
windows, pad_hw = S.window_partition(x, 4)
assert torch.equal(S.window_unpartition(windows, 4, pad_hw, (7, 10)), x)
print("window_unpartition undoes window_partition: ok")

for name, bad in [
    ("an image of another size", lambda: S.sam_vit_b()(torch.rand(1, 3, 512, 512))),
    ("the size before it's padded", lambda: S.window_unpartition(windows, 4, (7, 10), (7, 10))),
]:
    try:
        bad()
    except Exception as e:
        print(f"{name} fails: {type(e).__name__}")
    else:
        raise AssertionError(name)
