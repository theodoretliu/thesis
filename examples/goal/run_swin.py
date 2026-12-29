"""Run swin.py under jaxtyping's runtime checker, to show the goal is correct
code: the networks of the paper, and small ones with other settings.

    uvx --python 3.12 --with torch --with jaxtyping --with beartype \\
        python examples/goal/run_swin.py
"""

import sys
from pathlib import Path

import torch
from jaxtyping import install_import_hook

sys.path.insert(0, str(Path(__file__).parent))
with install_import_hook("swin", "beartype.beartype"):
    import swin as S


@torch.no_grad()
def classify(model: S.SwinTransformer, h: int, w: int, classes: int, train: bool = False):
    model.train(train)
    assert model(torch.rand(2, model.patch_embed.in_chans, h, w)).shape == (2, classes)


classify(S.swin_tiny(), 224, 224, 1000)
classify(S.swin_tiny(10), 224, 224, 10, train=True)
print("swin_tiny: ok")
classify(S.swin_base_384(), 384, 384, 1000)
print("swin_base_384: ok")

SMALL = dict(embed_dim=12, depths=(2, 3), num_heads=(2, 3), window_size=4)
for h, w, classes, kw in [
    (32, 64, 5, dict(ape=True, qk_scale=0.5)),
    (32, 32, 24, dict(num_classes=0, patch_norm=False)),
    (16, 64, 5, dict(patch_size=(2, 4), in_chans=1, qkv_bias=False, mlp_ratio=2.5)),
    # the second layer has fewer patches than a window
    (16, 16, 5, dict(drop_path_rate=0.0)),
]:
    model = S.SwinTransformer(img_size=(h, w), **{**SMALL, "num_classes": classes, **kw})
    classify(model, h, w, classes, train=True)
print("other settings: ok")

for name, bad in [
    ("an image of another size", lambda: classify(S.swin_tiny(), 256, 256, 1000)),
    ("patches that windows don't divide", lambda: S.swin_tiny().__class__(img_size=(240, 240))),
    ("heads that don't divide the width", lambda: S.WindowAttention(10, (2, 2), 3)),
]:
    try:
        bad()
    except Exception as e:
        print(f"{name} fails: {type(e).__name__}")
    else:
        raise AssertionError(name)
