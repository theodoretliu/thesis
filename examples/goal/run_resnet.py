"""Run resnet.py under jaxtyping's runtime checker, to show the goal is correct
code: both kinds of block, ResNeXt and wide ResNets, dilation in place of
strides, small and odd image sizes, and against torchvision itself.

    uvx --python 3.12 --with torch --with torchvision --with jaxtyping \
        --with beartype python examples/goal/run_resnet.py
"""

import sys
from pathlib import Path

import torch
import torch.nn as nn
import torchvision
from jaxtyping import install_import_hook

sys.path.insert(0, str(Path(__file__).parent))
with install_import_hook("resnet", "beartype.beartype"):
    import resnet as R


@torch.no_grad()
def run(model: nn.Module, sizes, classes: int):
    model.eval()
    for b, h, w in sizes:
        assert model(torch.rand(b, 3, h, w)).shape == (b, classes)


SIZES = [(2, 64, 64), (1, 33, 47), (1, 1, 1)]
for name in ["resnet18", "resnet50", "resnext50_32x4d", "wide_resnet50_2"]:
    model = getattr(R, name)(num_classes=10)
    run(model, SIZES, 10)
    # the same weights in torchvision's own model give the same answer
    theirs = getattr(torchvision.models, name)(num_classes=10)
    theirs.load_state_dict(model.state_dict())
    theirs.eval()
    x = torch.rand(1, 3, 40, 56)
    with torch.no_grad():
        assert torch.allclose(model(x), theirs(x), atol=1e-5)
    print(f"{name}: ok")

for dilate in [[False, False, True], [False, True, True], [True, True, True]]:
    model = R.ResNet(
        R.Bottleneck,
        [1, 2, 1, 1],
        7,
        zero_init_residual=True,
        replace_stride_with_dilation=dilate,
        norm_layer=nn.BatchNorm2d,
    )
    run(model, SIZES, 7)
print("dilation in place of strides: ok")

for bad in [
    lambda: R.BasicBlock(64, 128),  # needs a downsample
    lambda: R.Bottleneck(64, 64),
    lambda: R.BasicBlock(64, 64, 2),
]:
    try:
        bad()
    except AssertionError:
        continue
    raise SystemExit("a block without the downsample it needs was built")
print("blocks without the downsample they need: ok")
