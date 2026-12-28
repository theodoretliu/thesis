# Goal: check ResNet

**Target:** [`examples/goal/resnet.py`](../examples/goal/resnet.py), torchvision's
[`resnet.py`](https://github.com/pytorch/vision/blob/v0.20.1/torchvision/models/resnet.py) (v0.20.1) with jaxtyping
annotations. The first four goals are sequence models, where a module's attributes are each one constructor call. Here
modules are values. Functions make them, blocks take one as a parameter, the network takes the block's class as a
parameter, and a method called four times by the constructor builds the layers while it changes `self.inplanes`.

It differs from the original as its header says. The one addition that matters: `BasicBlock` and `Bottleneck` assert
what a block without a `downsample` needs (`stride == 1` and as many channels out as in). torchvision leaves that
unsaid, and breaking it is the classic mistake in a hand-written ResNet. The code is under the BSD 3-Clause License
([copy](../examples/goal/TORCHVISION-LICENSE)).

The spec is correct code. `examples/goal/run_resnet.py` runs it under jaxtyping's runtime checker for both blocks,
ResNeXt, a wide ResNet and dilation in place of strides, on images down to 1 by 1. With the same weights it gives the
same logits as torchvision's own models.

```sh
uvx --python 3.12 --with torch --with torchvision --with jaxtyping --with beartype \
    python examples/goal/run_resnet.py
```

`frontend/tests/test_resnet_goal.py` is the spec test, and has a ratchet over the functions that check.

## What's missing

| Gap | Where |
|---|---|
| G1. functions that make and return a module (`-> nn.Conv2d`, `-> ResNet`) | `conv3x3`, `resnet50` |
| G2. a class attribute with a value: `expansion: int = 4`, `block.expansion` | both blocks |
| G3. a class as a parameter: `Type[nn.BatchNorm2d]`, `Type[Union[BasicBlock, Bottleneck]]` | everywhere |
| G4. a module as a constructor's parameter, which may be None: `downsample` | both blocks |
| G5. `BatchNorm2d`, `MaxPool2d`, `AdaptiveAvgPool2d`; a stub module's own ints (`self.bn2.num_features`) | everywhere |
| G6. an assert that a constructor call breaks | both blocks |
| G7. `nn.Sequential(a, b)` and `nn.Sequential(*layers)`, whose shapes are its modules' composed | `_make_layer` |
| G8. a constructor that calls a method, which reads and assigns `self`'s attributes | `ResNet.__init__` |
| G9. a list of ints or bools as a parameter: `layers[0]`, `replace_stride_with_dilation` | `ResNet.__init__` |
| G10. loops over `self.modules()` that initialize weights | `ResNet.__init__` |

## Milestones

| Milestone | Gaps |
|---|---|
| 1. The blocks ([36-resnet.md](36-resnet.md), done) | G1–G6 |
| 2. `nn.Sequential` ([35-sequential.md](35-sequential.md), done) | G7 |
| 3. The network ([36-resnet.md](36-resnet.md), done) | G8–G10 |
