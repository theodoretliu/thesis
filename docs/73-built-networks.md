# Networks as they're built

**Gap:** most networks without annotations weren't followed, because of their constructors. This is how a ResNet is usually written:

```python
class ResNet(nn.Module):
    def __init__(self, block, num_blocks):
        self.in_planes = 16
        self.layer1 = self._make_layer(block, 16, num_blocks[0], stride=1)
        self.linear = nn.Linear(16 * block.expansion, 10)

    def _make_layer(self, block, planes, num_blocks, stride):
        layers = []
        for stride in [stride] + [1] * (num_blocks - 1):
            layers.append(block(self.in_planes, planes, stride))
            self.in_planes = planes * block.expansion
        return nn.Sequential(*layers)

net = ResNet(BasicBlock, [2, 2])
```

Checking that for every size and every `block` is hopeless without annotations. But the script says what they are.

## How

`frontend/shapecheck/build.py` runs the constructor on what the script gives it. Numbers, strings, lists, dicts and classes are the values they are, so loops, helper functions, methods and tests are simply run. Layers aren't made: one stands for the call that makes it. What's left is a class whose constructor only makes layers, and that's checked like any other:

```python
class ResNet:  # shown as `ResNet(BasicBlock, [2, 2])`
    def __init__(self):
        self.layer1 = nn.Sequential(BasicBlock(16, 16, 1), BasicBlock(16, 16, 1))
        self.linear = nn.Linear(16, 10)
```

In its methods, settings like `self.cfg["depth"]` have their values, and `hasattr(self, "shortcut")` and `getattr(self, "level_%d" % i)` are decided too. Networks that come out alike share one class. So `net(x)` can be followed, as in [70-followed-networks.md](70-followed-networks.md).

It's only done in files that say no shapes, and a constructor that can't be run is left as it was. What isn't known stops it, such as a size that's read from a file.

**Errors in constructors.** Since they're run, what they raise is an error here too: an index that's out of range, a failed `assert`, a `raise`, and a float where a layer takes an int. Not in a `try`, or in a `with` that expects one.

**Lists that change.** A table like `cfgs = {"VGG11": [64, "M", ...]}` is only used if nothing in the file may change it, under any name that it may have there: `other = cfgs` and then `other[...] = ...` counts. The same goes for a setting that something outside of the network assigns, like `net.depth = 3`.

**Methods** (`methods.py`) may now be given a list that's written out, like `self.root([a, b])`, and may call functions without annotations. `int(n * 0.5)` is `n // 2`, and likewise for other fractions with a small power of 2 below, like 0.75.

## Results

`examples/pass/built_networks.py` checks, and `confirm` says yes to all of it. `examples/fail/built_networks.py` has three mistakes that only running the constructors shows.

[pytorch-cifar](https://github.com/kuangliu/pytorch-cifar) has 18 files of well-known networks, without annotations. In each, a function `test` runs one, except in `lenet.py`. With a call to it added:

| | Before | Now |
| --- | --- | --- |
| Files with nothing noted as unchecked | 1 | 16 |
| Files with an error | 0 | 1 |
| One layer's first size made 1 too big: rejected | 17 of 220 | 188 of 220 |

- The error is real: ShuffleNet computes `out_planes/4`, which is a float in Python 3, and `nn.Conv2d` takes an int.
- The 32 that are still accepted are in classes that the file's `test` never makes, such as ResNet's `Bottleneck`, which only ResNet50 and larger ones use.

Random networks (residual blocks, tables of layers, lists of sizes, blocks in a loop), compared with running them in PyTorch:

| Programs | Work | Go wrong, and accepted | Work, and rejected | Not decided |
| --- | --- | --- | --- | --- |
| 2,800 | 2,199 | 0 | 0 | 0 |

In the 114 scripts of PyTorch's examples and a tutorial, 10 of 78 networks are followed, from 8, and still none is rejected. Most of the others are given inputs whose sizes aren't known.

## Limitations

- A network that's never given an input is only checked for what its constructor raises, and for each layer by itself.
- Networks that are made in the constructor of something that isn't a network, like a `Trainer`.
- A constructor with `try` or `with`, and classes with several bases, or with a base from another library.
- A `global` statement anywhere in the file turns this off.
