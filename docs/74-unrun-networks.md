# Networks that nothing runs

**Gap:** a `model.py` often only defines networks, and another file runs them. Nothing in it says what they're given, so their methods weren't checked, and neither was a class like ResNet's `Bottleneck` if the file's own test only runs ResNet18:

```python
class Net(nn.Module):
    def __init__(self):
        super().__init__()
        self.conv = nn.Conv2d(3, 32, 3)
        self.fc = nn.Linear(64, 10)

    def forward(self, x):
        return self.fc(self.conv(x).mean((2, 3)))  # 32 features, not 64
```

That's wrong for every `x`. But a network that fails on the inputs we think of may work on others, and rejecting it then would be a false alarm.

## How

`frontend/shapecheck/unrun.py` makes the network with its defaults and tries `forward` on several inputs, chosen from the layers that it has: images with 3 channels for an `nn.Conv2d(3, ...)`, tokens for an `nn.Embedding`, and so on. Images are first of any size that's a multiple of 32, and then of ten usual sizes, like 32 by 32.

- If one of them checks, the network is fine: `ok (1 function checked, and there are inputs for LeNet)`.
- If none does, the try that got the furthest decides. It's an error if it ended where two sizes differ that are both the network's own, like 32 and 64 above: `in Net.forward, for any input, ...`.
- Otherwise nothing is said. A LeNet for images of 48 by 48 fails on all that's tried, but the size that doesn't fit comes from the image.

**Whose size it is.** The checker decides that (`Fixed` in `typing.ml`): both sizes must be numbers by how they're computed, without using what's assumed of the input. This is easy to get wrong. On images of 16 by 16, a LeNet's `x.view(b, -1)` gives 16 * 1 * 1 features, and the 1s are only due to the 16. So sizes that were simplified with an assumption are marked (`relative` in `z3utils.ml`) and never count as numbers. An assertion in a stub doesn't count either, since some ask for more than PyTorch does: `chunk(3)` of 26 features works, and gives pieces of 9, 9 and 8.

The checker's JSON has this as `always`, with `steps`, how many statements it reached.

## Results

`examples/pass/unrun_networks.py` and `examples/fail/unrun_networks.py` have networks for images, tokens and vectors.

Random networks that nothing runs, compared with running them in PyTorch on up to 13 inputs each:

| Programs | Work, and accepted | Work, and rejected | Never work, and rejected | Never work, and accepted |
| --- | --- | --- | --- | --- |
| 2,400 | 1,932 | 0 | 433 | 35 |

The 35 are mostly networks whose first linear layer doesn't fit the image sizes that were run: for some other size they may work. An earlier round found the false alarm with `chunk`.

In [pytorch-cifar](https://github.com/kuangliu/pytorch-cifar), with one layer's first size made 1 too big, 210 of 220 are rejected, from 188 in [73-built-networks.md](73-built-networks.md). The unchanged files give what they gave. In the 114 scripts of PyTorch's examples and a tutorial, none is rejected.

## Limitations

- That an error is there for any input is a judgement and not a proof. The sizes are the network's own on the way that the try took, but a `forward` that tests its input could take another way. `confirm` doesn't check these tries.
- "There are inputs for it" says that it works on some input, and not which ones it needs.
- Only networks whose `forward` needs one array, and whose constructor has defaults for all that it needs. So not `GPT(config)`.
- Up to 12 networks in a file, and one for each new set of classes: ResNet50, but not ResNet101, which has the same layers.
- It takes time in files with large networks: pytorch-cifar's `resnet.py` takes 3.4 s, from 0.5 s, and its `lenet.py` 0.3 s, from 0.2 s.
