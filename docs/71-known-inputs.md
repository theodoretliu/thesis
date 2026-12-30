# Inputs and constructors of scripts

**Gap:** since [70-followed-networks.md](70-followed-networks.md) a network's `forward` is followed from its calls, but none of the 78 networks in PyTorch's example scripts was. What a script gives its network wasn't known, or what it gave its constructor:

```python
class Net(nn.Module):
    def __init__(self, size, hidden): ...           # no type hints

data = datasets.MNIST("data", transform=transforms.ToTensor())
loader = DataLoader(data, **options)                 # a dict
for i, (images, labels) in enumerate(loader):
    scores = model(images)
```

## How

**Constructors without type hints** (`frontend/shapecheck/hints.py`). A parameter is an `int`, `float` or `bool` if everything that the file gives it is one: numbers, names that are only assigned numbers, `x.shape[1]`, and options of `argparse` with a `type`. This is only for files without jaxtyping.

Such a constructor is checked for every size, and nobody said that it works for all of them. So if it might not, that's a note and not an error, unless it can never work.

**torchvision's datasets** (`frontend/shapecheck/vision.py`). `MNIST`, `FashionMNIST`, `KMNIST`, `CIFAR10`, `CIFAR100`, `FakeData` and `ImageFolder` become classes of the file, with the shape of an item and how many there are. The shape is what the transforms make of the image: `Compose`, `ToTensor`, `Normalize`, `Resize`, `Pad`, `Grayscale`, the crops, and those that keep its size. With another transform, it isn't known.

- `Normalize` with 3 numbers, for images with 1 channel, is an error.
- The options that a loader is given in a dict are put in the call, if the dict can only be changed in ways that don't matter, like `num_workers`.

**Batches.** Only the last can be smaller. In a loop with `enumerate`, batch `i` of `n` items has `min(size, n - i * size)`, so `if i == 0: scores.view(64, 10)` is fine.

**Smaller things:** `torch.accelerator`, `x.data`, `"{}".format(x)`, and `not a and b.is_available()` as a value.

**An `if` at the end of a branch of another** (`checker/src/typing.ml`). Where two branches give arrays with different numbers of dimensions, what follows is checked after each. This wasn't done if nothing follows in the same block, and then what followed the outer `if` failed with `unbound variable y`. Following networks that return early ran into that.

`confirm` couldn't check those derivations either: it joined the inner branches before going on. The rule in Lean now puts what follows after the last command of each branch, `(a; b); c` as `a; (b; c)`, and its case of the soundness proof is a simulation, in which one program is at most a step behind the other (`LaterC.safe`).

## Results

Of the 114 scripts, none is rejected.

| | [docs/69](69-plain-scripts.md) and 70 | Now |
| --- | --- | --- |
| Lines at the top level that are looked at, of 2,574 | 1,089 | 1,497 |
| Functions and methods checked or followed, of 511 | 91 | 106 |
| Networks whose `forward` is followed, of 78 | 0 | 5 |

Random programs, which were also run, with the real transforms of torchvision and images that stand in for the datasets':

| | Programs | Go wrong, and accepted | Work, and rejected |
| --- | --- | --- | --- |
| Training scripts over torchvision's datasets | 2,400 | 0 | 0 |
| Nested `if`s that leave arrays with different numbers of dimensions | 1,600 | 0 | 159 |
| `spec/model/fuzz.py`'s | 18,000 | 0 | not counted |

- Of the 699 scripts that go wrong, 633 are errors, and the other 66 have a note that their loop isn't checked.
- 230 of the nested `if`s are newly accepted, and none is newly rejected. Most of the 159 use `.T` of an array that doesn't have two dimensions, which is an error on purpose.
- `confirm` says yes to 15,380 of the 15,482 functions of `spec/model/fuzz.py` that the checker accepts, and to every function of the new examples.

**The fuzzer had stopped working.** Since conditions changed in the IR on 2026-12-29, the checker crashed on each program of `spec/model/fuzz.py` with one that isn't known, so those weren't tested. It's fixed, a crash is a failure now, and `scripts/test.sh` runs 500 of its programs.

## Limitations

Five of 78 is still few. What stops the others most often:

- `nn.LSTM`, `nn.GRU` and `nn.LSTMCell` aren't known.
- 19 networks are made in another file.
- A constructor that's given a class or a list, like `ResNet(ResidualBlock, [2, 2, 2])`, or reads a global.
- `model.eval()` isn't taken into account: a network that gives other shapes while it's trained is checked for both.
- Data that the script reads by itself, and loops over things that aren't known.
