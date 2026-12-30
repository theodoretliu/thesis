# Networks whose methods say no shapes

**Gap:** a call to a method without annotations wasn't checked, so in a plain script the most common mistake was missed:

```python
class Net(nn.Module):
    def __init__(self):
        super(Net, self).__init__()
        self.conv = nn.Conv2d(3, 8, 3)
        self.out = nn.Linear(8 * 13 * 13, 10)

    def forward(self, x):
        x = F.max_pool2d(F.relu(self.conv(x)), 2)
        return self.out(torch.flatten(x, 1))

Net()(torch.randn(4, 3, 32, 32))  # expected in_features = 1352, got 1800
```

## How

As with functions ([57-followed-calls.md](57-followed-calls.md)), a call shows what the method takes. So its body is translated where it's called, in front of the statement with the call (`frontend/shapecheck/methods.py`).

- **`self`** is the network that it's called on, so its layers have the sizes that its constructor gave them there. Other networks in it, an `nn.Sequential`, an `nn.ModuleList` and other methods are followed the same way.
- **`self.training`** isn't known, so both branches are checked.
- **From anywhere:** the top level, a function that's followed, and a function or method that does say its shapes.
- **An error** is given at its line in the method, which is named: `in Net.forward`.

What a method gives isn't known after an error in it, or if it can't be followed: it calls itself, is a generator, returns from inside a loop, or is called in a part of an expression that may not run. The note says which. In a function with shapes, that's an error, as before.

The core, the IR and the proofs are the same.

## Results

Random networks, run in PyTorch in training and in evaluation mode:

| Called from | Programs | Fail, and accepted | Work, and rejected |
| --- | --- | --- | --- |
| the top level | 1,200 | 13 | 0 |
| functions and modules with shapes | 1,200 | 0 | 11 |

The 13 call `backward()` on something without a gradient, which isn't about shapes. The 11 are older limits: `view` after `.T.T`, `.T` of an array with three dimensions, and an attribute that's assigned twice.

**It doesn't reach the real scripts yet.** Of the 78 networks in the 114 scripts of [69-plain-scripts.md](69-plain-scripts.md), none is followed, and as many of their functions are checked as before. None of the scripts is rejected.

- 28 have a constructor with parameters without type hints.
- 19 aren't made in the file that they're in.
- 31 have a constructor that isn't in the way. What stops many of them is their input, such as a loop over a loader of `torchvision.datasets.MNIST`, or how they're made.

So those are next: constructors without type hints, and the datasets that everyone uses.
