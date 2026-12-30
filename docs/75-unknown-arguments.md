# Networks whose constructors need arguments

**Gap:** [74-unrun-networks.md](74-unrun-networks.md) tries networks that nothing in a file runs, if they can be made without arguments. Most can't, and this was `ok (0 functions checked)`:

```python
class Net(nn.Module):
    def __init__(self, input_size, hidden_size, num_classes):
        super().__init__()
        self.a = nn.Linear(input_size, 2 * hidden_size)
        self.b = nn.Linear(hidden_size, num_classes)

    def forward(self, x):
        return self.b(torch.relu(self.a(x)))
```

It's wrong for all arguments. But if `self.a` gave `input_size` features, it would work for anyone who passes the same number twice, so that's not an error.

## How

**Numbers that stand for any.** `build.py` runs the constructor on numbers that we choose, so its loops and tests are decided. Each number also has the code that computes it (`Size`), so the layer above is `nn.Linear(input_size, 2 * hidden_size)` in the class that's left, and not `nn.Linear(64, 128)`. In a try, the numbers are only assumed: `assert hidden_size == 64`.

`unrun.py` makes each network in four ways: with sizes that are all the same or all different, and with 2 or 1 for what its name says is a count, like `num_layers`. `config.dim` is an argument too, for a `config`.

**Whether two sizes always differ.** Two sizes clash if no numbers make them equal, which the solver is asked without what's assumed (`always_differ` in `z3utils.ml`): `2 * h` and `h` do, and `input_size` and `h` don't. It may use what the layers before needed: after `nn.Linear(dim, ...)` took `x`, the last size of `x` is `dim`, or the program wouldn't be there. That finds a wrong layer after `b, t, c = x.shape` in an attention.

It's an error if this happens in each form that the network takes, and in the same line. The message is from checking it again with no numbers assumed:

```
in Net.forward, for any arguments and input, `return self.b(torch.relu(self.a(x)))`: ...
expected in_features = hidden_size, got 2 * hidden_size
```

## Results

Random networks with arguments (linear, convolutional, recurrent, residual and attention, some with a `config`), each run in PyTorch with up to 400 choices of arguments:

| Programs | Work, and inputs found | Work, nothing said | Work, and rejected | Never work, and rejected | Never work, nothing said |
| --- | --- | --- | --- | --- | --- |
| 2,400 | 1,979 | 84 | 0 | 273 | 64 |

Those that work and have nothing said need special arguments, like `hidden` being 32.

In [pytorch-cifar](https://github.com/kuangliu/pytorch-cifar), with one layer's first size made 1 too big, all 220 are rejected, from 210. (ShuffleNet's are among them, and that file has an error of its own.) In the 114 scripts of PyTorch's examples and a tutorial, 14 networks are found to have inputs, from 8, like the `Transformer` of the FSDP example and minGPT's `Block`. None is rejected.

## Limitations

- As in 74, an error is a judgement and not a proof, and `confirm` doesn't check it.
- Sizes are at least 1. A network that only runs with `hidden_size=1`, because `hidden_size // 2` features are none, is rejected.
- `x + self.a(x)` with `dim` and `2 * dim` features isn't an error, as it broadcasts if `dim` is 1.
- `q, k, v = y.split(c, dim=2)` where that gives 2 pieces isn't one either, whatever the arguments are.
- Arguments that aren't numbers or a config, like a list of sizes or a class, and networks whose `forward` needs several arrays.
