# Modules made in functions

**Gap:** a function that makes a network and calls it, as tests and scripts do. It was an error: "a module can only be created in `__init__`".

```python
def check_small() -> None:
    net = Net(64, 10).to("cuda")
    with torch.no_grad():
        y = net(torch.randn(2, 63))
```

```
in check_small, `y = net(torch.randn(2, 63))`: Net.forward: Could not type check: parameter x (array[b, d_in], given array of shape [2, 63]): expected d_in = 64, got 63
```

## Decisions

- **A module is its sizes.** `net = Net(64, d)` calls the constructor, and gives each of its ints a name in the function, `net.d_out`. Its methods are called with those, as an
  attribute's are. If `d` changes afterwards, the network doesn't.
- **Any module will do:** one of the file's, one of torch's, what a function like `resnet18()` makes, or an `nn.Sequential` of new ones. It can be given a second
  name, or be called at once: `nn.Linear(3, 4)(x)`.
- **`net.eval()`, `net.train()`, `net.to(...)`, `net.cuda()`, `net.cpu()`, `net.float()` and `net.requires_grad_()` give the same module**, unless its class defines them. A function that
  makes a module may call them before it returns it.
- **If branches make different modules, what follows is checked after each.** At most four `if`s in a function can do so. If they make modules of the same class and sizes,
  written the same way, it's checked once.
- A loop may make a module for itself. One that it makes isn't known after it, and it can't replace one from before it.

`len(x)` didn't work for an array either, and does now. It's the first size of an array, and the number of dims of a shape.

## Results

- `swin_tiny()`, `sam_vit_b()` and `resnet18(num_classes=10)` can be made and called in a function. An image of the wrong size, or a wrong number of classes, is an error there.
- `tests/fuzz_asserts.py` also makes functions that make modules, rename them, swap them in branches, and call them in loops. In 64,000 calls, 16,000 of them of
  such functions, none that runs is reported.
- Lean confirms them with no change to it: they're calls with ints.

## Limitations

- `GPT(GPTConfig(n_layer=2))` wasn't supported, since a config couldn't be made in a function. It is since [docs/52](52-configs-made-in-functions.md).
- Neither are optimizers, so a training step isn't checked. (Now it is: [docs/53](53-training-steps.md).)
- An `nn.ModuleList`, or an `nn.Sequential` with `*[... for _ in range(n)]`, can only be made in `__init__`.
- A layer that `forward` makes each time it's called is accepted if the shapes are right. It's usually a mistake, since it's never trained.
- `len(xs)` is only known for a list of arrays that's appended to, and not for `xs = [x, y]` alone.
