# ResNet milestones 1 and 3: modules made of what they're given

**Gap:** a constructor that takes a class, a module that may be None, or a list, and that builds its layers in a
method which changes `self` as it goes ([34-resnet-goal.md](34-resnet-goal.md), G1–G6 and G8–G10):

```python
def _make_layer(self, block, planes, blocks, stride=1, dilate=False) -> nn.Sequential:
    downsample = None
    ...
    if stride != 1 or self.inplanes != planes * block.expansion:
        downsample = nn.Sequential(conv1x1(self.inplanes, planes * block.expansion, stride), ...)
    layers = [block(self.inplanes, planes, stride, downsample, ...)]
    self.inplanes = planes * block.expansion
    for _ in range(1, blocks):
        layers.append(block(self.inplanes, planes, ...))
    return nn.Sequential(*layers)
```

With this, all 14 targets of `examples/goal/resnet.py` check, in about 4 seconds.

## The constructor is run before anything is checked

None of that is left once the constructor has run. A ResNet is then some modules, whose sizes are arithmetic on the ints
it was given. So `frontend/shapecheck/specialise.py` runs `__init__` on symbols. An int stands for itself. What has a
few possible values is a choice, and `__init__` is run for each:

- the class that a `Type[Union[BasicBlock, Bottleneck]]` parameter is,
- whether an `Optional` parameter is None,
- a bool, or an entry of a list of bools, that decides an `if`.

Each run leaves an ordinary class, a *specialisation* like `BasicBlock[downsample=None]`:

```python
self.layer1 = nn.Sequential(
    BasicBlock[downsample=None](inplanes=64, planes=64, stride=1, ...),
    *[BasicBlock[downsample=None](inplanes=64, planes=64, ...) for _ in range(1, layers[0])],
)
```

Calls to the class go to the specialisation that their arguments select. The step only rewrites the program. What it
leaves goes through the same checks as any other class, so the core has no new rules. A function passes if all of its
specialisations do, and a message that several of them share is reported once.

An `if` on the value of an int that isn't known has no specialisation, and is an error. So is a list that gets a second
name, since the run doesn't track which lists are the same one. A loop whose iterations are alike becomes
`*[... for _ in range(n)]`. One whose iterations differ is unrolled if its range is known, and is an error if not.

## A module as a parameter

`downsample: Optional[Callable[[Float[Tensor, "b inplanes h w"]], Float[Tensor, "b planes h//s w//s"]]] = None`
is a contract. Where the block calls `self.downsample(x)`, the annotation says what it gets. Where a block is made,
the module it's given is checked against the annotation for an argument of any size. "Any size" is at least 1 in each
of the dims that the annotation introduces: a convolution rejects an empty image, and an annotation can't say so. The
call therefore requires those dims to be at least 1.

## Also new

- What a specialised constructor asserts, and each `if ...: raise`, is evaluated at the call. `BasicBlock(64, 128)`
  is an error where it's written, and `ResNet(BasicBlock, ..., groups=2)` is one in the caller.
- `int(planes * (base_width / 64.0))` is `planes * base_width // 64`: dividing a float by a power of 2 is exact.
- A loop over `self.modules()` and an `if` that only set weights in place are skipped, with a note.

## Tests

- `Specialised` in `frontend/tests/test_checks.py`, `examples/pass/blocks.py`, which also runs under the runtime
  checker, and `examples/fail/blocks.py`.
- 63 mutants of `resnet.py`, each one edit away from it: a wrong width, stride, padding, order or assert. Each was
  checked, and also run in torch under the runtime checker, on ten networks with three image sizes. All 48 that fail
  when run are rejected, and the 10 that check all run. The other 5 are rejected but run. Each has a block that's wrong
  for some arguments (four have a weaker assert, and one a wrong `expansion`), but none of the ten networks uses those.

## Limitations

- An ordinary class that makes a specialised one assumes what it asserts, and doesn't report it. With
  `self.m = Block(n, 3)` in `N`, where `Block` asserts that its ints are equal, `N(5)` checks and then fails its
  assert when run. The same was true of plain classes before this.
- `int(p * (n / 64))` may be required to divide exactly, where rounding down would do.
- A function parameter takes one array, and must be given a new module, written in the call or built by the
  constructor. The class can't also take a config.
- A class with more than 64 specialisations isn't supported.
- A parameter annotated with a specialised class (`m: ResNet`) in a function isn't supported.
