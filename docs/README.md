# Closing the type-system gaps in the shape checker

This branch patches the existing OCaml checker (`checker/src/typing.ml`) one gap at a time. Each step
adds tests to `checker/test/test_gaps.ml` and has a progress note here.

- [00-evaluation.md](00-evaluation.md): evaluation of `main` and the recommendation to solidify first.
- [09-future-work.md](09-future-work.md): remaining work, including checking variadic function bodies.

## A jaxtyping frontend that hands off to the OCaml core

Step 9 connects the checker to real Python. The frontend (`frontend/`, see its
[README](../frontend/README.md)) reads ordinary jaxtyping-annotated files (`Float[Tensor, "*batch d"]`),
translates the supported subset to the checker's IR as JSON, and runs the OCaml CLI (`checker/bin`) on it.

```sh
(cd checker && dune build)
cd frontend && python -m shapecheck ../examples/pass/*.py
```

End-to-end tests are `examples/pass/*.py` and `examples/fail/*.py`. Each fail file has `# expect-error:`
lines. Remaining frontend work is in [09-future-work.md § Frontend](09-future-work.md#frontend).

**The first goal** was to check the Transformer from "Attention Is All You Need",
[`examples/goal/transformer.py`](../examples/goal/transformer.py). The gaps, the decisions they need, and an
order of attack are in [12-transformer-goal.md](12-transformer-goal.md). `frontend/tests/test_goal.py` is the
spec, and all 24 of its functions and methods check.

**The second goal** was to check nanoGPT, Karpathy's GPT-2 `model.py`, as
[`examples/goal/gpt.py`](../examples/goal/gpt.py). The gaps, decisions and milestones are in
[17-nanogpt-goal.md](17-nanogpt-goal.md). `frontend/tests/test_gpt_goal.py` is the spec, and all 11 of its
methods check.

**The third goal** is to check Llama 3, Meta's reference `model.py` and its decoding loop, as
[`examples/goal/llama.py`](../examples/goal/llama.py). The gaps and milestones are in
[23-llama-goal.md](23-llama-goal.md), and `frontend/tests/test_llama_goal.py` is the spec.

| Step | Gap | Status | Note |
|---|---|---|---|
| 0 | Solidify: bugs on `main` | done | [01-solidify.md](01-solidify.md) |
| 1 | Type-level arithmetic (`-`, `//`) | done | [02-arithmetic.md](02-arithmetic.md) |
| 2 | Values in types (`SymInt`, `IntExpr`, computed axes) | done | [03-values-in-types.md](03-values-in-types.md) |
| 3 | Broadcast result shapes (`Broadcasted`) | done | [04-broadcasting.md](04-broadcasting.md) |
| 4 | List functions (`Permute`, `SetAt`, `InsertAt`), `Literal` flags, overloads | done | [05-list-functions.md](05-list-functions.md) |
| 5 | `Prod`/`Rank` (reshape, flatten), refinements, existentials | done | [06-refinements.md](06-refinements.md) |
| 6 | Readable diagnostics | done | [07-diagnostics.md](07-diagnostics.md) |
| 7 | Symbolic variadic arguments (function bodies, `Any`) | done | [08-symbolic-variadics.md](08-symbolic-variadics.md) |
| 8 | Checking whole function bodies, rank-guided unfolding | done | [10-function-bodies.md](10-function-bodies.md) |
| 9 | A jaxtyping frontend (Python → JSON IR → OCaml CLI) | done | [11-frontend.md](11-frontend.md) |
| goal | Check the Transformer ("Attention Is All You Need") | done, 24 of 24 | [12-transformer-goal.md](12-transformer-goal.md) |
| goal 1 | Free functions: int params as dims, inferred preconditions, `-1`, tuples, `x.size(i)` | done | [13-free-functions.md](13-free-functions.md) |
| goal 2 | Modules: methods take their instance's constructor ints, class invariants | done | [14-modules.md](14-modules.md) |
| goal 3 | Attention: `Optional` checked per case, asserts, `*#b`/`#q` broadcasting, `transpose(i, j)` | done | [15-attention.md](15-attention.md) |
| goal 4 | Stacks and encodings: `nn.ModuleList` loops, declared attributes and weight tying, slices | done | [16-stacks.md](16-stacks.md) |
| nanoGPT | Check nanoGPT's `model.py` (GPT-2) | done, 11 of 11 | [17-nanogpt-goal.md](17-nanogpt-goal.md) |
| nanoGPT 1 | Configs: a dataclass's int fields are instance dims | done | [18-configs.md](18-configs.md) |
| nanoGPT 2 | Flags: a case per value of each `bool` a module tests, `Optional` in stubs, `x.shape` | done | [19-flags.md](19-flags.md) |
| nanoGPT 3 | Causal attention: `x.size()`, `split`, attributes per case, `self.training`, inferred `t <= block_size` | done | [20-causal-attention.md](20-causal-attention.md) |
| nanoGPT 4 | The model: `nn.ModuleDict`, int and list indexing, `Optional` and `#t` in return types, `device` and `dtype` | done | [21-the-model.md](21-the-model.md) |
| nanoGPT 5 | Generation: loops over a `range` that grow a dim, run-time conditionals, `cat`, `topk`, masks | done | [22-generation.md](22-generation.md) |
| Llama | Check Llama 3's `model.py` and decoding loop | done | [23-llama-goal.md](23-llama-goal.md) |
| Llama 1 | Shapes as values, `{expr}` dims, inferred divisibility, `expand` | done | [24-shapes-as-values.md](24-shapes-as-values.md) |
| Llama 2 | `if` statements decided at run time, early returns, `raise` | done | [25-run-time-ifs.md](25-run-time-ifs.md) |
| Llama 3 | Settings that may be `None`, constructor locals, `int(...)` of a float | done | [26-optional-settings.md](26-optional-settings.md) |
| Llama 4 | The key/value cache: attributes that methods assign, inferred `start + n <= max_len` | done | [27-the-cache.md](27-the-cache.md) |
| Llama 5 | The model: `nn.ModuleList` filled by `append`, modules that know their index, `enumerate` | done | [28-the-llama-model.md](28-the-llama-model.md) |
| Llama 6 | Decoding: a first iteration unlike the others, `break`, writes in place, arrays from lists | done | [29-decoding.md](29-decoding.md) |
| Mamba | Check mamba-minimal: einops, lists of arrays, settings worked out by a dataclass | done | [30-mamba-goal.md](30-mamba-goal.md) |
| Mamba 1 | einops patterns and einsum equations as signatures; cancelling factors in `//` | done | [31-einops.md](31-einops.md) |
| Mamba 2 | Lists that a loop appends arrays to; `split` by sizes; `Conv1d` and `Conv2d` modules | done | [32-lists-of-arrays.md](32-lists-of-arrays.md) |
| Mamba 3 | Fields that `__post_init__` works out; `with torch.no_grad()`, `model.eval()`; `topk`'s bound inferred | done | [33-post-init.md](33-post-init.md) |
| ResNet | Check torchvision's ResNet: modules as values, `nn.Sequential`, a constructor that calls methods | done | [34-resnet-goal.md](34-resnet-goal.md) |
| proof | Derivations, and a second checker for them that's proved right in Lean | done | [38-derivations.md](38-derivations.md) |
| edits | Layers that are only made when a setting is on | done | [39-optional-layers.md](39-optional-layers.md) |
| edits | Comprehensions that make lists of arrays, reductions over several dims, more stubs | done | [40-comprehensions.md](40-comprehensions.md) |
| U-Net | Check latent diffusion's U-Net and autoencoder: lists of different modules, a stack of arrays | done | [41-unet-goal.md](41-unet-goal.md) |
| U-Net 1 | Classes specialised to values, methods unrolled, sizes that depend on settings | done | [42-structure.md](42-structure.md) |
| edits | Arrays of ints and masks as indices, and which an array is | done | [43-indexing.md](43-indexing.md) |
| Swin | Check Swin Transformer: sizes as pairs, windows, structure that depends on floats | done, 22 of 22 | [44-swin-goal.md](44-swin-goal.md) |
| edits | A call that breaks what the function asserts is an error | done | [45-asserts-at-calls.md](45-asserts-at-calls.md) |
| edits | So is one that breaks what the functions it calls assert | done | [46-asserts-through-calls.md](46-asserts-through-calls.md) |
| harder tasks | Padding a size to a multiple of an int | done | [47-padding.md](47-padding.md) |
| SAM | Check Segment Anything's image encoder: pairs as parameters, and what the ints that a function returns are | done, 19 of 19 | [48-sam-goal.md](48-sam-goal.md) |
| edits | Check `forward` for the networks that a file makes, and pass on what only one case of a function asserts | done | [49-networks-and-cases.md](49-networks-and-cases.md) |
| edits | An assert that can't hold, given the ones before it, is an error | done | [50-asserts-that-fail.md](50-asserts-that-fail.md) |
| scripts | A function may make a module and call it, as tests do | done | [51-modules-made-in-functions.md](51-modules-made-in-functions.md) |
| scripts | A function may make a config, and asserts pass through lists of layers | done | [52-configs-made-in-functions.md](52-configs-made-in-functions.md) |
| scripts | Training steps: optimizers, losses, random batches, and locals used after a loop | done | [53-training-steps.md](53-training-steps.md) |
| scripts | Code at the top level of a file, without the statements that aren't supported | done | [54-top-level-code.md](54-top-level-code.md) |
| scripts | `main()`, the arguments of a script, and batches from a `DataLoader` | done | [55-arguments-and-loaders.md](55-arguments-and-loaders.md) |
| scripts | Classes of datasets, and the batches of their items | done | [56-dataset-classes.md](56-dataset-classes.md) |
| scripts | Functions without annotations, checked where the top level calls them | done | [57-followed-calls.md](57-followed-calls.md) |
| scripts | Names that are read after the loop that assigns them | done | [58-after-loops.md](58-after-loops.md) |
| scripts | Functions without annotations that return early | done | [59-early-returns.md](59-early-returns.md) |
| scripts | Token ids, positions and labels that are too large | done | [60-values.md](60-values.md) |
| scripts | Batches taken with `range(0, n, batch_size)`, and lists of what's made of them | done | [61-batches-by-hand.md](61-batches-by-hand.md) |
| scripts | Uses that can't work for what a name holds, and names that PyTorch doesn't have | done | [62-kinds.md](62-kinds.md) |
| scripts | Dtypes that PyTorch refuses, such as `mean` of bools | done | [63-dtypes.md](63-dtypes.md) |
| scripts | `x[mask]` and `y[mask]` have as many rows | done | [64-same-masks.md](64-same-masks.md) |
| scripts | 337 calls that model code makes, and other names for the same function | done | [65-more-calls.md](65-more-calls.md) |
| scripts | Dtypes through attributes, datasets, lists of networks and results | done | [66-followed-dtypes.md](66-followed-dtypes.md) |
| scripts | The dtype of a converted network, and mistakes in a `try` | done | [67-converted-networks.md](67-converted-networks.md) |
| scripts | Shapes in a `try` | done | [68-tries.md](68-tries.md) |
| scripts | PyTorch's own example scripts aren't rejected | done | [69-plain-scripts.md](69-plain-scripts.md) |
| scripts | Networks whose methods say no shapes are followed | done | [70-followed-networks.md](70-followed-networks.md) |
| scripts | torchvision's datasets, and constructors without type hints | done | [71-known-inputs.md](71-known-inputs.md) |
| scripts | Recurrent layers, with tuples of arrays as arguments | done | [72-recurrent-layers.md](72-recurrent-layers.md) |
| scripts | Networks whose constructors loop, call methods, and take classes and lists | done | [73-built-networks.md](73-built-networks.md) |
| scripts | Networks that nothing in the file runs | done | [74-unrun-networks.md](74-unrun-networks.md) |
| scripts | Networks whose constructors need arguments, for any of them | done | [75-unknown-arguments.md](75-unknown-arguments.md) |

## Scorecard after steps 0–9

| Gap | `main` | Now |
|---|---|---|
| Type-level arithmetic | `+ *` (and `Int` inside crashed) | `+ - * //`, `Prod`, `Rank`, well-definedness proofs |
| Type-level functions | `Drop`, `Keep` | + `Permute`, `SetAt`, `InsertAt`, `Broadcasted` |
| One variadic per param list | already solved | unchanged |
| Two variadics under broadcasting | check only | result shapes (`Broadcasted`), batched matmul |
| Values in types | none (spec'd param refs unimplemented) | `SymInt`, `IntExpr`, param refs, refinements, existentials |
| Axis/flag args | literal axes | determined symbolic axes, `Literal` flags, overloads, `keepdim` |
| `Any` leaks | args needed a known number of dims | list variables; `Any = [*fresh]` is used soundly or rejected |
| Unreadable diagnostics | "Could not type check" | parameter, signature, shape, and the specific expectation |
| Function bodies | not checked | checked once for every caller (rigid variadics, `requires`/`ensures`) |
| Python input | none | jaxtyping-annotated files, torch stubs, `file:line` diagnostics |

Step 8 adds the body checker (`check_fundef`) and closes the smaller variadic gaps (unfolding, the
empty-list axiom, 1s broadcasting against list variables).

Not attempted: general list unification, `while` loops, and dtypes. Classes (`nn.Module`) came
with the Transformer goal ([14-modules.md](14-modules.md)). [09-future-work.md](09-future-work.md) lists all remaining work in order,
including the design for checking the bodies of variadic functions.

Run everything with:

```sh
cd checker
eval $(opam env --switch=. --set-switch)   # only if the opam shell hook isn't active
dune test --force
cd ../frontend
python -m unittest discover -s tests -t .
```
