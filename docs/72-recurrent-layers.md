# Recurrent layers

**Gap:** `nn.LSTM`, `nn.GRU`, `nn.RNN` and their cells weren't known, and couldn't be stated. An LSTM's state is a tuple of two arrays, as an argument and in a result:

```python
State = tuple[Float[Tensor, "b h"], Float[Tensor, "b h"]]

def forward(self, words: Int[Tensor, "b t"], state: State) -> tuple[Float[Tensor, "b h"], State]:
    for i in range(words.size(1)):
        state = self.cell(self.embed(words[:, i]), state)
    out, (h, c) = self.rnn(self.embed(words))
```

## How

**The layers** are stubs (`frontend/stubs/torch/nn/__init__.pyi`). `batch_first` and `bidirectional` are 0 or 1 in them, so one signature has every case:

- The output has the input's first two dimensions in either order, and then `(1+bidirectional)*hidden_size`.
- The batch is `batch_first*n+(1-batch_first)*m`, which only the state's shape needs.

PyTorch broadcasts nothing here, so states must have those exact sizes. There has to be a time step, which is inferred, like other bounds: `Net.forward requires t >= 1`.

**Tuples of arrays as parameters.** Those of functions with annotations are now passed as one array each, as tuples of ints were. An argument may be written out, or be a name or a call, which is unpacked before the call. In stubs, that's only where every overload takes as many arrays, so not for `torch.cat`.

**Nested unpacking** (`frontend/shapecheck/nested.py`): `out, (h, c) = e` is two statements.

**Named types** (`frontend/shapecheck/typenames.py`): `State` is replaced by what it names, if it's assigned once at the top level. The dimensions belong to each function that uses it, as in jaxtyping.

**In the core** (`checker/src/typing.ml`), a caller could only infer `n >= 1` for a function that says that of a name. Now it can if what the function says comes down to a name in this call, as `batch_first*n+(1-batch_first)*m >= 1` does where `batch_first` is 1. `confirm` needed no change.

`Dropout2d` also takes arrays that aren't images now, as PyTorch does with a warning. `Dropout3d` and `F.dropout2d` are new.

## Results

`examples/pass/recurrent.py` checks, and `confirm` says yes to all of it. `examples/fail/recurrent.py` has three common mistakes: a bidirectional layer that's given one state, `batch_first` left out, and an LSTM cell that's given only one of its two arrays.

Random networks with these layers, compared with running them:

| | Programs | Go wrong, and accepted | Work, and rejected |
| --- | --- | --- | --- |
| Without annotations | 1,300 | 0 | 0 |
| With annotations | 1,100 | 0 | 9, whose annotated result is wrong, which PyTorch doesn't check |

Of the 78 networks in PyTorch's example scripts, 8 are followed now, from 5, and still no script is rejected.

## Limitations

- `proj_size`, and packed sequences.
- A tuple in a tuple as a parameter, or a tuple of arrays with a default other than `None`.
- A named type that's imported from another file.
