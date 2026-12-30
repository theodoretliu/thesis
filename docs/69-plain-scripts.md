# Scripts as people write them

**Gap:** the checker had only been tried on code that was written for it, on libraries, and on changed copies of both. The scripts in [pytorch/examples](https://github.com/pytorch/examples) and [yunjey/pytorch-tutorial](https://github.com/yunjey/pytorch-tutorial) are 114 files that work, and it rejected 29 of them.

None of the 29 has a mistake in it:

- 14 have `super(Net, self).__init__()`, as everyone wrote it for Python 2.
- 13 have a function with some type hints and no shapes, like `x: torch.Tensor`, `args: ModelArgs` or a missing result. It was taken for one that's to be checked, and then what isn't supported in it was an error.
- 2 have arrays with attributes that a tensor doesn't have: a `Proxy` of `torch.fx`, and a `DTensor`.

## How

- **A file that says no shapes** has no jaxtyping in it (`frontend/shapecheck/plain.py`). What isn't supported in its functions is a note, and only a mistake is an error. In a file with shapes it's still an error, since a function that says its shapes is there to be checked.
- **Type hints that aren't shapes** are dropped in such a file, other than a constructor's. So its functions are followed where they're called, as functions without any are ([57-followed-calls.md](57-followed-calls.md)).
- **`super(Net, self).__init__()`** and `nn.Module.__init__(self)` are read as `super().__init__()`.
- **An attribute that arrays don't have** isn't an error in a file that imports `torch.fx`, `torch.distributed.tensor` or `torch.distributed.fsdp`.

The core, the IR and the proofs are the same.

## Results

- None of the 114 files is rejected.
- 91 of their 511 functions and methods are checked, or followed from a call, and it was 43. Of the 2,574 lines at their top levels, 1,089 are.

## Limitations

That's still less than half, and a script that's accepted may have a mistake in what's skipped. The notes say what is. The most common reasons:

- **A network whose `forward` has no annotations isn't followed.** Only its dtypes and the number of its arguments are, so an `nn.Linear` of the wrong size after a `flatten` is missed.
- Constructors with parameters that have no type hints.
- Loops over a data loader of a dataset from `torchvision`.
- `with` other than `torch.no_grad()` and the like, and loops over other things than ranges and lists of arrays.
