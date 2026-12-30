# PyTorch calls that the checker didn't know

When a function makes a call that the checker has no signature for, all it gets is a message that says so, and its shapes aren't checked. So I wrote out calls of the kind that model code makes, and looked at which ones were known. Of the first 167, that was 70.

## What was added

**Signatures** in `stubs/`, for about 120 more names:

- arithmetic with a number or an array, as a function or a method: `x.mul(2)`, `torch.pow(x, 2)`, `torch.clamp(x, min=0)`, `torch.max(x, y)`
- reductions and scans: `any`, `all`, `median`, `quantile`, `kthvalue`, `mode`, `cummax`, `diff`, and `dtype=` for `softmax`, `sum` and `cumsum`
- parts, and writing into them: `narrow`, `unflatten`, `movedim`, `tile`, `diagonal`, `index_add`, `index_copy`, `scatter_reduce`, `take_along_dim`
- `F.conv1d`, and `groups`, `dilation` and a pair for each argument of `F.conv2d`; `F.pad` with `reflect`, `replicate`, `circular` and negative amounts; `F.unfold`, `F.grid_sample`, `F.pixel_shuffle`, `F.group_norm`, `F.interpolate` with `align_corners` and with a `scale_factor` of 0.5
- `torch.fft`, and `inv`, `solve`, `qr`, `svd` and others of `torch.linalg`

**Other names for the same thing.** `aliases.py` replaces them before a file is translated, so only one name needs a signature: `swapaxes` is `transpose`, `concat` is `cat`, `x.t()` is `x.T`. A method that the file itself defines with such a name is left alone. Messages quote the code as it's written.

**Shapes that are added together**, as in `x.view(x.shape[:-1] + (heads, -1))`.

## Bugs this found

`x.std(-1, True)` keeps no dim in PyTorch: the second argument is `unbiased`. The stub took it as `keepdim`, so the checker gave the wrong shape. The same went for `var`.

`x.norm(dim=(1, 2, 3))` is an error in PyTorch, which takes three dims only with a number `p`, as in `x.norm(2, dim=(1, 2, 3))`. The checker accepted both.

## Results

- `tests/calls.txt` has 337 calls with the shapes they give. All are known. Each is also declared with a dim more and with one that's larger, and none of those is accepted. `fuzz_stubs.py` runs the 337 in PyTorch too.
- `fuzz_stubs.py` makes random calls to the new signatures, with sizes that include 0 and 1, wrong dims and shapes that don't fit. It found signatures that accepted too much, mostly for sizes of 0, and those are fixed. In the last 8 runs of 1,500, nothing was accepted that PyTorch refuses or gives another shape for, except for the group norm below, which it leaves out.
- In 809 model files of transformers, timm and torchvision, 99% of the calls to PyTorch's functions now have a signature or another name that does (17,591 of 17,784, before that 16,687). For methods of arrays it's 99.5% (before, 97.6%). That counts names only: the arguments may still be ones that a signature doesn't take.

## Limitations

- `torch.stack(x.unbind(1))` and `torch.cat(x.split(3))`: the list must be written out.
- `x.squeeze()` without a dim, `x.permute(*range(3))`, and `F.interpolate` with a pair of `scale_factor`s.
- `movedim` takes one dim, and `tile` up to four. `diag` and `diagonal` take no offset.
- `reflect` padding needs an assert that the image is larger than the padding, when its sizes are names. The message says which.
- The `n` and `s` arguments of `torch.fft`.
- Group norm needs more than one value in each group. Neither `F.group_norm` nor `nn.GroupNorm` says so for `[1, 2, 1, 1]` and 2 groups. A signature that asked for it would reject most right uses with named sizes.
