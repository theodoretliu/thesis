# Mamba milestone 2: lists of arrays

**Gap:** a loop that collects arrays, and `stack` of what it collected ([30-mamba-goal.md](30-mamba-goal.md), G2, G3):

```python
x = torch.zeros((b, d_in, n), device=deltaA.device)
ys = []
for i in range(l):
    x = deltaA[:, i] * x + deltaB_u[:, i]
    y = einsum(x, C[:, i, :], "b d_in n, b n -> b d_in")
    ys.append(y)
y = torch.stack(ys, dim=1)  # shape (b, l, d_in)
```

`selective_scan`, the state space model itself, now checks. It's found to need `l >= 1`, since torch can't stack an
empty list.

## A list is an array with a length

The arrays in a list must all have the same shape. So the core has the list as the dims its arrays would have stacked:
`n b d_in`. Appending adds 1 to `n`, and a loop already knows locals that grow by the same amount each time. Then
`stack` moves the first dim, `cat` multiplies one by it, `len` is it, and `ys[-1]` indexes it. The stubs
`list_stack` and `list_cat` say so.

An empty list has no shape for its arrays yet. The loop's first iteration shows what it appends, so the list is taken
to start as none of those, and every iteration is checked to append that shape. A dim found in the body may be defined
there (`x.size(1) // 2`), so it's written over what's known outside. It's only known to be a size if the loop runs, so
nothing else is assumed from it.

## No second name

`kept = states` would be the same list, so a later `states.append(x)` would change both. A list may only be used in the
ways above, and any other use of its name is an error. The core checks this too, whatever the frontend says.

## After a `break`

A dim that differs between the ways out of a loop used to be unknown afterwards. Now it's known to be at least what it
was before the loop, or more than it, if that holds at every way out. So a loop that appends and then may `break` leaves
at least one array, which can be stacked.

## Also new

- `x.split([a, b], dim)` and `torch.split`: the sizes must add up to the dim.
- `nn.Conv1d` and `nn.Conv2d`, with groups, stride, padding and dilation as ints. The kernel must fit.
- `F.softplus`.

## Tests

- `ArrayLists` in `frontend/tests/test_checks.py`; `examples/pass/lists.py`, which runs under the runtime checker, and
  `examples/fail/lists.py`. The former has a whole Mamba block with its sizes given.
- 22 mutations of `selective_scan`: 21 are rejected, and the other (`C[:, i]` for `C[:, i, :]`) means the same.

## Limitations

- A list whose arrays differ in shape, like a U-Net's skips, is an error, and so is appending in only some iterations.
- A list can't be returned, passed to a function or kept in an attribute, and nothing but `append` and `+=` changes one.
- `[f(x) for x in xs]` doesn't make a list of arrays yet.
