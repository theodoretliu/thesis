# Llama milestone 5: the model

**Gap:** `Transformer` builds its layers with `append`, passes each its number, and has a mask only when there's more
than one token ([23-llama-goal.md](23-llama-goal.md), L8 and L9):

```python
self.layers = torch.nn.ModuleList()
for layer_id in range(params.n_layers):
    self.layers.append(TransformerBlock(layer_id, params))
...
mask = None
if seqlen > 1:
    mask = torch.full((seqlen, seqlen), float("-inf"), device=tokens.device)
    ...
for layer in self.layers:
    h = layer(h, start_pos, freqs_cis, mask)
```

Now all of `model.py` checks. The mask needed nothing new: the code after the `if` is checked once with a mask and
once without ([25-run-time-ifs.md](25-run-time-ifs.md)), and the slice of `self.freqs_cis` and its reassignment are
milestone 4's.

## Lists filled by `append`

`self.layers = nn.ModuleList()`, and then one `append` in a `for` over a range, is read as
`nn.ModuleList([... for i in range(n)])`, which was supported. It must be the only `append`, not inside an `if`, so
that one constructor call describes every module. Locals that the loop's body computes are written out, and one that
an earlier iteration computed isn't known.

## Modules that know their number

The call may now use the loop variable. A module's instance dims are terms, so a module of such a list is described
by terms over its index. In `for layer in self.layers:`, the index is an int that's only known to be in the range the
list was built over. So the loop's body is checked for any of the modules, and a size that depends on the index, such as
`d if i == 0 else 2 * d`, is that expression.

`for i, layer in enumerate(self.layers):` names the index, counting from 0. Two loops over one list have
an index each.

An `x` that each layer gives another size still can't be carried through the loop. That needs an invariant about the
index, e.g. that `x` has `sizes[i]` features before layer `i`.

## A cache of terms

The frontend translates an argument once, and remembered it by the `id` of its syntax node. Nodes made while
translating, as for a negated test, could be freed, and another could then get the same `id` and the wrong
term. The node is now kept with its term. No wrong result had been seen.

## Tests

- `ModuleLists` in `frontend/tests/test_checks.py`; `examples/pass/layers.py` and `examples/fail/layers.py`.
- 11 mutations of `Transformer`, all rejected.
