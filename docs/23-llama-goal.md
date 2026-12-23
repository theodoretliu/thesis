# Goal: check Llama 3

**Target:** [`examples/goal/llama.py`](../examples/goal/llama.py), Meta's reference
[`model.py`](https://github.com/meta-llama/llama3) for Llama 3 (commit `a0940f9`) with jaxtyping annotations,
and the sampling and decoding loop of its `generation.py`. It adds to nanoGPT what current models have:
RMSNorm, rotary position embeddings with complex tensors, grouped-query attention, a key/value cache
written at a symbolic position, and SwiGLU.

It differs from Meta's code where one GPU makes no difference: fairscale's parallel layers are the
`nn.Linear` and `nn.Embedding` they equal at a model-parallel size of 1, and `.cuda()` is gone. `generate`
starts from the padded prompts as a tensor. What's left out builds that tensor from lists of tokens,
computes log probabilities, and turns the result back into lists.

Built with Meta Llama 3: the code is Meta's, under the
[Llama 3 Community License](../examples/goal/LLAMA-LICENSE).

The spec is correct code. `examples/goal/run_llama.py` runs it under jaxtyping's runtime checker, with as
many key/value heads as query heads and with fewer. It checks that the logits through the cache are those
of the whole sequence, and decodes from prompts of different lengths.

```sh
uvx --python 3.12 --with torch --with numpy --with jaxtyping --with beartype \
    python examples/goal/run_llama.py
```

**The spec** is `frontend/tests/test_llama_goal.py`: `test_goal` checks that all 17 functions and methods
check, and `test_progress` is a ratchet over `PASSING`, as for the [nanoGPT goal](17-nanogpt-goal.md).

## What's missing

| # | Gap | Where the spec needs it |
|---|---|---|
| L1 | **Shapes as values.** `x.shape[1]`, `x.shape[:-1]`, `bs, slen, _, _ = x.shape`, `view(*shape)`, `[d if i == 1 else 1 for i, d in enumerate(x.shape)]`, and `assert freqs_cis.shape == (x.shape[1], x.shape[-1])`. | the rotary functions, `repeat_kv`, `forward`s |
| L2 | **Expressions in shapes:** jaxtyping's `{self.head_dim//2}` and `{n_rep}`. A dim that's computed from ints isn't a name. | most signatures |
| L3 | **Inferred divisibility.** `reshape(..., -1, 2)` needs an even `d`, and grouped-query attention needs `n_kv_heads` to divide `n_heads`. Meta's code asserts neither. | `apply_rotary_emb`, `Attention.forward` |
| L4 | **`if` statements decided at run time,** with an early return: `if n_rep == 1: return x`. | `repeat_kv`, `Transformer.forward`, `generate` |
| L5 | **`Optional` settings:** the config's `n_kv_heads: Optional[int] = None`, and `ffn_dim_multiplier: Optional[float]` on a constructor. | `Attention`, `FeedForward` |
| L6 | **A constructor's arithmetic:** `hidden_dim` is reassigned, goes through `int(2 * hidden_dim / 3)`, and is rounded up to a multiple. | `FeedForward` |
| L7 | **The cache:** buffers that `forward` reassigns (`self.cache_k = self.cache_k.to(xq)`), writes into slices of an attribute, and reads back at `start_pos + seqlen`. The precondition `start_pos + seqlen <= max_seq_len` relates a sum. | `Attention.forward` |
| L8 | **`nn.ModuleList()` filled by `append`** in a loop. | `Transformer` |
| L9 | **A mask that's `None` depending on a dim:** `mask = None`, then `if seqlen > 1: mask = ...`, passed to an `Optional` parameter. | `Transformer.forward` |
| L10 | **A decoding loop** with a sliding window (`tokens[:, prev_pos:cur_pos]`), assignment at an index, and `break`. | `generate` |
| L11 | Stubs: `rsqrt`, `pow`, `polar`, `outer`, `view_as_complex`, `expand`, `type_as`, `to`, `full`, `triu`, `hstack`, `sort`, `cumsum`, `gather`, `isin`, ... | |

## Milestones

| Milestone | Gaps | Targets it unlocks |
|---|---|---|
| 1. Shapes as values (done, [24](24-shapes-as-values.md)) | L1, L2, L3 | `RMSNorm`, `precompute_freqs_cis`, `reshape_for_broadcast`, `apply_rotary_emb` (6) |
| 2. Run-time `if` (done, [25](25-run-time-ifs.md)) | L4 | `repeat_kv` (1) |
| 3. Optional settings (done, [26](26-optional-settings.md)) | L5, L6 | `FeedForward`, `TransformerBlock`, and `Attention.__init__` (5) |
| 4. The cache (done, [27](27-the-cache.md)) | L7 | `Attention.forward` (1) |
| 5. The model (done, [28](28-the-llama-model.md)) | L8, L9 | `Transformer` (2) |
| 6. Decoding (done, [29](29-decoding.md)) | L10 | `sample_top_p`, `generate` (2) |
