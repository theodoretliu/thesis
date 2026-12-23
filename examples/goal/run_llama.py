"""Run llama.py under jaxtyping's runtime checker, to show the goal is
correct code: forward with and without a cache, with fewer key/value heads
than query heads and with as many, and decoding.

    uvx --python 3.12 --with torch --with numpy --with jaxtyping --with beartype \
        python examples/goal/run_llama.py
"""

import sys
from pathlib import Path

import torch
from jaxtyping import TypeCheckError, install_import_hook

sys.path.insert(0, str(Path(__file__).parent))
with install_import_hook("llama", "beartype.beartype"):
    import llama as L


def run(args: L.ModelArgs, b: int, prompt: int, total: int):
    model = L.Transformer(args).eval()
    tokens = torch.randint(1, args.vocab_size, (b, total))
    whole = model(tokens, 0)
    assert whole.shape == (b, total, args.vocab_size)
    # the same logits a piece at a time, through the cache
    parts = [model(tokens[:, :prompt], 0)]
    parts += [model(tokens[:, i : i + 1], i) for i in range(prompt, total)]
    assert torch.allclose(whole, torch.cat(parts, dim=1), atol=1e-4)
    # decoding fills the padding and leaves the prompts
    is_prompt = torch.arange(total).expand(b, total) < prompt + torch.arange(b)[:, None]
    for temperature in (0.0, 0.6):
        out = L.generate(
            model,
            torch.where(is_prompt, tokens, 0),
            is_prompt,
            prompt,
            stop_tokens=torch.tensor([args.vocab_size + 1]),
            temperature=temperature,
        )
        assert out.shape == (b, total)
        assert bool((out[is_prompt] == tokens[is_prompt]).all())
    return model


# rope_theta is a float: beartype doesn't take the default, an int, for one
small = L.ModelArgs(
    dim=32,
    n_layers=2,
    n_heads=4,
    vocab_size=11,
    multiple_of=8,
    rope_theta=1e4,
    max_batch_size=4,
    max_seq_len=16,
)
model = run(small, b=3, prompt=4, total=9)
print("as many key/value heads: ok")
grouped = L.ModelArgs(
    dim=48,
    n_layers=1,
    n_heads=6,
    n_kv_heads=2,
    vocab_size=13,
    multiple_of=4,
    ffn_dim_multiplier=1.3,
    rope_theta=1e4,
    max_batch_size=2,
    max_seq_len=8,
)
run(grouped, b=2, prompt=1, total=8)
print("grouped-query attention: ok")

# the unstated precondition the checker should find: the cache holds
# max_seq_len positions
try:
    model(torch.randint(1, 11, (1, 4)), 14)
    raise SystemExit("expected an error past the cache's end")
except (RuntimeError, TypeCheckError) as e:
    print("past the cache's end:", type(e).__name__)
try:
    L.apply_rotary_emb(torch.ones(1, 2, 3, 4), torch.ones(1, 2, 3, 4), torch.ones(2, 3) + 0j)
    raise SystemExit("expected a runtime shape error")
except TypeCheckError:
    print("runtime checking is active")
