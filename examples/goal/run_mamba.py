"""Run mamba.py under jaxtyping's runtime checker, to show the goal is correct
code: the model with and without padding of the vocabulary and a given
dt_rank, and decoding.

    uvx --python 3.12 --with torch --with numpy --with einops --with jaxtyping \
        --with beartype python examples/goal/run_mamba.py
"""

import sys
from pathlib import Path

import torch
from jaxtyping import TypeCheckError, install_import_hook

sys.path.insert(0, str(Path(__file__).parent))
with install_import_hook("mamba", "beartype.beartype"):
    import mamba as M


def run(args: M.ModelArgs, vocab: int):
    assert args.vocab_size == vocab
    model = M.Mamba(args)
    ids = torch.randint(0, vocab, (2, 7))
    logits = model(ids)
    assert logits.shape == (2, 7, vocab)
    # a state space model is causal: a prefix gives the same logits
    assert torch.allclose(logits[:, :4], model(ids[:, :4]), atol=1e-5)
    for sample, top_k in [(True, 3), (True, None), (False, 3)]:
        out = M.generate(model, ids, 5, sample=sample, top_k=top_k)
        assert out.shape == (2, 12)
        assert bool((out[:, :7] == ids).all())
    return model


run(M.ModelArgs(d_model=20, n_layer=2, vocab_size=13), vocab=16)
print("a padded vocabulary, automatic dt_rank: ok")
model = run(
    M.ModelArgs(
        d_model=6, n_layer=1, vocab_size=24, d_state=3, expand=3, dt_rank=5, d_conv=2, bias=True
    ),
    vocab=24,
)
print("a given dt_rank: ok")

# the unstated precondition the checker should find: top_k <= vocab_size
try:
    M.generate(model, torch.zeros(1, 2, dtype=torch.long), 1, top_k=25)
    raise SystemExit("expected an error for a top_k above vocab_size")
except (RuntimeError, TypeCheckError) as e:
    print("top_k above vocab_size:", type(e).__name__)
try:
    model.layers[0](torch.ones(2, 6))
    raise SystemExit("expected a runtime shape error")
except TypeCheckError:
    print("runtime checking is active")
