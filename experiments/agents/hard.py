"""The full run's edits: each asks for two or three changes that interact. See
tasks.py for what the fields are."""

from tasks import G, L, R, S, T, Task

HARD = []


def task(*args):
    HARD.append(Task(*args))


T_ATTN_INIT = "    def __init__(self, h: int, d_model: int, dropout: float = 0.1):"
T_DROP = "        dropout: float = 0.1,\n    ):"
GPT_LAST = "False: a bit better and faster\n    )\n"

# ---- transformer ----

task(
    "T2", "transformer",
    """Let the encoder and the decoder have different widths and vocabularies. `Transformer.__init__` becomes
`(self, src_vocab: int, tgt_vocab: int, n_layers: int = 6, d_enc: int = 512, d_dec: int = 512, d_ff: int = 2048,
h: int = 8, dropout: float = 0.1)`. The encoder works in `d_enc` dims and the decoder in `d_dec`; `h` divides both. The
source and the target have their own embeddings, `self.src_embed` and `self.tgt_embed` (both `Embeddings`), and their own
positional encodings. The attention over the encoder's output takes keys and values of `d_enc` dims and works in `d_dec`
dims. The logits are over the target vocabulary, and the output projection shares its weight with the target embedding
only.""",
    """
def run(b=2, s=11, t=7, **kw):
    torch.manual_seed(0)
    m = M.Transformer(kw.pop("sv", 50), kw.pop("tv", 60), **kw).eval()
    sv, tv = m.src_embed.lut.weight.shape[0], m.tgt_embed.lut.weight.shape[0]
    src, tgt = torch.randint(1, sv, (b, s)), torch.randint(1, tv, (b, t))
    sm, tm = M.make_masks(src, tgt, 0)
    y = m(src, tgt, sm, tm)
    assert y.shape == (b, t, tv), y.shape
    assert m.proj.weight is m.tgt_embed.lut.weight
    return m
""",
    "run(n_layers=2, d_enc=64, d_dec=32, d_ff=128, h=4)",
    ["run(n_layers=1, d_enc=32, d_dec=64, d_ff=100, h=8, b=1)", "run(n_layers=1, d_enc=48, d_dec=48, d_ff=20, h=6, sv=9, tv=5)",
     "run(n_layers=2, d_enc=20, d_dec=30, d_ff=7, h=10, s=1, t=9, sv=80, tv=7)"],
    [
        (T_ATTN_INIT, "    def __init__(\n        self, h: int, d_model: int, dropout: float = 0.1, d_memory: Optional[int] = None\n    ):"),
        ("        self.d_k = d_model // h\n", "        self.d_k = d_model // h\n        self.d_memory = d_model if d_memory is None else d_memory\n"),
        ("self.w_k = nn.Linear(d_model, d_model)", "self.w_k = nn.Linear(self.d_memory, d_model)"),
        ("self.w_v = nn.Linear(d_model, d_model)", "self.w_v = nn.Linear(self.d_memory, d_model)"),
        ('key: Float[Tensor, "b m d_model"]', 'key: Float[Tensor, "b m {self.d_memory}"]'),
        ('value: Float[Tensor, "b m d_model"]', 'value: Float[Tensor, "b m {self.d_memory}"]'),
        ("self.src_attn = MultiHeadedAttention(h, d_model, dropout)", "self.src_attn = MultiHeadedAttention(h, d_model, dropout, d_memory)\n        self.d_memory = d_memory"),
        ("feed-forward layer (section 3.1).\"\"\"\n\n    def __init__(self, d_model: int, d_ff: int, h: int, dropout: float):",
         "feed-forward layer (section 3.1).\"\"\"\n\n    def __init__(self, d_model: int, d_memory: int, d_ff: int, h: int, dropout: float):"),
        ('        x: Float[Tensor, "b t d_model"],\n        memory: Float[Tensor, "b s d_model"],', '        x: Float[Tensor, "b t d_model"],\n        memory: Float[Tensor, "b s d_memory"],'),
        ('"""A stack of n_layers decoder layers."""\n\n    def __init__(self, n_layers: int, d_model: int,', '"""A stack of n_layers decoder layers."""\n\n    def __init__(self, n_layers: int, d_model: int, d_memory: int,'),
        ("DecoderLayer(d_model, d_ff, h, dropout)", "DecoderLayer(d_model, d_memory, d_ff, h, dropout)"),
        ("        vocab: int,\n        n_layers: int = 6,\n        d_model: int = 512,\n", "        src_vocab: int,\n        tgt_vocab: int,\n        n_layers: int = 6,\n        d_enc: int = 512,\n        d_dec: int = 512,\n"),
        ("        self.embed = Embeddings(d_model, vocab)\n        self.positions = PositionalEncoding(d_model, dropout)\n        self.encoder = Encoder(n_layers, d_model, d_ff, h, dropout)\n        self.decoder = Decoder(n_layers, d_model, d_ff, h, dropout)\n        self.proj = nn.Linear(d_model, vocab, bias=False)\n        self.proj.weight = self.embed.lut.weight\n",
         "        self.src_embed = Embeddings(d_enc, src_vocab)\n        self.tgt_embed = Embeddings(d_dec, tgt_vocab)\n        self.src_positions = PositionalEncoding(d_enc, dropout)\n        self.tgt_positions = PositionalEncoding(d_dec, dropout)\n        self.encoder = Encoder(n_layers, d_enc, d_ff, h, dropout)\n        self.decoder = Decoder(n_layers, d_dec, d_enc, d_ff, h, dropout)\n        self.proj = nn.Linear(d_dec, tgt_vocab, bias=False)\n        self.proj.weight = self.tgt_embed.lut.weight\n"),
        ('    ) -> Float[Tensor, "b s d_model"]:\n        return self.encoder(self.positions(self.embed(src)), src_mask)', '    ) -> Float[Tensor, "b s d_enc"]:\n        return self.encoder(self.src_positions(self.src_embed(src)), src_mask)'),
        ('        memory: Float[Tensor, "b s d_model"],\n        src_mask: Bool[Tensor, "b 1 s"],\n        tgt: Int', '        memory: Float[Tensor, "b s d_enc"],\n        src_mask: Bool[Tensor, "b 1 s"],\n        tgt: Int'),
        ('    ) -> Float[Tensor, "b t d_model"]:\n        return self.decoder(self.positions(self.embed(tgt)),', '    ) -> Float[Tensor, "b t d_dec"]:\n        return self.decoder(self.tgt_positions(self.tgt_embed(tgt)),'),
        ('-> Float[Tensor, "b t vocab"]:', '-> Float[Tensor, "b t tgt_vocab"]:'),
    ],
)  # fmt: skip

task(
    "T3", "transformer",
    """Shorten the source before the encoder. `Transformer.__init__` gets a new last parameter `pool: int = 1`. The
embedded source (after the positional encodings) is padded at its end with zeros, so that its length is a multiple of
`pool`, and then goes through `self.pool_conv = nn.Conv1d(d_model, d_model, kernel_size=pool, stride=pool)` along the
sequence. The encoder works on the result, which has ceil(s / pool) positions. A position there is visible to attention if
at least one of the source positions it came from is visible in the source mask. The callers don't change: `forward`,
`encode` and `decode` still take the mask of the whole source, of shape `(b, 1, s)`. With pool == 1 the convolution is
there too.""",
    T,
    "run(s=12, n_layers=1, d_model=64, d_ff=128, h=4, pool=4)",
    ["run(s=11, n_layers=1, d_model=32, d_ff=64, h=4, pool=4)", "run(s=1, t=3, b=1, n_layers=1, d_model=32, d_ff=64, h=4, pool=3)", "run(s=7, n_layers=1, d_model=16, d_ff=8, h=2)",
     """m = run(s=10, n_layers=1, d_model=32, d_ff=64, h=4, pool=3)
src = torch.randint(1, 50, (1, 7)); tgt = torch.randint(1, 50, (1, 4))
def f(src):
    sm, tm = M.make_masks(src, tgt, 0)
    return m(src, tgt, sm, tm)
longer = torch.cat([src, torch.zeros(1, 5, dtype=torch.long)], 1)
sm = torch.cat([torch.ones(1, 1, 7), torch.zeros(1, 1, 5)], 2).bool()
assert m.encode(longer, sm).shape == (1, 4, 32), m.encode(longer, sm).shape"""],
    [
        (T_DROP, "        dropout: float = 0.1,\n        pool: int = 1,\n    ):"),
        ("        self.proj = nn.Linear(d_model, vocab, bias=False)\n", "        self.pool = pool\n        self.pool_conv = nn.Conv1d(d_model, d_model, kernel_size=pool, stride=pool)\n        self.proj = nn.Linear(d_model, vocab, bias=False)\n"),
        ("    def encode(\n", '''    def pool_mask(self, mask: Bool[Tensor, "b 1 s"]) -> Bool[Tensor, "b 1 (s+{self.pool}-1)//{self.pool}"]:
        b, _, s = mask.shape
        n = (s + self.pool - 1) // self.pool
        return F.pad(mask.float(), (0, n * self.pool - s)).view(b, 1, n, self.pool).amax(-1) > 0

    def encode(
'''),
        ('    ) -> Float[Tensor, "b s d_model"]:\n        return self.encoder(self.positions(self.embed(src)), src_mask)',
         '    ) -> Float[Tensor, "b (s+{self.pool}-1)//{self.pool} d_model"]:\n        x = self.positions(self.embed(src))\n        n = (x.size(1) + self.pool - 1) // self.pool\n        x = F.pad(x.transpose(1, 2), (0, n * self.pool - x.size(1)))\n        x = self.pool_conv(x).transpose(1, 2)\n        return self.encoder(x, self.pool_mask(src_mask))'),
        ('        memory: Float[Tensor, "b s d_model"],\n        src_mask: Bool[Tensor, "b 1 s"],\n        tgt: Int[Tensor, "b t"],', '        memory: Float[Tensor, "b n d_model"],\n        src_mask: Bool[Tensor, "b 1 s"],\n        tgt: Int[Tensor, "b t"],'),
        ("self.decoder(self.positions(self.embed(tgt)), memory, src_mask, tgt_mask)", "self.decoder(\n            self.positions(self.embed(tgt)), memory, self.pool_mask(src_mask), tgt_mask\n        )"),
    ],
)  # fmt: skip

task(
    "T4", "transformer",
    """Add a learned bias for relative positions, and let heads be any size. `MultiHeadedAttention.__init__` gets two
new last parameters, `max_rel: int = 8` and `d_head: Optional[int] = None`. Each head has `d_head` dims (None means
`d_model // h`), whatever `d_model` and `h` are, so `h` needn't divide `d_model` when it's given. The module has a
parameter `self.rel` of shape `(h, 2 * max_rel + 1)`, starting at zeros. Before the softmax, head i's score between query
position j and key position k gets `rel[i, r + max_rel]` added, where r is k - j clipped to [-max_rel, max_rel]. This holds
for all attention, the decoder's over the encoder's output too. `Transformer.__init__` gets the same two new last
parameters, for all of its attention layers.""",
    T,
    "run(n_layers=1, d_model=64, d_ff=128, h=4, max_rel=4, d_head=8)",
    ["run(n_layers=1, d_model=64, d_ff=128, h=4)", "run(n_layers=1, d_model=30, d_ff=16, h=4, max_rel=0, d_head=5, b=1, s=3, t=12)", "run(n_layers=1, d_model=32, d_ff=16, h=4, max_rel=20, s=1, t=1)",
     """a = M.MultiHeadedAttention(3, 10, 0.0, 2, 4).eval()
assert a.rel.shape == (3, 5) and a.w_o.weight.shape == (10, 12)
x, y = torch.rand(2, 4, 10), torch.rand(2, 6, 10)
with torch.no_grad():
    a.rel[:, 4] = 1e4  # keys at 2 or more after the query
    q = a(x, y, y); z = y.clone(); z[:, 0] += 1; z[:, 1] += 1
    assert torch.allclose(a(x, z, z), q, atol=1e-4)
    z = y.clone(); z[:, 5] += 1
    assert not torch.allclose(a(x, z, z), q, atol=1e-4)"""],
    [
        ("    dropout: Optional[nn.Dropout] = None,\n) ->", '    dropout: Optional[nn.Dropout] = None,\n    bias: Optional[Float[Tensor, "h q m"]] = None,\n) ->'),
        ('query: Float[Tensor, "*b q d_k"]', 'query: Float[Tensor, "b h q d_k"]'), ('key: Float[Tensor, "*b m d_k"]', 'key: Float[Tensor, "b h m d_k"]'),
        ('value: Float[Tensor, "*b m d_v"]', 'value: Float[Tensor, "b h m d_v"]'), ('mask: Optional[Bool[Tensor, "*#b #q m"]]', 'mask: Optional[Bool[Tensor, "b 1 #q m"]]'), ('-> Float[Tensor, "*b q d_v"]', '-> Float[Tensor, "b h q d_v"]'),
        ("    if mask is not None:\n        scores =", "    if bias is not None:\n        scores = scores + bias\n    if mask is not None:\n        scores ="),
        (T_ATTN_INIT, "    def __init__(\n        self,\n        h: int,\n        d_model: int,\n        dropout: float = 0.1,\n        max_rel: int = 8,\n        d_head: Optional[int] = None,\n    ):"),
        ("        assert d_model % h == 0\n", "        assert d_head is not None or d_model % h == 0\n"),
        ("        self.d_k = d_model // h\n", "        self.d_k = d_model // h if d_head is None else d_head\n        self.max_rel = max_rel\n        self.rel = nn.Parameter(torch.zeros(h, 2 * max_rel + 1))\n"),
        ("self.w_q = nn.Linear(d_model, d_model)", "self.w_q = nn.Linear(d_model, h * self.d_k)"), ("self.w_k = nn.Linear(d_model, d_model)", "self.w_k = nn.Linear(d_model, h * self.d_k)"),
        ("self.w_v = nn.Linear(d_model, d_model)", "self.w_v = nn.Linear(d_model, h * self.d_k)"), ("self.w_o = nn.Linear(d_model, d_model)", "self.w_o = nn.Linear(h * self.d_k, d_model)"),
        ("        x = attention(q, k, v, mask=mask, dropout=self.dropout)\n", "        r = torch.arange(key.size(1))[None, :] - torch.arange(query.size(1))[:, None]\n        r = r.clamp(-self.max_rel, self.max_rel) + self.max_rel\n        bias = self.rel[:, r]\n        x = attention(q, k, v, mask=mask, dropout=self.dropout, bias=bias)\n"),
        ("h: int, dropout: float):", "h: int, dropout: float, max_rel: int, d_head: Optional[int]):"),
        ("MultiHeadedAttention(h, d_model, dropout)", "MultiHeadedAttention(h, d_model, dropout, max_rel, d_head)"),
        ("Layer(d_model, d_ff, h, dropout)", "Layer(d_model, d_ff, h, dropout, max_rel, d_head)"),
        (T_DROP, "        dropout: float = 0.1,\n        max_rel: int = 8,\n        d_head: Optional[int] = None,\n    ):"),
        ("coder(n_layers, d_model, d_ff, h, dropout)", "coder(n_layers, d_model, d_ff, h, dropout, max_rel, d_head)"),
    ],
)  # fmt: skip

task(
    "T5", "transformer",
    """Two changes to `MultiHeadedAttention`, as new last parameters `n_kv: Optional[int] = None` and `n_mem: int = 0`.
(1) Grouped queries: there are `n_kv` key/value heads of `d_k` dims (None means `h`), each serving `h // n_kv` query
heads in a row. (2) Persistent memory: the module has parameters `self.mem_k` and `self.mem_v` of shape
`(n_kv, n_mem, d_k)`. They're extra keys and values for each key/value head, added after those computed from the input, for
every sequence in the batch, and the mask never hides them. `Transformer.__init__` gets the same two new last parameters,
for all of its attention layers.""",
    T,
    "run(n_layers=1, d_model=64, d_ff=128, h=4, n_kv=2, n_mem=3)",
    ["run(n_layers=1, d_model=64, d_ff=128, h=4)", "run(n_layers=1, d_model=48, d_ff=16, h=6, n_kv=1, n_mem=1, b=1, s=1, t=5)", "run(n_layers=1, d_model=48, d_ff=16, h=6, n_mem=9, b=3)",
     """a = M.MultiHeadedAttention(6, 48, 0.0, 3, 2).eval()
assert a.mem_k.shape == (3, 2, 8) and a.w_v.weight.shape == (24, 48)
x, y = torch.rand(2, 4, 48), torch.rand(2, 5, 48)
assert a(x, y, y).shape == (2, 4, 48)
hidden = a(x, y, y, torch.zeros(2, 1, 5).bool())
assert torch.allclose(hidden[:, 0], hidden[:, 1], atol=1) and not hidden.isnan().any()
z = a(x, y * 2, y * 2, torch.zeros(2, 1, 5).bool()); assert torch.allclose(z, hidden, atol=1e-4)"""],
    [
        (T_ATTN_INIT, "    def __init__(\n        self,\n        h: int,\n        d_model: int,\n        dropout: float = 0.1,\n        n_kv: Optional[int] = None,\n        n_mem: int = 0,\n    ):"),
        ("        self.d_k = d_model // h\n", "        self.d_k = d_model // h\n        self.n_kv = h if n_kv is None else n_kv\n        assert h % self.n_kv == 0\n        self.n_mem = n_mem\n        self.mem_k = nn.Parameter(torch.randn(self.n_kv, n_mem, self.d_k))\n        self.mem_v = nn.Parameter(torch.randn(self.n_kv, n_mem, self.d_k))\n"),
        ("self.w_k = nn.Linear(d_model, d_model)", "self.w_k = nn.Linear(d_model, self.n_kv * self.d_k)"), ("self.w_v = nn.Linear(d_model, d_model)", "self.w_v = nn.Linear(d_model, self.n_kv * self.d_k)"),
        ("            mask = mask.unsqueeze(1)  # the same mask for every head\n", "            mask = mask.unsqueeze(1)  # the same mask for every head\n            shown = torch.ones(mask.size(0), 1, mask.size(2), self.n_mem) > 0\n            mask = torch.cat([mask, shown], dim=-1)\n"),
        ("self.w_k(key).view(nbatches, -1, self.h, self.d_k).transpose(1, 2)", "self.w_k(key).view(nbatches, -1, self.n_kv, self.d_k).transpose(1, 2)\n        k = torch.cat([k, self.mem_k[None].expand(nbatches, -1, -1, -1)], dim=2)\n        k = k.repeat_interleave(self.h // self.n_kv, dim=1)"),
        ("self.w_v(value).view(nbatches, -1, self.h, self.d_k).transpose(1, 2)", "self.w_v(value).view(nbatches, -1, self.n_kv, self.d_k).transpose(1, 2)\n        v = torch.cat([v, self.mem_v[None].expand(nbatches, -1, -1, -1)], dim=2)\n        v = v.repeat_interleave(self.h // self.n_kv, dim=1)"),
        ("h: int, dropout: float):", "h: int, dropout: float, n_kv: Optional[int], n_mem: int):"),
        ("MultiHeadedAttention(h, d_model, dropout)", "MultiHeadedAttention(h, d_model, dropout, n_kv, n_mem)"), ("Layer(d_model, d_ff, h, dropout)", "Layer(d_model, d_ff, h, dropout, n_kv, n_mem)"),
        (T_DROP, "        dropout: float = 0.1,\n        n_kv: Optional[int] = None,\n        n_mem: int = 0,\n    ):"), ("coder(n_layers, d_model, d_ff, h, dropout)", "coder(n_layers, d_model, d_ff, h, dropout, n_kv, n_mem)"),
    ],
)  # fmt: skip

# ---- gpt ----

task(
    "G3", "gpt",
    """Three changes, each with a new field at the end of `GPTConfig`, in this order. `multiple_of: int = 8`: `MLP`
becomes a SwiGLU, `c_proj(silu(c_fc(x)) * c_gate(x))`, where `c_gate` is a new Linear like `c_fc`. Their output size is
8 * n_embd / 3, rounded up to a multiple of `multiple_of`. `parallel: bool = False`: if True, a block computes
`x + attn(ln_1(x)) + mlp(ln_2(x))`, both from the same x. `n_kv_head: int = 0`: the number of key/value heads (0 means
n_head), which divides n_head. `c_attn` outputs the queries, then the keys, then the values, so its output size is
`n_embd + 2 * n_kv_head * (n_embd // n_head)`, and each key/value head serves `n_head // n_kv_head` query heads in a row.""",
    G,
    "run(n_kv_head=2, parallel=True)",
    ["run()", "run(n_embd=20, n_head=2, multiple_of=7, n_kv_head=1, b=1, t=1)", "run(n_embd=36, n_head=6, n_kv_head=3, multiple_of=1, bias=False)",
     """m = run(n_embd=48, n_head=6, n_kv_head=2, multiple_of=10)
b = m.transformer.h[0]
assert b.mlp.c_fc.weight.shape == (130, 48) and b.mlp.c_gate.weight.shape == (130, 48), b.mlp.c_fc.weight.shape
assert b.attn.c_attn.weight.shape == (80, 48), b.attn.c_attn.weight.shape"""],
    [
        (GPT_LAST, GPT_LAST + "    multiple_of: int = 8\n    parallel: bool = False\n    n_kv_head: int = 0\n"),
        ("        self.c_attn = nn.Linear(config.n_embd, 3 * config.n_embd, bias=config.bias)\n", "        self.n_kv_head = config.n_head if config.n_kv_head == 0 else config.n_kv_head\n        assert config.n_head % self.n_kv_head == 0\n        self.kv_dim = self.n_kv_head * (config.n_embd // config.n_head)\n        self.c_attn = nn.Linear(config.n_embd, config.n_embd + 2 * self.kv_dim, bias=config.bias)\n"),
        (".split(self.n_embd, dim=2)", ".split([self.n_embd, self.kv_dim, self.kv_dim], dim=2)"),
        ("k = k.view(B, T, self.n_head, C // self.n_head).transpose(1, 2)  # (B, nh, T, hs)\n", "k = k.view(B, T, self.n_kv_head, C // self.n_head).transpose(1, 2)\n        k = k.repeat_interleave(self.n_head // self.n_kv_head, dim=1)  # (B, nh, T, hs)\n"),
        ("v = v.view(B, T, self.n_head, C // self.n_head).transpose(1, 2)  # (B, nh, T, hs)\n", "v = v.view(B, T, self.n_kv_head, C // self.n_head).transpose(1, 2)\n        v = v.repeat_interleave(self.n_head // self.n_kv_head, dim=1)  # (B, nh, T, hs)\n"),
        ("        self.c_fc = nn.Linear(config.n_embd, 4 * config.n_embd, bias=config.bias)\n        self.gelu = nn.GELU()\n        self.c_proj = nn.Linear(4 * config.n_embd,", "        m = config.multiple_of\n        hidden = m * ((8 * config.n_embd + 3 * m - 1) // (3 * m))\n        self.c_fc = nn.Linear(config.n_embd, hidden, bias=config.bias)\n        self.c_gate = nn.Linear(config.n_embd, hidden, bias=config.bias)\n        self.c_proj = nn.Linear(hidden,"),
        ("        x = self.c_fc(x)\n        x = self.gelu(x)\n        x = self.c_proj(x)\n", "        x = self.c_proj(F.silu(self.c_fc(x)) * self.c_gate(x))\n"),
        ("        self.mlp = MLP(config)\n", "        self.mlp = MLP(config)\n        self.parallel = config.parallel\n"),
        ("        x = x + self.attn(self.ln_1(x))\n", "        if self.parallel:\n            return x + self.attn(self.ln_1(x)) + self.mlp(self.ln_2(x))\n        x = x + self.attn(self.ln_1(x))\n"),
    ],
)  # fmt: skip

G4 = """
def run(b=2, t=16, k=3, **kw):
    torch.manual_seed(0)
    c = dict(block_size=32, vocab_size=65, n_layer=1, n_head=4, n_embd=64, n_predict=k)
    c.update(kw)
    c = M.GPTConfig(**c)
    m = M.GPT(c).eval()
    idx, tgt = torch.randint(0, 65, (b, t)), torch.randint(0, 65, (b, t))
    y, loss = m(idx, tgt)
    assert y.shape == (b, t, k, 65) and loss.shape == () and not loss.isnan(), y.shape
    pairs = [(y[i, j, h], tgt[i, j + h]) for i in range(b) for j in range(t) for h in range(k) if j + h < t]
    want = F.cross_entropy(torch.stack([p for p, _ in pairs]), torch.stack([q for _, q in pairs]))
    assert torch.allclose(loss, want, atol=1e-4), (loss, want)
    y, loss = m(idx)
    assert y.shape == (b, 1, k, 65) and loss is None, y.shape
    g = m.generate(idx, 4)
    assert g.shape == (b, t + 4), g.shape
    return m
"""
task(
    "G4", "gpt",
    """Predict several tokens at each position. `GPTConfig` gets a new last field `n_predict: int = 1`. The model has
`n_predict` prediction heads: head 0 is `lm_head`, tied to the token embedding as now, and first the hidden states go
through that head's own `nn.Linear(n_embd, n_embd)` (a list `self.head_proj` of n_predict of these, one for each head
including head 0). `forward` returns logits of shape `(b, t, n_predict, vocab_size)` with targets, and
`(b, 1, n_predict, vocab_size)`, for the last position, without. The targets still have shape `(b, t)`. Head h at position
j predicts `targets[:, j + h]`, and the loss is the mean cross-entropy over all the pairs (j, h) with j + h < t. The sequence
may be shorter than n_predict. `generate` samples from head 0 and otherwise works as now.""",
    G4,
    "run()",
    ["run(k=1)", "run(k=5, t=2, b=1)", "run(k=4, t=1, b=3)", "run(k=2, t=32, n_embd=20, n_head=2)"],
    [
        (GPT_LAST, GPT_LAST + "    n_predict: int = 1\n"),
        ("        self.lm_head = nn.Linear(", "        self.head_proj = nn.ModuleList(\n            [nn.Linear(config.n_embd, config.n_embd) for _ in range(config.n_predict)]\n        )\n        self.lm_head = nn.Linear("),
        ('tuple[Float[Tensor, "b #t vocab_size"],', 'tuple[Float[Tensor, "b #t n_predict vocab_size"],'),
        ("            logits = self.lm_head(x)\n            loss = F.cross_entropy(\n                logits.view(-1, logits.size(-1)), targets.view(-1), ignore_index=-1\n            )\n",
         "            logits = torch.stack([self.lm_head(p(x)) for p in self.head_proj], dim=2)\n            k = min(self.config.n_predict, t)\n            shifted = torch.stack([F.pad(targets[:, h:], (0, h), value=-1) for h in range(k)], dim=2)\n            loss = F.cross_entropy(\n                logits[:, :, :k].reshape(-1, logits.size(-1)), shifted.reshape(-1), ignore_index=-1\n            )\n"),
        ("            logits = self.lm_head(x[:, [-1], :])  # note", "            x = x[:, [-1], :]\n            logits = torch.stack([self.lm_head(p(x)) for p in self.head_proj], dim=2)  # note"),
        ("logits = logits[:, -1, :] / temperature", "logits = logits[:, -1, 0, :] / temperature"),
    ],
)  # fmt: skip

task(
    "G5", "gpt",
    """Three changes, each with a new field at the end of `GPTConfig`, in this order. `d_emb: int = 0`: if it isn't 0,
the token embedding has `d_emb` dims instead of n_embd. `self.emb_up = nn.Linear(d_emb, n_embd, bias=False)` maps the
embeddings to n_embd before the positions are added, and `self.emb_down = nn.Linear(n_embd, d_emb, bias=False)` maps the
final hidden states back before `lm_head`, which stays tied to the token embedding. If it is 0, there are no such layers.
`d_head: int = 0`: if it isn't 0, each attention head has `d_head` dims, whatever n_embd and n_head are, and n_head
needn't divide n_embd. `qk_norm: bool = False`: if True, the queries and keys of each head go through a `LayerNorm` over
the head's dims (`self.q_norm` and `self.k_norm`, with `bias=config.bias`) before attention.""",
    G,
    "run(d_emb=16, d_head=8, qk_norm=True)",
    ["run()", "run(d_head=5, n_embd=22, n_head=3, b=1)", "run(d_emb=100, n_embd=24, n_head=6, qk_norm=True, t=1)", "run(d_emb=9, n_embd=24, n_head=5, d_head=7, bias=False, qk_norm=True)",
     "m = run(d_emb=9, d_head=20); assert m.lm_head.weight.shape == (65, 9) and m.transformer.wte.weight is m.lm_head.weight; assert m.generate(torch.zeros(1, 3).long(), 2).shape == (1, 5)"],
    [
        (GPT_LAST, GPT_LAST + "    d_emb: int = 0\n    d_head: int = 0\n    qk_norm: bool = False\n"),
        ("        assert config.n_embd % config.n_head == 0\n", "        assert config.d_head != 0 or config.n_embd % config.n_head == 0\n        self.d_head = config.n_embd // config.n_head if config.d_head == 0 else config.d_head\n        self.q_norm = LayerNorm(self.d_head, config.bias) if config.qk_norm else None\n        self.k_norm = LayerNorm(self.d_head, config.bias) if config.qk_norm else None\n"),
        ("self.c_attn = nn.Linear(config.n_embd, 3 * config.n_embd,", "self.c_attn = nn.Linear(config.n_embd, 3 * config.n_head * self.d_head,"),
        ("self.c_proj = nn.Linear(config.n_embd, config.n_embd, bias=config.bias)\n        # reg", "self.c_proj = nn.Linear(config.n_head * self.d_head, config.n_embd, bias=config.bias)\n        # reg"),
        (".split(self.n_embd, dim=2)", ".split(self.n_head * self.d_head, dim=2)"), ("self.n_head, C // self.n_head)", "self.n_head, self.d_head)"),
        ("        # causal self-attention; Self", "        if self.q_norm is not None and self.k_norm is not None:\n            q, k = self.q_norm(q), self.k_norm(k)\n\n        # causal self-attention; Self"),
        (".contiguous().view(B, T, C)", ".contiguous().view(B, T, self.n_head * self.d_head)"),
        ("        self.transformer = nn.ModuleDict(\n", "        d_emb = config.n_embd if config.d_emb == 0 else config.d_emb\n        self.emb_up = nn.Linear(d_emb, config.n_embd, bias=False) if config.d_emb else None\n        self.emb_down = nn.Linear(config.n_embd, d_emb, bias=False) if config.d_emb else None\n        self.transformer = nn.ModuleDict(\n"),
        ("wte=nn.Embedding(config.vocab_size, config.n_embd)", "wte=nn.Embedding(config.vocab_size, d_emb)"), ("self.lm_head = nn.Linear(config.n_embd,", "self.lm_head = nn.Linear(d_emb,"),
        ("# token embeddings of shape (b, t, n_embd)\n", "# token embeddings\n        if self.emb_up is not None:\n            tok_emb = self.emb_up(tok_emb)\n"),
        ("        x = self.transformer.ln_f(x)\n", "        x = self.transformer.ln_f(x)\n        if self.emb_down is not None:\n            x = self.emb_down(x)\n"),
    ],
)  # fmt: skip

task(
    "G6", "gpt",
    """Work on patches of tokens. `GPTConfig` gets a new last field `patch: int = 1`, which divides n_embd. The tokens
are padded at the end with token 0 to a multiple of `patch`, and cut into patches of `patch` tokens. The token embedding
has `n_embd // patch` dims, and a patch's embedding is its tokens' embeddings, concatenated in order. Positions are of
patches: `wpe` has as many rows as a sequence of `block_size` tokens has patches (block_size needn't be a multiple of
patch). `lm_head` is `nn.Linear(n_embd, patch * vocab_size, bias=False)` and isn't tied to the embedding any more. It gives
the logits of each patch's tokens, in order. The interface stays the same: with targets, `forward` returns the logits
`(b, t, vocab_size)` for the t tokens given and the loss over them, and without, `(b, 1, vocab_size)` for the last of the
tokens given. `generate` still works for any number of new tokens.""",
    G,
    "run(patch=4)",
    ["run()", "run(patch=4, t=13)", "run(patch=8, t=3, b=1, n_embd=32)", "run(patch=4, block_size=30, t=30)",
     "m = run(patch=3, n_embd=24, n_head=2, block_size=7, t=7); assert m.transformer.wpe.weight.shape == (3, 24); assert m.generate(torch.zeros(2, 5).long(), 9).shape == (2, 14)",
     """m = run(patch=4, t=7)
i = torch.randint(0, 65, (2, 6)); assert torch.allclose(m(i)[0][:, 0], m(i, i)[0][:, 5], atol=1e-5)"""],
    [
        (GPT_LAST, GPT_LAST + "    patch: int = 1\n"),
        ("        self.config = config\n\n", "        self.config = config\n        assert config.n_embd % config.patch == 0\n        n_patch = (config.block_size + config.patch - 1) // config.patch\n\n"),
        ("wte=nn.Embedding(config.vocab_size, config.n_embd)", "wte=nn.Embedding(config.vocab_size, config.n_embd // config.patch)"), ("wpe=nn.Embedding(config.block_size,", "wpe=nn.Embedding(n_patch,"),
        ("self.lm_head = nn.Linear(config.n_embd, config.vocab_size, bias=False)", "self.lm_head = nn.Linear(config.n_embd, config.patch * config.vocab_size, bias=False)"),
        ("        self.transformer.wte.weight = (\n            self.lm_head.weight\n        )  # https://paperswithcode.com/method/weight-tying\n", ""),
        ("        pos = torch.arange(0, t,", "        p = self.config.patch\n        n = (t + p - 1) // p\n        idx = F.pad(idx, (0, n * p - t))\n        pos = torch.arange(0, n,"),
        ("        tok_emb = self.transformer.wte(idx)", "        tok_emb = self.transformer.wte(idx).view(b, n, self.config.n_embd)"),
        ("        x = self.transformer.ln_f(x)\n", "        x = self.transformer.ln_f(x)\n        every = self.lm_head(x).view(b, n * p, self.config.vocab_size)[:, :t]\n"),
        ("            logits = self.lm_head(x)\n", "            logits = every\n"), ("logits.view(-1, logits.size(-1))", "logits.reshape(-1, logits.size(-1))"), ("self.lm_head(x[:, [-1], :])", "every[:, [-1], :]"),
    ],
)  # fmt: skip

# ---- llama ----

task(
    "L2", "llama",
    """Three changes to `Attention`. (1) `ModelArgs` gets a new last field `head_dim: Optional[int] = None`: the size of
each head, whatever `dim` and `n_heads` are. None means `dim // n_heads`. (2) The queries and keys of each head are
normalized by `self.q_norm` and `self.k_norm`, each an `RMSNorm` over the head's dims with `eps=args.norm_eps`, before the
rotary embedding. (3) The caches put the heads before the positions: `cache_k` and `cache_v` have shape
`(max_batch_size, n_kv_heads, max_seq_len, head_dim)`. `n_kv_heads` must still work.""",
    L,
    "run(head_dim=8, n_kv_heads=2)",
    ["run()", "run(head_dim=24, dim=30, n_heads=2, b=1, s=1)",
     """m = run(head_dim=10, dim=36, n_heads=6, n_kv_heads=3, b=3); a = m.layers[1].attention
assert a.cache_k.shape == a.cache_v.shape == (4, 3, 32, 10) and a.q_norm.weight.shape == (10,)
assert a.cache_k[:3, :, :12].abs().sum((1, 3)).min() > 0 and a.cache_k[:, :, 12:].abs().sum() == 0"""],
    [
        ("    max_seq_len: int = 2048\n", "    max_seq_len: int = 2048\n    head_dim: Optional[int] = None\n\n    def __post_init__(self):\n        if self.head_dim is None:\n            self.head_dim = self.dim // self.n_heads\n"),
        ("        self.head_dim = args.dim // args.n_heads\n", "        self.head_dim = args.head_dim\n"), ("            params.dim // params.n_heads,\n", "            params.head_dim,\n"),
        ("        self.cache_k = torch.zeros(", "        self.q_norm = RMSNorm(self.head_dim, eps=args.norm_eps)\n        self.k_norm = RMSNorm(self.head_dim, eps=args.norm_eps)\n        self.cache_k = torch.zeros("),
        ("                args.max_seq_len,\n                self.n_local_kv_heads,\n", "                self.n_local_kv_heads,\n                args.max_seq_len,\n"),
        ("        xq, xk = apply_rotary_emb(", "        xq, xk = self.q_norm(xq), self.k_norm(xk)\n        xq, xk = apply_rotary_emb("),
        ("self.cache_k[:bsz, start_pos : start_pos + seqlen] = xk\n", "self.cache_k[:bsz, :, start_pos : start_pos + seqlen] = xk.transpose(1, 2)\n"), ("self.cache_v[:bsz, start_pos : start_pos + seqlen] = xv\n", "self.cache_v[:bsz, :, start_pos : start_pos + seqlen] = xv.transpose(1, 2)\n"),
        ("keys = self.cache_k[:bsz, : start_pos + seqlen]\n", "keys = self.cache_k[:bsz, :, : start_pos + seqlen].transpose(1, 2)\n"), ("values = self.cache_v[:bsz, : start_pos + seqlen]\n", "values = self.cache_v[:bsz, :, : start_pos + seqlen].transpose(1, 2)\n"),
    ],
)  # fmt: skip

task(
    "L3", "llama",
    """Let the model see an image. `ModelArgs` gets a new last field `d_img: int = 0`. If it isn't 0, `Transformer` has
`self.img_proj = nn.Linear(d_img, dim, bias=False)`. `Transformer.forward` gets a new last parameter
`image: Optional[Float[Tensor, "bsz n_img d_img"]] = None`. If it's given, `start_pos` is 0, and the projected image
features are put before the token embeddings, so the image takes positions 0 to n_img - 1 and the tokens those after it.
They all go in the cache, and attention is causal over the whole sequence. The logits returned are those of the tokens
only, `(bsz, seqlen, vocab_size)`. A later call without an image continues from the cache, with a `start_pos` that counts
the image's positions too.""",
    """
def run(b=2, s=9, n=5, d_img=24, more=3, **kw):
    torch.manual_seed(0)
    c = dict(dim=64, n_layers=2, n_heads=4, vocab_size=50, multiple_of=16, max_batch_size=4, max_seq_len=32, rope_theta=1e4, d_img=d_img)
    c.update(kw)
    m = M.Transformer(M.ModelArgs(**c)).eval()
    x = torch.randint(0, 50, (b, s + more))
    img = torch.rand(b, n, d_img) if d_img else None
    n = n if d_img else 0
    def f(x, p, i=None):
        return m(x, p) if i is None else m(x, p, i)
    whole = f(x, 0, img)
    assert whole.shape == (b, s + more, 50), whole.shape
    y = [f(x[:, :s], 0, img)] + [f(x[:, i : i + 1], n + i) for i in range(s, s + more)]
    assert torch.allclose(torch.cat(y, 1), whole, atol=1e-4), "the cache changes the logits"
    if d_img:
        assert not torch.allclose(f(x, 0, img + 1), whole, atol=1e-4)
    return m
""",
    "run()", ["run(d_img=0)", "run(s=1, b=1)", "run(n=1, s=1, more=5, n_kv_heads=2)", "run(n=20, s=4, d_img=64)"],
    [
        ("    max_seq_len: int = 2048\n", "    max_seq_len: int = 2048\n    d_img: int = 0\n"),
        ("        self.layers = torch.nn.ModuleList()\n", "        self.img_proj = (\n            nn.Linear(params.d_img, params.dim, bias=False) if params.d_img != 0 else None\n        )\n        self.layers = torch.nn.ModuleList()\n"),
        ('        self, tokens: Int[Tensor, "bsz seqlen"], start_pos: int\n', '        self,\n        tokens: Int[Tensor, "bsz seqlen"],\n        start_pos: int,\n        image: Optional[Float[Tensor, "bsz n_img {self.params.d_img}"]] = None,\n'),
        ("        h = self.tok_embeddings(tokens)\n", "        h = self.tok_embeddings(tokens)\n        n_img = 0\n        if image is not None:\n            assert self.img_proj is not None and start_pos == 0\n            n_img = image.shape[1]\n            h = torch.cat([self.img_proj(image), h], dim=1)\n        seqlen = h.shape[1]\n"),
        ("output = self.output(h).float()", "output = self.output(h[:, n_img:]).float()"),
    ],
)  # fmt: skip

task(
    "L4", "llama",
    """Two changes. (1) Sliding-window attention: `ModelArgs` gets a new last field `window: int = 0`. If it's w > 0, a
position attends to itself and the w - 1 positions before it, and to nothing else. This must hold however the tokens are fed
in: all at once, or in pieces through the cache, one or several at a time. 0 means no limit. (2) `Attention` has a
parameter `self.head_scale` of shape `(n_heads,)`, starting at ones. The output of head i is multiplied by its entry before
the heads are put together for `wo`.""",
    L,
    "run(window=4)",
    ["run()", "run(window=1, b=1, s=1)", "run(window=50, n_kv_heads=2)",
     """m = run(window=3, n_layers=1)
x = torch.randint(0, 50, (1, 10)); y = x.clone(); y[0, 2] = (y[0, 2] + 1) % 50
d = (m(x, 0) - m(y, 0)).abs().sum(-1)[0] > 1e-6
assert d.tolist() == [False] * 2 + [True] * 3 + [False] * 5, d
whole = m(x, 0); parts = torch.cat([m(x[:, :4], 0), m(x[:, 4:7], 4), m(x[:, 7:], 7)], 1)
assert torch.allclose(whole, parts, atol=1e-4)""",
     """m = run(n_heads=2); a = m.layers[0].attention; assert a.head_scale.shape == (2,)
x = torch.randint(0, 50, (2, 5)); y = m(x, 0).clone()
with torch.no_grad(): a.head_scale[1] = 0; a.wo.weight[:, :32] = 0
z = m(x, 0).clone()
with torch.no_grad(): a.wo.weight[:] = 0
assert torch.allclose(m(x, 0), z, atol=1e-5) and not torch.allclose(y, z, atol=1e-5)"""],
    [
        ("    max_seq_len: int = 2048\n", "    max_seq_len: int = 2048\n    window: int = 0\n"),
        ("        self.cache_k = torch.zeros(", "        self.head_scale = nn.Parameter(torch.ones(args.n_heads))\n        self.cache_k = torch.zeros("),
        ("        output = output.transpose(1, 2).contiguous()", "        output = output * self.head_scale[None, :, None, None]\n        output = output.transpose(1, 2).contiguous()"),
        ("            ).type_as(h)\n", "            ).type_as(h)\n        w = self.params.window\n        if w > 0:\n            row = torch.arange(start_pos, start_pos + seqlen)[:, None]\n            col = torch.arange(start_pos + seqlen)[None, :]\n            far = torch.zeros(seqlen, start_pos + seqlen).masked_fill(col <= row - w, float(\"-inf\"))\n            mask = far if mask is None else mask + far\n"),
    ],
)  # fmt: skip

task(
    "L5", "llama",
    """Replace the feed-forward layer by a mixture of experts. `ModelArgs` gets two new last fields, `n_experts: int = 0`
and `experts_per_tok: int = 2`. If n_experts is 0, nothing changes. Otherwise a block's `feed_forward` is a new module
`MoE`, with `self.router = nn.Linear(dim, n_experts, bias=False)` and `self.experts`, an `nn.ModuleList` of n_experts
`FeedForward`s built like the one it replaces. For each position, the experts_per_tok experts with the largest router
scores are chosen, their scores go through a softmax among themselves, and the output is the sum of their outputs with these
weights. experts_per_tok is at most n_experts.""",
    L,
    "run(n_experts=4)",
    ["run()", "run(n_experts=1, experts_per_tok=1, b=1, s=1)", "run(n_experts=3, experts_per_tok=3, dim=36, n_heads=3)",
     """m = run(n_experts=5, experts_per_tok=2); f = m.layers[0].feed_forward
x = torch.rand(2, 3, 64)
with torch.no_grad():
    y, s = f(x), f.router(x)
    for i in range(2):
        for j in range(3):
            v, k = s[i, j].topk(2)
            want = sum(p * f.experts[e](x[i, j]) for p, e in zip(v.softmax(0), k.tolist()))
            assert torch.allclose(y[i, j], want, atol=1e-5)"""],
    [
        ("    max_seq_len: int = 2048\n", "    max_seq_len: int = 2048\n    n_experts: int = 0\n    experts_per_tok: int = 2\n"),
        ("class TransformerBlock(nn.Module):\n", '''class MoE(nn.Module):
    def __init__(
        self,
        n_experts: int,
        experts_per_tok: int,
        dim: int,
        hidden_dim: int,
        multiple_of: int,
        ffn_dim_multiplier: Optional[float],
    ):
        super().__init__()
        assert experts_per_tok <= n_experts
        self.k = experts_per_tok
        self.router = nn.Linear(dim, n_experts, bias=False)
        self.experts = nn.ModuleList(
            [
                FeedForward(dim, hidden_dim, multiple_of, ffn_dim_multiplier)
                for _ in range(n_experts)
            ]
        )

    def forward(self, x: Float[Tensor, "b s dim"]) -> Float[Tensor, "b s dim"]:
        scores = self.router(x)
        top, which = torch.topk(scores, self.k, dim=-1)
        chosen = torch.zeros_like(scores).scatter(-1, which, top.softmax(dim=-1))
        outs = torch.stack([f(x) for f in self.experts], dim=2)
        return (outs * chosen.unsqueeze(-1)).sum(dim=2)


class TransformerBlock(nn.Module):
'''),
        ("        self.feed_forward = FeedForward(\n            dim=args.dim,\n            hidden_dim=4 * args.dim,\n            multiple_of=args.multiple_of,\n            ffn_dim_multiplier=args.ffn_dim_multiplier,\n        )\n",
         "        if args.n_experts == 0:\n            self.feed_forward = FeedForward(\n                args.dim, 4 * args.dim, args.multiple_of, args.ffn_dim_multiplier\n            )\n        else:\n            self.feed_forward = MoE(\n                args.n_experts,\n                args.experts_per_tok,\n                args.dim,\n                4 * args.dim,\n                args.multiple_of,\n                args.ffn_dim_multiplier,\n            )\n"),
    ],
)  # fmt: skip

# ---- mamba ----

task(
    "S2", "mamba",
    """Two changes to `MambaBlock`, each with a new field at the end of `ModelArgs`, in this order.
`bidirectional: bool = False`: if True, everything between the split of `in_proj`'s output and the product with
`F.silu(res)` (the convolution, the activation and the SSM, with the same parameters) is also run on the sequence reversed in
time, and that result is reversed back. The two results are concatenated along the last dim, forward first, each multiplied
by `F.silu(res)`, so `out_proj` takes `2 * d_inner` dims. `dt_groups: int = 1`, which divides d_inner: the step size Δ is
shared by groups of channels. `dt_proj` outputs `d_inner // dt_groups` numbers, and each is the step size of dt_groups
channels in a row.""",
    S,
    "run(bidirectional=True, dt_groups=4)",
    ["run()", "run(dt_groups=2, d_conv=1, l=1)", "run(bidirectional=True, dt_groups=3, d_model=33, expand=3, d_conv=6, l=2, b=1)",
     """m = run(bidirectional=True, dt_groups=64, n_layer=1); k = m.layers[0].mixer
assert k.out_proj.weight.shape == (32, 128) and k.dt_proj.weight.shape == (1, 2), k.dt_proj.weight.shape
a = torch.randint(0, 48, (1, 8)); c = a.clone(); c[0, 7] = (c[0, 7] + 1) % 48
assert (m(a) - m(c)).abs().sum(-1)[0].min() > 0
x = torch.rand(2, 5, 32); y, z = k(x), k(x.flip(1)).flip(1)
with torch.no_grad(): w = k.out_proj.weight; w[:] = torch.cat([w[:, 64:], w[:, :64]], 1).clone()
assert torch.allclose(k(x.flip(1)).flip(1), y, atol=1e-5)"""],
    [
        ("    bias: bool = False\n", "    bias: bool = False\n    bidirectional: bool = False\n    dt_groups: int = 1\n"),
        ("self.dt_proj = nn.Linear(args.dt_rank, args.d_inner, bias=True)", "assert args.d_inner % args.dt_groups == 0\n        self.dt_proj = nn.Linear(args.dt_rank, args.d_inner // args.dt_groups, bias=True)"),
        ("        self.out_proj = nn.Linear(args.d_inner, args.d_model, bias=args.bias)\n", "        if args.bidirectional:\n            self.out_proj = nn.Linear(2 * args.d_inner, args.d_model, bias=args.bias)\n        else:\n            self.out_proj = nn.Linear(args.d_inner, args.d_model, bias=args.bias)\n        self.bidirectional = args.bidirectional\n"),
        ("        delta = F.softplus(self.dt_proj(delta))  # (b, l, d_in)\n", "        delta = F.softplus(self.dt_proj(delta)).repeat_interleave(self.args.dt_groups, dim=-1)\n"),
        ("        x = rearrange(x, \"b l d_in -> b d_in l\")\n", "        y = self.scan(x) * F.silu(res)\n        if self.bidirectional:\n            back = self.scan(x.flip(1)).flip(1) * F.silu(res)\n            return self.out_proj(torch.cat([y, back], dim=-1))\n        return self.out_proj(y)\n\n    def scan(\n        self, x: Float[Tensor, \"b l {self.args.d_inner}\"]\n    ) -> Float[Tensor, \"b l {self.args.d_inner}\"]:\n        l = x.shape[1]\n        x = rearrange(x, \"b l d_in -> b d_in l\")\n"),
        ("        y = self.ssm(x)\n\n        y = y * F.silu(res)\n\n        output = self.out_proj(y)\n\n        return output\n", "        return self.ssm(x)\n"),
    ],
)  # fmt: skip

task(
    "S3", "mamba",
    """Add recurrent inference: one token at a time, in constant time. `Mamba` gets two methods. `init_state(self, b: int)`
returns the state before any token, for a batch of b sequences. `step(self, ids, state)` takes the next token of each
sequence, an int tensor of shape `(b,)`, and a state, and returns `(logits, state)`: the logits have shape `(b, vocab_size)`
and equal those that `forward` gives at that position for the whole sequence so far, and the state is the next one. The
form of the state is up to you, but its size mustn't grow with the number of steps, and `step` mustn't change the state it's
given. It has to work for every config, any `d_conv` included.""",
    S + """
def steps(m, b=2, l=7):
    x = torch.randint(0, 48, (b, l)); whole = m(x); s = m.init_state(b); first = s
    for i in range(l):
        y, s = m.step(x[:, i], s)
        assert y.shape == (b, whole.shape[-1]), y.shape
        assert torch.allclose(y, whole[:, i], atol=1e-4), i
    y, _ = m.step(x[:, 0], first)
    assert torch.allclose(y, whole[:, 0], atol=1e-4), "step changed its state"
""",
    "steps(run())",
    ["steps(run(d_conv=1), b=1)", "steps(run(d_conv=2, d_state=3, expand=1), b=3)", "steps(run(d_conv=9, conv_bias=False, dt_rank=5))", "steps(run(d_model=20, n_layer=1, bias=True, vocab_size=50), l=1)"],
    [
        ("class ResidualBlock(nn.Module):\n", '''    def step(
        self,
        x: Float[Tensor, "b d_model"],
        past: Float[Tensor, "b {self.args.d_inner} {self.args.d_conv-1}"],
        h: Float[Tensor, "b {self.args.d_inner} {self.args.d_state}"],
    ):
        (x, res) = self.in_proj(x).split([self.args.d_inner, self.args.d_inner], dim=-1)
        seen = torch.cat([past, x[:, :, None]], dim=2)
        x = (seen * self.conv1d.weight[:, 0]).sum(dim=-1)
        if self.conv1d.bias is not None:
            x = x + self.conv1d.bias
        x = F.silu(x)
        n = self.args.d_state
        (delta, B, C) = self.x_proj(x).split([self.args.dt_rank, n, n], dim=-1)
        delta = F.softplus(self.dt_proj(delta))[:, :, None]
        h = torch.exp(delta * -torch.exp(self.A_log)) * h + delta * B[:, None] * x[:, :, None]
        y = (h * C[:, None]).sum(dim=-1) + x * self.D
        return self.out_proj(y * F.silu(res)), seen[:, :, 1:], h


class ResidualBlock(nn.Module):
'''),
        ("def generate(\n", '''def init_state(self, b: int):
    a = self.args
    return [
        (torch.zeros(b, a.d_inner, a.d_conv - 1), torch.zeros(b, a.d_inner, a.d_state))
        for _ in range(a.n_layer)
    ]


def step(self, ids, state):
    x, new = self.embedding(ids), []
    for layer, (past, h) in zip(self.layers, state):
        y, past, h = layer.mixer.step(layer.norm(x), past, h)
        x = x + y
        new.append((past, h))
    return self.lm_head(self.norm_f(x)), new


Mamba.init_state, Mamba.step = init_state, step


def generate(
'''),
    ],
)  # fmt: skip

task(
    "S4", "mamba",
    """Add an image classifier, a new class `VisionMamba(nn.Module)` with
`__init__(self, args: ModelArgs, patch: int, channels: int, classes: int, max_side: int)`. `forward` takes images of shape
`(b, channels, h, w)`, for any h and w of at least 1, and returns logits `(b, classes)`. The image is padded with zeros at
the bottom and on the right, so that its sides are multiples of `patch`, and cut into patches, row by row. Each patch is
flattened and goes through `self.embed = nn.Linear(channels * patch * patch, d_model)`. A patch in row i and column j gets
`self.rows[i] + self.cols[j]` added: these are parameters of shape `(max_side, d_model)`, where max_side is the most
patches on a side. A learned class token, `self.cls` of shape `(d_model,)`, is inserted in the middle of the n patches, before
patch n // 2. The sequence goes through `args.n_layer` `ResidualBlock`s and an `RMSNorm`, and
`self.head = nn.Linear(d_model, classes)` maps what comes out at the class token's position to the logits.""",
    """
def run(b=2, c=3, h=16, w=16, p=4, classes=10, side=8, **kw):
    torch.manual_seed(0)
    a = dict(d_model=32, n_layer=1, vocab_size=48); a.update(kw)
    m = M.VisionMamba(M.ModelArgs(**a), p, c, classes, side).eval()
    x = torch.rand(b, c, h, w); y = m(x)
    assert y.shape == (b, classes), y.shape
    z = m(F.pad(x, (0, -w % p, 0, -h % p)))
    assert torch.allclose(y, z, atol=1e-5)
    return m, x
""",
    "run()",
    ["run(h=13, w=30, b=1)", "run(h=1, w=1, c=1, p=5, classes=2)", "run(h=32, w=4, side=8, p=4)", "run(h=9, w=16, p=3, c=2, d_model=24, n_layer=2)",
     """m, x = run(h=8, w=12, p=4, side=3); assert m.rows.shape == m.cols.shape == (3, 32) and m.cls.shape == (32,)
with torch.no_grad():
    y = m(x).clone(); m.cols[2] += 1; assert not torch.allclose(m(x), y); m.cols[2] -= 1
    m.rows[2] += 1; assert torch.allclose(m(x), y, atol=1e-5)
    z = x.clone(); z[:, :, 4:, 4:] += 1  # patches after the class token: a causal model doesn't see them there
    assert torch.allclose(m(z), y, atol=1e-5)
    z = x.clone(); z[:, :, :4, 8:] += 1; assert not torch.allclose(m(z), y, atol=1e-5)"""],
    [
        ("def generate(\n", '''class VisionMamba(nn.Module):
    def __init__(self, args: ModelArgs, patch: int, channels: int, classes: int, max_side: int):
        super().__init__()
        self.patch = patch
        self.embed = nn.Linear(channels * patch * patch, args.d_model)
        self.rows = nn.Parameter(torch.randn(max_side, args.d_model) * 0.02)
        self.cols = nn.Parameter(torch.randn(max_side, args.d_model) * 0.02)
        self.cls = nn.Parameter(torch.randn(args.d_model) * 0.02)
        self.layers = nn.ModuleList([ResidualBlock(args) for _ in range(args.n_layer)])
        self.norm = RMSNorm(args.d_model)
        self.head = nn.Linear(args.d_model, classes)

    def forward(self, x: Float[Tensor, "b channels h w"]) -> Float[Tensor, "b classes"]:
        b, c, h, w = x.shape
        p = self.patch
        rows, cols = (h + p - 1) // p, (w + p - 1) // p
        x = F.pad(x, (0, cols * p - w, 0, rows * p - h))
        x = rearrange(x, "b c (i p) (j q) -> b i j (c p q)", p=p, q=p)
        x = self.embed(x) + self.rows[:rows, None] + self.cols[None, :cols]
        x = x.flatten(1, 2)
        n = rows * cols
        cls = self.cls.expand(b, 1, -1)
        x = torch.cat([x[:, : n // 2], cls, x[:, n // 2 :]], dim=1)
        for layer in self.layers:
            x = layer(x)
        return self.head(self.norm(x)[:, n // 2])


def generate(
'''),
    ],
)  # fmt: skip

# ---- resnet ----

R_LAST = "        norm_layer: Optional[Type[nn.BatchNorm2d]] = None,\n    ) -> None:\n        super().__init__()\n        if norm_layer is None:\n            norm_layer = nn.BatchNorm2d\n        self._norm_layer = norm_layer\n"
RB_LAST = "        norm_layer: Optional[Type[nn.BatchNorm2d]] = None,\n    ) -> None:\n        super().__init__()\n        if norm_layer is None:\n            norm_layer = nn.BatchNorm2d\n        "


def r_init(params: str) -> tuple[str, str]:
    return R_LAST, R_LAST.replace("] = None,\n    ) ->", "] = None,\n" + params + "    ) ->")


task(
    "R2", "resnet",
    """Three changes, as new last parameters of `ResNet.__init__`, in this order. `in_channels: int = 3`: the channels of
the image. `width: int = 64`: the channels after the first convolution. The four layers have `width`, `2 * width`,
`4 * width` and `8 * width` planes. (`width_per_group` keeps its meaning in `Bottleneck`.) `se_ratio: int = 0`: if it isn't
0, every block of both kinds ends with squeeze-and-excitation, after its last norm and before the identity is added. It's a
new module `SE(channels, se_ratio)`: the mean of each channel over the image goes through `fc1`, a Linear to
`max(1, channels // se_ratio)` numbers, a ReLU, `fc2`, a Linear back to `channels`, and a sigmoid, and each channel of the
image is multiplied by its result.""",
    R.replace("torch.rand(b, 3, h, w)", "torch.rand(b, c, h, w)").replace("classes=10)", "classes=10, c=3)"),
    "run(M.ResNet(M.Bottleneck, [1, 1, 1, 1], 10, in_channels=1, width=32, se_ratio=16), c=1)",
    ["run(M.ResNet(M.BasicBlock, [1, 2, 1, 1], 10), h=40)", "run(M.ResNet(M.BasicBlock, [2, 1, 1, 1], 10, in_channels=5, width=24, se_ratio=100), c=5, h=33, w=50)",
     "run(M.ResNet(M.Bottleneck, [1, 1, 2, 1], 4, groups=4, width_per_group=16, width=16, se_ratio=4), b=1, classes=4)",
     "run(M.ResNet(M.Bottleneck, [1, 1, 1, 2], 10, width=48, replace_stride_with_dilation=[False, True, True]), h=41)"],
    [
        ("class BasicBlock(nn.Module):\n", '''class SE(nn.Module):
    def __init__(self, channels: int, se_ratio: int) -> None:
        super().__init__()
        hidden = max(1, channels // se_ratio)
        self.fc1 = nn.Linear(channels, hidden)
        self.fc2 = nn.Linear(hidden, channels)

    def forward(self, x: Float[Tensor, "b channels h w"]) -> Float[Tensor, "b channels h w"]:
        s = x.flatten(2).mean(2)
        s = torch.sigmoid(self.fc2(torch.relu(self.fc1(s))))
        return x * s[:, :, None, None]


class BasicBlock(nn.Module):
'''),
        r_init("        in_channels: int = 3,\n        width: int = 64,\n        se_ratio: int = 0,\n"),
        ("        self._norm_layer = norm_layer\n", "        self._norm_layer = norm_layer\n        self.se_ratio = se_ratio\n"),
        ("        norm_layer: Optional[Type[nn.BatchNorm2d]] = None,\n    ) -> None:\n", "        norm_layer: Optional[Type[nn.BatchNorm2d]] = None,\n        se_ratio: int = 0,\n    ) -> None:\n"),
        ("        self.downsample = downsample\n", "        self.downsample = downsample\n        self.se = SE(planes * self.expansion, se_ratio) if se_ratio != 0 else None\n"),
        ("        if self.downsample is not None:\n            identity", "        if self.se is not None:\n            out = self.se(out)\n\n        if self.downsample is not None:\n            identity"),
        ("        self.inplanes = 64\n", "        self.inplanes = width\n"), ("nn.Conv2d(3, self.inplanes,", "nn.Conv2d(in_channels, self.inplanes,"),
        ("(block, 64, layers[0])", "(block, width, layers[0])"), ("block, 128, layers", "block, 2 * width, layers"), ("block, 256, layers", "block, 4 * width, layers"), ("block, 512, layers", "block, 8 * width, layers"),
        ("nn.Linear(512 * block.expansion,", "nn.Linear(8 * width * block.expansion,"),
        ("                previous_dilation,\n                norm_layer,\n", "                previous_dilation,\n                norm_layer,\n                self.se_ratio,\n"), ("                    norm_layer=norm_layer,\n", "                    norm_layer=norm_layer,\n                    se_ratio=self.se_ratio,\n"),
        ('x: Float[Tensor, "b 3 h w"]', 'x: Float[Tensor, "b in_channels h w"]'),
    ],
)  # fmt: skip

task(
    "R3", "resnet",
    """Add a feature pyramid. `ResNet.__init__` gets a new last parameter `fpn: int = 0`. If it isn't 0, the network has
`self.lateral`, an `nn.ModuleList` of four 1 by 1 convolutions with bias, from the channels that `layer1` to `layer4`
output to `fpn` channels. A new method `features(self, x)` takes images like `forward`'s and returns a tuple of four maps
`(p1, p2, p3, p4)`, each with `fpn` channels and the size of its layer's output. p4 is the lateral convolution of layer4's
output, and each other one is its layer's lateral convolution plus the next map resized to its size, with
`F.interpolate(..., mode="nearest")`. It must work for every image size and config that `forward` works for. `forward` stays
as it is.""",
    R + """
def pyramid(m, c, b=2, h=64, w=64):
    run(m, b, h, w)
    x = torch.rand(b, 3, h, w)
    with torch.no_grad():
        ps = m.features(x); y = m.maxpool(m.relu(m.bn1(m.conv1(x)))); sizes = []
        for l in [m.layer1, m.layer2, m.layer3, m.layer4]:
            y = l(y); sizes.append((b, c, *y.shape[2:]))
        assert [tuple(p.shape) for p in ps] == sizes, ([p.shape for p in ps], sizes)
        assert torch.allclose(ps[3], m.lateral[3](y), atol=1e-4)
""",
    "pyramid(M.ResNet(M.BasicBlock, [1, 1, 1, 1], 10, fpn=32), 32)",
    ["run(M.ResNet(M.BasicBlock, [1, 1, 1, 1], 10))", "pyramid(M.ResNet(M.Bottleneck, [1, 1, 1, 1], 10, fpn=16), 16, h=75, w=33, b=1)",
     "pyramid(M.ResNet(M.Bottleneck, [1, 1, 1, 1], 10, replace_stride_with_dilation=[False, True, True], fpn=8), 8, h=57, w=90)", "pyramid(M.ResNet(M.BasicBlock, [1, 1, 1, 1], 10, fpn=7), 7, h=1, w=100)"],
    [
        r_init("        fpn: int = 0,\n"), ("import torch.nn as nn\n", "import torch.nn as nn\nimport torch.nn.functional as F\n"),
        ("        for m in self.modules():\n            if", "        e = block.expansion\n        if fpn != 0:\n            self.lateral = nn.ModuleList(\n                [nn.Conv2d(c * e, fpn, kernel_size=1) for c in (64, 128, 256, 512)]\n            )\n\n        for m in self.modules():\n            if"),
        ("    def _forward_impl(", '''    def features(self, x: Float[Tensor, "b 3 h w"]):
        x = self.maxpool(self.relu(self.bn1(self.conv1(x))))
        c1 = self.layer1(x)
        c2 = self.layer2(c1)
        c3 = self.layer3(c2)
        c4 = self.layer4(c3)
        p4 = self.lateral[3](c4)
        p3 = self.lateral[2](c3) + F.interpolate(p4, size=c3.shape[2:], mode="nearest")
        p2 = self.lateral[1](c2) + F.interpolate(p3, size=c2.shape[2:], mode="nearest")
        p1 = self.lateral[0](c1) + F.interpolate(p2, size=c1.shape[2:], mode="nearest")
        return p1, p2, p3, p4

    def _forward_impl('''),
    ],
)  # fmt: skip

task(
    "R4", "resnet",
    """Two changes, as new last parameters of `ResNet.__init__`, in this order. `bins: Optional[List[int]] = None`:
spatial pyramid pooling. If it's given, the last feature map is pooled by an adaptive average pooling to k by k for each k in
`bins`, and all of these, flattened, are concatenated and go to `fc`, whose input size changes to match. None means what
[1] does. `small: bool = False`: for small images. The first convolution, `conv1`, has a 3 by 3 kernel, stride 1 and
padding 1, and there's no max pooling. Every image size that works now must still work.""",
    R,
    "run(M.ResNet(M.BasicBlock, [1, 1, 1, 1], 10, bins=[1, 2, 4], small=True), h=32, w=32)",
    ["run(M.ResNet(M.Bottleneck, [1, 1, 1, 1], 10), h=50)", "run(M.ResNet(M.Bottleneck, [1, 1, 1, 1], 6, bins=[3]), h=33, w=7, b=1, classes=6)",
     "m = run(M.ResNet(M.Bottleneck, [1, 1, 1, 1], 10, bins=[2, 5, 1], small=True), h=17, w=9); assert m.fc.weight.shape == (10, 2048 * 30)",
     "run(M.ResNet(M.BasicBlock, [1, 1, 1, 1], 10, small=True, zero_init_residual=True), h=1, w=5)"],
    [
        r_init("        bins: Optional[List[int]] = None,\n        small: bool = False,\n"), ("import torch.nn as nn\n", "import torch.nn as nn\nimport torch.nn.functional as F\n"),
        ("        self.conv1 = nn.Conv2d(3, self.inplanes, kernel_size=7, stride=2, padding=3, bias=False)\n", "        if small:\n            self.conv1 = nn.Conv2d(3, self.inplanes, 3, stride=1, padding=1, bias=False)\n        else:\n            self.conv1 = nn.Conv2d(3, self.inplanes, 7, stride=2, padding=3, bias=False)\n        self.small = small\n        self.bins = [1] if bins is None else bins\n"),
        ("        self.avgpool = nn.AdaptiveAvgPool2d((1, 1))\n        self.fc = nn.Linear(512 * block.expansion, num_classes)\n", "        self.fc = nn.Linear(512 * block.expansion * sum(k * k for k in self.bins), num_classes)\n"),
        ("        x = self.maxpool(x)\n", "        if not self.small:\n            x = self.maxpool(x)\n"),
        ("        x = self.avgpool(x)\n        x = torch.flatten(x, 1)\n", "        x = torch.cat([F.adaptive_avg_pool2d(x, k).flatten(1) for k in self.bins], dim=1)\n"),
    ],
)  # fmt: skip
