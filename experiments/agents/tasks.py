"""The edits: what's asked, what the agent may run, the hidden tests, and a
solution, which shows that the tests can be passed."""

from dataclasses import dataclass, field


@dataclass
class Task:
    id: str
    model: str
    prompt: str
    setup: str  # defines what the runs below use
    smoke: str  # one ordinary config, which the agent can run
    hidden: list = field(default_factory=list)  # other configs
    solution: list = field(default_factory=list)  # (old, new) replacements


TASKS = []


def task(*args, **kwargs):
    TASKS.append(Task(*args, **kwargs))


# ---- transformer ----

T = """
def run(b=2, s=11, t=7, vocab=50, grad=False, **kw):
    torch.manual_seed(0)
    m = M.Transformer(vocab, **kw).eval()
    src, tgt = torch.randint(1, vocab, (b, s)), torch.randint(1, vocab, (b, t))
    sm, tm = M.make_masks(src, tgt, 0)
    y = m(src, tgt, sm, tm)
    assert y.shape == (b, t, vocab), y.shape
    return m
"""

task(
    "T1", "transformer",
    """Add grouped-query attention. `MultiHeadedAttention.__init__` gets a new last parameter
`n_kv: Optional[int] = None`, the number of key/value heads (None means `h`). It divides `h`. The keys and values are
projected to `n_kv` heads of `d_k` dims, by `w_k` and `w_v`, and each of those heads serves `h // n_kv` query heads.
`Transformer.__init__` gets the same new last parameter, and all of its attention layers use it.""",
    T,
    "run(n_layers=2, d_model=64, d_ff=128, h=4, n_kv=2)",
    [
        "run(n_layers=1, d_model=64, d_ff=128, h=4)",
        "run(n_layers=1, d_model=48, d_ff=128, h=6, n_kv=1, b=1)",
        """m = run(n_layers=1, d_model=48, d_ff=128, h=6, n_kv=3, b=3, s=1, t=5)
a = m.encoder.layers[0].self_attn
assert a.w_k.weight.shape == (24, 48) and a.w_v.weight.shape == (24, 48) and a.w_q.weight.shape == (48, 48)""",
        "run(n_layers=1, d_model=40, d_ff=30, h=4, n_kv=4, t=1)",
    ],
    [
        ("    def __init__(self, h: int, d_model: int, dropout: float = 0.1):",
         "    def __init__(\n        self, h: int, d_model: int, dropout: float = 0.1, n_kv: Optional[int] = None\n    ):"),
        ("        self.d_k = d_model // h\n",
         "        self.d_k = d_model // h\n        self.n_kv = h if n_kv is None else n_kv\n        assert h % self.n_kv == 0\n"),
        ("self.w_k = nn.Linear(d_model, d_model)", "self.w_k = nn.Linear(d_model, self.n_kv * self.d_k)"),
        ("self.w_v = nn.Linear(d_model, d_model)", "self.w_v = nn.Linear(d_model, self.n_kv * self.d_k)"),
        ("self.w_k(key).view(nbatches, -1, self.h, self.d_k).transpose(1, 2)",
         "self.w_k(key).view(nbatches, -1, self.n_kv, self.d_k).transpose(1, 2)\n        k = k.repeat_interleave(self.h // self.n_kv, dim=1)"),
        ("self.w_v(value).view(nbatches, -1, self.h, self.d_k).transpose(1, 2)",
         "self.w_v(value).view(nbatches, -1, self.n_kv, self.d_k).transpose(1, 2)\n        v = v.repeat_interleave(self.h // self.n_kv, dim=1)"),
        ("h: int, dropout: float):", "h: int, dropout: float, n_kv: Optional[int] = None):"),
        ("MultiHeadedAttention(h, d_model, dropout)", "MultiHeadedAttention(h, d_model, dropout, n_kv)"),
        ("Layer(d_model, d_ff, h, dropout)", "Layer(d_model, d_ff, h, dropout, n_kv)"),
        ("        dropout: float = 0.1,\n    ):", "        dropout: float = 0.1,\n        n_kv: Optional[int] = None,\n    ):"),
        ("coder(n_layers, d_model, d_ff, h, dropout)", "coder(n_layers, d_model, d_ff, h, dropout, n_kv)"),
    ],
)  # fmt: skip

# ---- gpt ----

G = """
def run(b=2, t=16, **kw):
    torch.manual_seed(0)
    c = dict(block_size=32, vocab_size=65, n_layer=2, n_head=4, n_embd=64)
    c.update(kw)
    c = M.GPTConfig(**c)
    m = M.GPT(c).eval()
    idx = torch.randint(0, c.vocab_size, (b, t))
    y, loss = m(idx, idx)
    assert y.shape == (b, t, c.vocab_size) and loss.shape == (), y.shape
    y, loss = m(idx)
    assert y.shape == (b, 1, c.vocab_size) and loss is None, y.shape
    return m
"""

task(
    "G1", "gpt",
    """Let attention be local, in blocks. `GPTConfig` gets a new last field `window: int = 0`. If it's 0, nothing
changes. If it's w > 0, `CausalSelfAttention` cuts the sequence into consecutive blocks of w positions, starting at
position 0, and each position attends causally within its own block only. The last block may be shorter than w when the
sequence length isn't a multiple of w: that must work too. The dropout and the projections stay as they are.""",
    G,
    "run(window=8)",
    [
        "run()",
        "run(window=8, t=13)",
        "run(window=5, t=3, b=1, n_head=2, n_embd=24)",
        "run(window=32, t=32, bias=False); run(window=1, t=7)",
        """m = run(window=4, t=10, n_layer=1)
a = torch.randint(0, 65, (1, 10)); c = a.clone(); c[0, 1] = (c[0, 1] + 1) % 65
d = (m(a, a)[0] - m(c, c)[0]).abs().sum(-1)[0] > 1e-6
assert d.tolist() == [False, True, True, True] + [False] * 6, d""",
    ],
    [
        ("        self.n_embd = config.n_embd\n",
         "        self.n_embd = config.n_embd\n        self.window = config.window\n"),
        ("        B, T, C = x.size()  # batch size, sequence length, embedding dimensionality (n_embd)\n",
         "        if self.window == 0:\n            return self.attend(x)\n        b, t, c = x.size()\n        w = self.window\n"
         "        n = (t + w - 1) // w\n        x = F.pad(x, (0, 0, 0, n * w - t)).view(b * n, w, c)\n"
         "        return self.attend(x).view(b, n * w, c)[:, :t]\n\n"
         "    def attend(self, x: Float[Tensor, \"b t n_embd\"]) -> Float[Tensor, \"b t n_embd\"]:\n"
         "        B, T, C = x.size()  # batch size, sequence length, embedding dimensionality (n_embd)\n"),
        ("False: a bit better and faster\n    )\n", "False: a bit better and faster\n    )\n    window: int = 0\n"),
    ],
)  # fmt: skip

task(
    "G2", "gpt",
    """Add prefix tuning. `GPTConfig` gets a new last field `n_prefix: int = 0`. `GPT` has a parameter
`self.prefix` of shape `(n_prefix, n_embd)`, whose rows are put in front of the token embeddings of each sequence in the
batch, before the positions are added: the prefix takes positions 0 to n_prefix - 1, and the tokens those after it. The
prefix and the tokens together must fit in `block_size`. The logits and the loss are for the tokens only, so their shapes
stay as they are, and `generate` still works for any number of new tokens.""",
    G,
    "run(n_prefix=4)",
    [
        "run()",
        "run(n_prefix=5, t=27, b=3)",
        "run(n_prefix=1, t=1, b=1, n_embd=36, n_head=3)",
        """m = run(n_prefix=6, block_size=16, t=9)
assert m.prefix.shape == (6, 64)
y = m.generate(torch.zeros(2, 5, dtype=torch.long), 12, top_k=3)
assert y.shape == (2, 17), y.shape""",
    ],
    [
        ("False: a bit better and faster\n    )\n", "False: a bit better and faster\n    )\n    n_prefix: int = 0\n"),
        ("        self.lm_head = nn.Linear(", "        self.prefix = nn.Parameter(torch.randn(config.n_prefix, config.n_embd) * 0.02)\n        self.lm_head = nn.Linear("),
        ("        assert t <= self.config.block_size, (", "        n = self.config.n_prefix\n        assert n + t <= self.config.block_size, ("),
        ("torch.arange(0, t, dtype", "torch.arange(0, n + t, dtype"),
        ("# token embeddings of shape (b, t, n_embd)\n",
         "# token embeddings of shape (b, t, n_embd)\n        tok_emb = torch.cat((self.prefix.unsqueeze(0).expand(b, -1, -1), tok_emb), dim=1)\n"),
        ("        x = self.transformer.ln_f(x)\n", "        x = self.transformer.ln_f(x)[:, n:]\n"),
        ("            idx_cond = (\n                idx if idx.size(1) <= self.config.block_size else idx[:, -self.config.block_size :]\n            )\n",
         "            room = self.config.block_size - self.config.n_prefix\n            idx_cond = idx if idx.size(1) <= room else idx[:, -room:]\n"),
    ],
)  # fmt: skip

# ---- llama ----

L = """
def run(b=2, s=9, more=3, **kw):
    torch.manual_seed(0)
    c = dict(dim=64, n_layers=2, n_heads=4, vocab_size=50, multiple_of=16, max_batch_size=4, max_seq_len=32, rope_theta=1e4)
    c.update(kw)
    m = M.Transformer(M.ModelArgs(**c)).eval()
    x = torch.randint(0, 50, (b, s + more))
    whole = m(x, 0)
    assert whole.shape == (b, s + more, 50), whole.shape
    y = [m(x[:, :s], 0)] + [m(x[:, i : i + 1], i) for i in range(s, s + more)]
    assert torch.allclose(torch.cat(y, 1), whole, atol=1e-4), "the cache changes the logits"
    return m
"""

task(
    "L1", "llama",
    """Make the size of an attention head a setting. `ModelArgs` gets a new last field
`head_dim: Optional[int] = None`. None means `dim // n_heads`, as now. Otherwise each head has `head_dim` dims, whatever
`dim` and `n_heads` are (head_dim is even), and `n_heads * head_dim` needn't be `dim`. Everything that depends on the size
of a head must follow, and `n_kv_heads` must still work.""",
    L,
    "run(head_dim=32)",
    [
        "run()",
        "run(head_dim=6, n_kv_heads=2, b=1)",
        """m = run(dim=50, head_dim=20, n_heads=3, n_kv_heads=1, b=3, s=1)
assert m.layers[0].attention.wq.weight.shape == (60, 50), m.layers[0].attention.wq.weight.shape""",
        "run(dim=48, n_heads=6, head_dim=8, n_kv_heads=3)",
    ],
    [
        ("    max_seq_len: int = 2048\n",
         "    max_seq_len: int = 2048\n    head_dim: Optional[int] = None\n\n    def __post_init__(self):\n        if self.head_dim is None:\n            self.head_dim = self.dim // self.n_heads\n"),
        ("        self.head_dim = args.dim // args.n_heads\n", "        self.head_dim = args.head_dim\n"),
        ("            params.dim // params.n_heads,\n", "            params.head_dim,\n"),
    ],
)  # fmt: skip

# ---- mamba ----

S = """
def run(b=2, l=12, **kw):
    torch.manual_seed(0)
    c = dict(d_model=32, n_layer=2, vocab_size=48)
    c.update(kw)
    c = M.ModelArgs(**c)
    m = M.Mamba(c).eval()
    y = m(torch.randint(0, 48, (b, l)))
    assert y.shape == (b, l, c.vocab_size), y.shape
    return m
"""

task(
    "S1", "mamba",
    """Let the convolution be dilated. `ModelArgs` gets a new last field `dilation: int = 1`, the dilation of
`MambaBlock`'s `conv1d`. The convolution must stay causal (the output at a position depends on the input there and
before, never after), and the sequence length must stay the same, for any kernel size and dilation. `generate` must
still work.""",
    S,
    "run(dilation=2)",
    [
        "run()",
        "run(dilation=3, d_conv=2, l=5)",
        "run(dilation=4, d_conv=5, l=3, b=1); run(dilation=2, d_conv=1, l=1)",
        """m = run(dilation=3, n_layer=1, l=14)
a = torch.randint(0, 48, (1, 14)); c = a.clone(); c[0, 6] = (c[0, 6] + 1) % 48
d = (m(a) - m(c)).abs().sum(-1)[0]
assert d[:6].max() == 0 and d[6] > 0, d""",
        "m = run(dilation=5); assert M.generate(m, torch.zeros(1, 2, dtype=torch.long), 3).shape == (1, 5)",
    ],
    [
        ("    bias: bool = False\n", "    bias: bool = False\n    dilation: int = 1\n"),
        ("            padding=args.d_conv - 1,\n", "            padding=(args.d_conv - 1) * args.dilation,\n            dilation=args.dilation,\n"),
    ],
)  # fmt: skip

# ---- resnet ----

R = """
def run(m, b=2, h=64, w=64, classes=10):
    m = m.eval()
    with torch.no_grad():
        y = m(torch.rand(b, 3, h, w))
    assert y.shape == (b, classes), y.shape
    return m
"""

task(
    "R1", "resnet",
    """Use the downsampling of ResNet-D. `ResNet.__init__` gets a new last parameter `avg_down: bool = False`. If
it's True, a `downsample` whose stride isn't 1 is an average pooling with a 2 by 2 window and that stride (which is 2),
then a 1 by 1 convolution with stride 1, then the norm. A `downsample` with stride 1 stays as it is. The network must
work for every image size that it works for now, odd ones too, for both kinds of block, and with
`replace_stride_with_dilation`.""",
    R,
    "run(M.ResNet(M.BasicBlock, [1, 1, 1, 1], 10, avg_down=True))",
    [
        "run(M.ResNet(M.Bottleneck, [1, 2, 1, 1], 10), h=33, w=47)",
        "run(M.ResNet(M.BasicBlock, [1, 1, 1, 1], 10, avg_down=True), h=33, w=47)",
        "run(M.ResNet(M.Bottleneck, [2, 1, 1, 1], 7, avg_down=True), h=100, w=75, b=1, classes=7)",
        "run(M.ResNet(M.Bottleneck, [1, 1, 1, 1], 10, replace_stride_with_dilation=[False, True, True], avg_down=True), h=50, w=70)",
        "run(M.ResNet(M.BasicBlock, [1, 1, 1, 1], 10, avg_down=True), h=1, w=8)",
    ],
    [
        ("        norm_layer: Optional[Type[nn.BatchNorm2d]] = None,\n    ) -> None:\n        super().__init__()\n        if norm_layer is None:\n            norm_layer = nn.BatchNorm2d\n        self._norm_layer = norm_layer\n",
         "        norm_layer: Optional[Type[nn.BatchNorm2d]] = None,\n        avg_down: bool = False,\n    ) -> None:\n        super().__init__()\n        if norm_layer is None:\n            norm_layer = nn.BatchNorm2d\n        self._norm_layer = norm_layer\n        self.avg_down = avg_down\n"),
        ("            downsample = nn.Sequential(\n                conv1x1(self.inplanes, planes * block.expansion, stride),\n                norm_layer(planes * block.expansion),\n            )\n",
         "            if self.avg_down and stride != 1:\n                downsample = nn.Sequential(\n                    nn.AvgPool2d(2, stride, ceil_mode=True, count_include_pad=False),\n                    conv1x1(self.inplanes, planes * block.expansion),\n                    norm_layer(planes * block.expansion),\n                )\n"
         "            else:\n                downsample = nn.Sequential(\n                    conv1x1(self.inplanes, planes * block.expansion, stride),\n                    norm_layer(planes * block.expansion),\n                )\n"),
    ],
)  # fmt: skip

from hard import HARD  # noqa: E402

TASKS += HARD
