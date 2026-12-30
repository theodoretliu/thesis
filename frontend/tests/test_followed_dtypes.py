"""Dtypes that are followed through attributes, datasets, networks and results
(docs/66-followed-dtypes.md). Each of these scripts was run in PyTorch."""

import textwrap
import unittest

from tests.test_checks import report

START = """
from torch.utils.data import DataLoader, Dataset, TensorDataset, random_split


class Words(Dataset):
    def __init__(self, data, n):
        self.data = data
        self.n = n

    def __len__(self):
        return len(self.data) - self.n

    def __getitem__(self, i):
        return self.data[i : i + self.n], self.data[i + 1 : i + self.n + 1]


class Embed(nn.Module):
    def __init__(self):
        super().__init__()
        self.embed = nn.Embedding(50, 8)
        self.out = nn.Linear(8, 50)

    def forward(self, idx):
        return self.out(self.embed(idx))


class Layers(nn.Module):
    def __init__(self):
        super().__init__()
        self.layers = nn.ModuleList([nn.Linear(4, 4) for _ in range(3)])
        self.out = nn.Linear(4, 4)

    def forward(self, x):
        for layer in self.layers:
            x = layer(x)
        return self.out(x)


class Child(Layers):
    def __init__(self):
        super().__init__()
        self.out = nn.Embedding(4, 4)

    def forward(self, x):
        return self.out(x.argmax(-1))


class Shifted(nn.Module):
    def __init__(self, by):
        super().__init__()
        self.by = by
        self.scale = nn.Linear(4, 4)

    def forward(self, x):
        return x + self.scale(self.by)


def run(net, x):
    return net(x)


ids = torch.arange(100) % 50
x = torch.randn(2, 4)
"""


class Followed(unittest.TestCase):
    def dtype_errors(self, code: str) -> "list[str]":
        errors = report(START + textwrap.dedent(code)).errors
        return [e for e in errors if "array of" in e and "dtype" not in e.split(":")[0]]

    def test_refused(self):
        for code, message in [
            ("Embed()(ids[None] / 2)", "an `Embedding` takes int64"),
            ("Words(ids, 5)[0][0].mean()", "`mean` takes an array of floats"),
            (
                "for a, b in DataLoader(Words(ids / 2, 5), batch_size=4):\n    Embed()(a)",
                "an `Embedding` takes int64",
            ),
            (
                "for batch in DataLoader(Words(ids, 5), batch_size=4):\n"
                "    a, b = batch\n    b.mean()",
                "`mean` takes an array of floats, and `b` is an array of int64",
            ),
            (
                "one, two = random_split(TensorDataset(ids, ids), [60, 40])\n"
                "for a, b in DataLoader(two, batch_size=6):\n    b.mean()",
                "`mean` takes an array of floats, and `b` is an array of int64",
            ),
            ("Layers()(x.double())", "the weights of a `Linear` are float32"),
            ("Layers()(ids[:8].view(2, 4))", "a `Linear` takes floats"),
            ("Layers().to('cpu').eval()(x.double())", "the weights of a `Linear` are float32"),
            ("nn.Sequential(nn.ReLU(), Layers())(x.double())", "are float32"),
            ("Shifted(torch.zeros(4).double())(x)", "the weights of a `Linear` are float32"),
            # the function converts what it's given, and that's an array in each call
            ("def half(x):\n    return x.half()\nrun(Layers(), half(x))", "are float32"),
        ]:
            with self.subTest(code):
                self.assertIn(message, "\n".join(self.dtype_errors(code)))

    def test_right(self):
        for code in [
            "for a, b in DataLoader(Words(ids, 5), batch_size=4):\n    Embed()(a)",
            "for batch in DataLoader(TensorDataset(ids, ids), batch_size=4):\n    batch.append(1)",
            "Child()(x.double())",
            "Shifted(torch.zeros(4))(x)",
            "Shifted(torch.zeros(4))(x.int())",
            # the weights are converted too
            "net = Layers().double()\nnet(x.double())",
            "net = Layers()\nnet.to(torch.float64)\nnet(x.double())",
            "def double(m):\n    return m.double()\ndouble(Layers())(double(x))",
            # the attribute is replaced, by its name or from outside
            "s = Shifted(torch.zeros(4).double())\ns.by = torch.zeros(4)\ns(x)",
            "s = Shifted(torch.zeros(4).double())\nsetattr(s, 'by', torch.zeros(4))\ns(x)",
            # only after the first time around
            "y = ids[:4]\nfor i in range(3):\n    if i > 0:\n        y.mean()\n    y = x[0]",
        ]:
            with self.subTest(code):
                self.assertEqual(self.dtype_errors(code), [])

    def test_batches_of_other_things(self):
        code = (
            "for a, b in DataLoader(TensorDataset(enumerate, ids), batch_size=4):\n    Embed()(a)"
        )
        errors = "\n".join(report(START + code).errors)
        self.assertIn("takes an array here, and `idx` is a class", errors)

    def test_results(self):
        """A function's result has the dtype that its annotation says."""
        r = report("""
            def one(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                return x.long()

            def two(x: Float[Tensor, "n"]) -> Tuple[Float[Tensor, "n"], Int[Tensor, "n"]]:
                return x, x > 0

            def right(x: Float[Tensor, "n"]) -> Tuple[Float[Tensor, "n"], Int[Tensor, "n"]]:
                return x.double(), x.long()
        """)
        text = "\n".join(r.errors)
        self.assertIn("this returns an array of floats, and `x.long()` is one of int64", text)
        self.assertIn("this returns an array of ints, and `x > 0` is one of bools", text)
        self.assertNotIn("right", text)
