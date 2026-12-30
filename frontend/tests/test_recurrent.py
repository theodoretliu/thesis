"""Recurrent layers, whose states are tuples, compared with PyTorch's
(docs/72-recurrent-layers.md)."""

import unittest

from tests.test_hints import report

NET = """
import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor

Pair = tuple[Float[Tensor, "b 5"], Float[Tensor, "b 5"]]

class Net(nn.Module):
    def __init__(self):
        super().__init__()
        self.lstm = nn.LSTM(3, 5, 2, batch_first=True)
        self.both = nn.GRU(3, 5, bidirectional=True)
        self.cell = nn.LSTMCell(3, 5)

    def forward(self, x: Float[Tensor, "b t 3"], s: Pair) -> Float[Tensor, "SHAPE"]:
        BODY
"""


class Recurrent(unittest.TestCase):
    def check(self, shape: str, *body: str) -> str:
        r = report(NET.replace("SHAPE", shape).replace("BODY", "\n        ".join(body)))
        self.assertFalse([n for n in r.notes if "not checked" in n])
        return "\n".join(r.errors)

    def test_what_they_give(self):
        for shape, *body in [
            ("b t 5", "return self.lstm(x)[0]"),
            ("2 b 5", "return self.lstm(x)[1][0]"),
            ("2 b 5", "out, (h, c) = self.lstm(x, None)", "return h + c"),
            ("t b 10", "out, h = self.both(x.transpose(0, 1))", "return out"),
            ("2 b 5", "out, h = self.both(x.transpose(0, 1))", "return h"),
            ("2 5", "return self.lstm(x[0])[1][1]"),
            ("b 5", "h, c = self.cell(x[:, 0])", "return h + c"),
            ("5", "return self.cell(x[0, 0])[0]"),
        ]:
            with self.subTest(body):
                self.assertEqual(self.check(shape, *body), "")
                self.assertIn("return value", self.check("7 b", *body))

    def test_states(self):
        last = "return out[:, -1]"
        for right, *body in [
            (True, "h = torch.zeros(2, len(x), 5)", "out, _ = self.lstm(x, (h, h))"),
            (True, "h = torch.zeros(2, len(x), 5)", "s = (h, h)", "out, _ = self.lstm(x, s)"),
            (True, "out, s = self.lstm(x)", "out, s = self.lstm(x, s)"),
            (True, "out, (h, c) = self.lstm(x)", "out, _ = self.lstm(x, hx=(h, c))"),
            (False, "h = torch.zeros(1, len(x), 5)", "out, _ = self.lstm(x, (h, h))"),
            (False, "h = torch.zeros(2, x.size(1), 5)", "out, _ = self.lstm(x, (h, h))"),
            (False, "h = torch.zeros(2, 5)", "out, _ = self.lstm(x, (h, h))"),
            (False, "h = torch.zeros(2, len(x), 5)", "out, _ = self.lstm(x, (h, h, h))"),
            (False, "out, _ = self.lstm(x, s)"),
        ]:
            with self.subTest(body):
                (self.assertEqual if right else self.assertNotEqual)(
                    self.check("b 5", *body, last), ""
                )

    def test_a_loop_carries_a_tuple(self):
        loop = ["for i in range(x.size(1)):", "    s = self.cell(x[:, i], s)"]
        self.assertEqual(self.check("b 5", *loop, "return s[0]"), "")
        self.assertEqual(self.check("b 5", *loop, "h, c = s", "return self.forward(x, s) + c"), "")
        self.assertIn(
            "LSTMCell", self.check("b 5", loop[0], "    s = self.cell(x[i], s)", "return s[0]")
        )

    def test_no_time_steps(self):
        self.assertIn("overload", self.check("b 5", "return self.lstm(x[:, :0])[0][:, 0]"))

    def test_an_array_of_ints(self):
        self.assertNotEqual(self.check("b t 5", "return self.lstm(x.long())[0]"), "")


class TypeNames(unittest.TestCase):
    def errors(self, code: str) -> str:
        start = "import torch\nfrom typing import Optional\nfrom jaxtyping import Float\n"
        return "\n".join(report(f"{start}from torch import Tensor\n{code}").errors)

    def test_named_types(self):
        names = 'A = Float[Tensor, "b n"]\nTwo = tuple[A, A]\nMaybe = Optional[A]\n'
        names += "Size = tuple[int, int]\n"
        self.assertEqual(self.errors(names + "def f(p: Two) -> A:\n    return p[0] + p[1]\n"), "")
        self.assertIn("f", self.errors(names + "def f(p: Two) -> A:\n    return p[0].T @ p[1]\n"))
        self.assertEqual(
            self.errors(
                names + 'def f(x: A, y: Maybe = None, z: "A | None" = None) -> A:\n'
                "    return x if y is None else x + y\n"
            ),
            "",
        )
        self.assertEqual(
            self.errors(
                names + 'def f(n: Size) -> Float[Tensor, "{n[0]} {n[1]}"]:\n'
                "    return torch.zeros(n[0], n[1])\n"
            ),
            "",
        )

    def test_each_function_has_its_own_dims(self):
        code = 'A = Float[Tensor, "b n"]\ndef f(x: A) -> A:\n    return x\n'
        self.assertEqual(self.errors(code + "f(torch.zeros(2, 3))\nf(torch.zeros(4, 5))\n"), "")

    def test_a_name_that_changes_is_not_one(self):
        code = 'A = Float[Tensor, "n"]\nA = Float[Tensor, "n n"]\ndef f(x: A) -> A:\n    return x\n'
        self.assertIn("unsupported annotation", self.errors(code))


if __name__ == "__main__":
    unittest.main()
