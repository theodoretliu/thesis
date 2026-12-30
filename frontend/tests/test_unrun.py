"""Networks that nothing in a file runs, tried on some inputs (docs/74-unrun-networks.md)."""

import tempfile
import textwrap
import unittest
from pathlib import Path

from shapecheck.cli import DEFAULT_CHECKER, DEFAULT_STUBS, check_file
from shapecheck.translate import load_stubs

STUBS = load_stubs([DEFAULT_STUBS])
START = "import torch\nimport torch.nn as nn\nimport torch.nn.functional as F\n"


def network(layers: str, forward: str, name: str = "Net", args: str = "") -> str:
    """A network whose layers and forward are these lines."""
    init = textwrap.indent(textwrap.dedent(layers).strip(), " " * 8)
    body = textwrap.indent(textwrap.dedent(forward).strip(), " " * 8)
    return (
        f"\nclass {name}(nn.Module):\n    def __init__(self{args}):\n"
        f"        super().__init__()\n{init}\n\n    def forward(self, x):\n{body}\n"
    )


def lenet(size: int, second: int = 120) -> str:
    """A LeNet for images that are size by size after its convolutions."""
    return network(
        f"""
        self.conv1 = nn.Conv2d(3, 6, 5)
        self.conv2 = nn.Conv2d(6, 16, 5)
        self.fc1 = nn.Linear(16 * {size} * {size}, 120)
        self.fc2 = nn.Linear({second}, 10)
        """,
        """
        x = F.max_pool2d(F.relu(self.conv1(x)), 2)
        x = F.max_pool2d(F.relu(self.conv2(x)), 2)
        x = x.view(x.size(0), -1)
        return self.fc2(F.relu(self.fc1(x)))
        """,
    )


class Unrun(unittest.TestCase):
    def report(self, *code: str):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "model.py"
            path.write_text(START + "".join(code))
            return check_file(path, STUBS, DEFAULT_CHECKER)

    def works(self, *code: str):
        r = self.report(*code)
        self.assertEqual((r.errors, r.tried), ([], ["Net"]))

    def unsure(self, *code: str):
        """No input was found, and that isn't an error."""
        r = self.report(*code)
        self.assertEqual((r.errors, r.tried), ([], []))

    def rejects(self, message: str, *code: str):
        r = self.report(*code)
        self.assertIn(message, "\n".join(map(str, r.errors)))
        self.assertIn("in Net.forward, for any input", "\n".join(map(str, r.errors)))

    def test_images_of_any_size(self):
        layers = "self.conv = nn.Conv2d(3, 8, 3)\nself.fc = nn.Linear({}, 10)"
        forward = "return self.fc(self.conv(x).mean((2, 3)))"
        self.works(network(layers.format(8), forward))
        self.rejects("expected in_features = 9, got 8", network(layers.format(9), forward))

    def test_images_of_one_size(self):
        self.works(lenet(5))  # 32 by 32
        self.rejects("expected in_features = 84, got 120", lenet(5, 84))

    def test_an_unusual_size(self):
        # 48 by 48 isn't tried, and what's tried doesn't fit
        self.unsure(lenet(9))

    def test_a_size_that_comes_from_the_input(self):
        # at 16 by 16, 16 * 1 * 1 are left: the 1s are only due to what was tried
        self.unsure(lenet(9).replace("16 * 9 * 9", "1296"))

    def test_tokens(self):
        layers = "self.e = nn.Embedding(50, 8)\nself.rnn = nn.LSTM({}, 6, batch_first=True)"
        forward = "x, _ = self.rnn(self.e(x))\nreturn x[:, -1]"
        self.works(network(layers.format(8), forward))
        self.rejects("expected input_size = 7, got 8", network(layers.format(7), forward))

    def test_vectors(self):
        layers = "self.a = nn.Linear(12, 5)\nself.b = nn.Linear({}, 3)"
        forward = "return self.b(torch.relu(self.a(x)))"
        self.works(network(layers.format(5), forward))
        self.rejects("expected in_features = 6, got 5", network(layers.format(6), forward))

    def test_a_residual_that_does_not_fit(self):
        forward = "return self.a(x) + self.b(x)"
        layers = "self.a = nn.Conv2d(3, 8, 3, padding=1)\nself.b = nn.Conv2d(3, {}, 1)"
        self.works(network(layers.format(8), forward))
        self.rejects("Net.forward", network(layers.format(6), forward))

    def test_what_a_stub_asserts_is_not_enough(self):
        # chunk gives pieces of 9, 9 and 8, which only the stub rejects
        self.unsure(
            network(
                "self.a = nn.Linear(8, 26)",
                "q, k, v = self.a(x).chunk(3, dim=-1)\nreturn q",
            )
        )

    def test_the_furthest_try_counts(self):
        # as [b, 8, t], it passes the transpose, but only as tokens does it fit so far
        self.rejects(
            "expected input_size = 7, got 8",
            network(
                """
                self.e = nn.Embedding(20, 8)
                self.k = nn.Conv1d(8, 8, 3, padding=1)
                self.r = nn.LSTM(7, 8, batch_first=True)
                """,
                """
                x = self.e(x)
                x = self.k(x.transpose(1, 2)).transpose(1, 2)
                x, _ = self.r(x)
                return x
                """,
            ),
        )

    def test_defaults(self):
        layers = "self.a = nn.Linear(12, n)\nself.b = nn.Linear({}, 3)"
        forward = "return self.b(self.a(x))"
        self.works(network(layers.format("n"), forward, args=", n=5"))
        self.rejects("Net.forward", network(layers.format("6"), forward, args=", n=5"))
        # nothing says what n is
        self.unsure(network(layers.format("6"), forward, args=", n"))

    def test_networks_that_run_are_not_tried(self):
        code = network("self.a = nn.Linear(4, 5)", "return self.a(x)")
        r = self.report(code, "\nnet = Net()\nnet(torch.zeros(2, 4))\n")
        self.assertEqual((r.errors, r.tried), ([], []))


if __name__ == "__main__":
    unittest.main()
