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

    def rejects_any(self, message: str, *code: str):
        found = "\n".join(map(str, self.report(*code).errors))
        self.assertIn("in Net.forward, for any arguments and input", found)
        self.assertIn(message, found)

    def test_arguments(self):
        layers = "self.a = nn.Linear(size, {})\nself.b = nn.Linear(hidden, 3)"
        forward = "return self.b(self.a(x))"
        args = ", size, hidden"
        self.works(network(layers.format("hidden"), forward, args=args))
        self.rejects_any(
            "expected in_features = hidden, got 2 * hidden",
            network(layers.format("2 * hidden"), forward, args=args),
        )
        self.rejects_any(
            "got hidden // 2", network(layers.format("hidden // 2"), forward, args=args)
        )
        self.rejects_any("got hidden + 1", network(layers.format("hidden + 1"), forward, args=args))
        # fine if they're the same number
        self.works(network(layers.format("size"), forward, args=args))
        self.works(network(layers.format("64"), forward, args=args))
        # and this is if hidden is 48, which isn't tried
        self.unsure(network(layers.format("48"), forward, args=args))

    def test_what_a_layer_needed(self):
        # hidden must be 64 for b, so c doesn't fit
        self.rejects_any(
            "in_features",
            network(
                """
                self.a = nn.Linear(size, hidden)
                self.b = nn.Linear(64, hidden)
                self.c = nn.Linear(65, 3)
                """,
                "return self.c(self.b(self.a(x)))",
                args=", size, hidden",
            ),
        )

    def test_a_residual_with_arguments(self):
        # 2 * dim and dim broadcast if dim is 1, so nothing is said
        layers = "self.a = nn.Linear(dim, {})"
        self.works(network(layers.format("dim"), "return x + self.a(x)", args=", dim"))
        self.unsure(network(layers.format("2 * dim"), "return x + self.a(x)", args=", dim"))

    def test_attention(self):
        layers = """
            assert dim % num_heads == 0
            self.h = num_heads
            self.q = nn.Linear(dim, 3 * dim)
            self.o = nn.Linear({}, dim)
            """
        forward = """
            b, t, c = x.shape
            q, k, v = self.q(x).split(c, dim=2)
            q = q.view(b, t, self.h, c // self.h).transpose(1, 2)
            k = k.view(b, t, self.h, c // self.h).transpose(1, 2)
            v = v.view(b, t, self.h, c // self.h).transpose(1, 2)
            x = torch.softmax(q @ k.transpose(-2, -1), -1) @ v
            return self.o(x.transpose(1, 2).reshape(b, t, c))
            """
        self.works(network(layers.format("dim"), forward, args=", dim, num_heads"))
        self.rejects_any(
            "3 * ", network(layers.format("3 * dim"), forward, args=", dim, num_heads")
        )

    def test_loops_over_a_number_of_layers(self):
        layers = """
            sizes = [size] + [hidden] * num_layers
            self.layers = nn.ModuleList([nn.Linear(a, b) for a, b in zip(sizes, sizes[1:])])
            self.out = nn.Linear({}, 2)
            """
        forward = "for layer in self.layers:\n    x = torch.relu(layer(x))\nreturn self.out(x)"
        args = ", size, hidden, num_layers"
        self.works(network(layers.format("hidden"), forward, args=args))
        self.rejects_any("3 * hidden", network(layers.format("3 * hidden"), forward, args=args))

    def test_a_config(self):
        layers = """
            self.config = config
            self.a = nn.Linear(config.dim, int(config.dim * config.expand))
            self.b = nn.Linear({}, config.dim)
            """
        forward = "x = self.b(self.a(x))\nreturn x.view(-1, self.config.dim)"
        self.works(network(layers.format("config.dim * config.expand"), forward, args=", config"))
        self.rejects_any(
            "config_dim",
            network(layers.format("config.dim * config.expand + 1"), forward, args=", config"),
        )

    def test_a_mistake_that_depends_on_an_argument(self):
        # only wrong if wide, and it's made both ways
        layers = """
            self.a = nn.Linear(size, 2 * size if use_wide else size)
            self.b = nn.Linear(size, 2)
            """
        self.works(network(layers, "return self.b(self.a(x))", args=", size, use_wide"))

    def test_arguments_that_are_not_numbers(self):
        self.unsure(network("self.a = block(4, 5)", "return self.a(x)", args=", block"))
        self.unsure(network("self.a = nn.Linear(4, sizes[0])", "return self.a(x)", args=", sizes"))

    def test_networks_that_run_are_not_tried(self):
        code = network("self.a = nn.Linear(4, 5)", "return self.a(x)")
        r = self.report(code, "\nnet = Net()\nnet(torch.zeros(2, 4))\n")
        self.assertEqual((r.errors, r.tried), ([], []))


if __name__ == "__main__":
    unittest.main()
