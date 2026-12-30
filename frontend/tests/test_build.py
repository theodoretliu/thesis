"""Networks whose constructors are run on what a script gives them (docs/73-built-networks.md)."""

import ast
import tempfile
import textwrap
import unittest
from pathlib import Path

from shapecheck import build
from shapecheck.cli import DEFAULT_CHECKER, DEFAULT_STUBS, check_file
from shapecheck.translate import load_stubs

STUBS = load_stubs([DEFAULT_STUBS])
START = "import torch\nimport torch.nn as nn\nimport torch.nn.functional as F\n"

STACK = """
class Net(nn.Module):
    def __init__(self, sizes):
        super().__init__()
        self.layers = nn.ModuleList()
        for a, b in zip(sizes, sizes[1:]):
            self.layers.append(nn.Linear(a, b))

    def forward(self, x):
        for layer in self.layers:
            x = layer(x)
        return x

"""


class Built(unittest.TestCase):
    def report(self, *code: str):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "script.py"
            path.write_text(START + "".join(map(textwrap.dedent, code)))
            return check_file(path, STUBS, DEFAULT_CHECKER)

    def accepts(self, *code: str):
        r = self.report(*code)
        self.assertEqual((r.errors, r.notes), ([], []))

    def rejects(self, message: str, *code: str):
        self.assertIn(message, "\n".join(map(str, self.report(*code).errors)))

    def leaves(self, *code: str):
        """It's not checked, and there's no error."""
        r = self.report(*code)
        self.assertEqual(r.errors, [])
        self.assertNotEqual(r.notes, [])

    def test_a_list_of_sizes(self):
        self.accepts(STACK, "Net([4, 5, 6])(torch.zeros(2, 4)).view(2, 6)")
        self.rejects("expected in_features = 4", STACK, "Net([4, 5, 6])(torch.zeros(2, 5))")
        self.rejects(
            "prod(A) = 12", STACK, "net = Net([4, 5, 6])\nnet(torch.zeros(2, 4)).view(2, 5)"
        )

    def test_a_block_and_a_method_that_makes_layers(self):
        code = """
        class Block(nn.Module):
            grows = 2

            def __init__(self, a, b):
                super().__init__()
                self.f = nn.Linear(a, b * self.grows)

            def forward(self, x):
                return self.f(x)

        class Net(nn.Module):
            def __init__(self, block, count):
                super(Net, self).__init__()
                self.size = 4
                self.body = self.make(block, 8, count)
                self.head = nn.Linear(8 * block.grows, 3)

            def make(self, block, size, count):
                layers = []
                for _ in range(count):
                    layers.append(block(self.size, size))
                    self.size = size * block.grows
                return nn.Sequential(*layers)

            def forward(self, x):
                return self.head(self.body(x))

        net = Net(Block, 3)
        net(torch.zeros(2, 4)).view(2, 3)
        """
        self.accepts(code)
        self.rejects("expected in_features", code.replace("size * block.grows", "size"))
        self.rejects("expected in_features = 8", code.replace("8 * block.grows", "8"))

    def test_settings_in_methods(self):
        code = """
        class Net(nn.Module):
            def __init__(self, cfg, skip):
                super().__init__()
                self.cfg = cfg
                if skip:
                    self.skip = nn.Linear(4, 6)
                for i in range(cfg["n"]):
                    setattr(self, "f%d" % i, nn.Linear(6 if i else 4, 6))

            def forward(self, x):
                y = self.skip(x) if hasattr(self, "skip") else 0
                for i in range(self.cfg["n"]):
                    x = getattr(self, "f%d" % i)(x)
                return x + y

        """
        self.accepts(code, "Net({'n': 2}, True)(torch.zeros(3, 4)).view(3, 6)")
        self.accepts(code, "Net({'n': 2}, False)(torch.zeros(3, 4)).view(3, 6)")
        wrong = code.replace("6 if i else 4", "4")
        self.rejects("expected in_features = 4", wrong, "Net({'n': 2}, 0)(torch.zeros(3, 4))")

    def test_a_table_of_settings(self):
        self.accepts("sizes = {'a': [4, 5]}\n", STACK, "Net(sizes['a'])(torch.zeros(2, 4))")
        self.rejects("`sizes` has no key 'b'", "sizes = {'a': [4]}\n", STACK, KEYED, "K('b')")

    def test_a_table_that_changes(self):
        run = "net = Net(sizes)\nnet(torch.zeros(2, 4)).view(2, 6)\n"
        self.leaves(STACK, "sizes = [4, 5]\nsizes.append(6)\n", run)
        self.leaves(STACK, "sizes = [4, 5]\nother = sizes\nother.append(6)\n", run)
        grow = "def grow(what):\n    what.append(6)\n\n"
        self.leaves(STACK, grow, "sizes = [4, 5]\ngrow(sizes)\n", run)
        held = "table = {'a': sizes}\ntable['a'].append(6)\n"
        self.leaves(STACK, "sizes = [4, 5]\n", held, run)

    def test_a_setting_that_the_script_changes(self):
        code = """
        class Net(nn.Module):
            def __init__(self, n):
                super().__init__()
                self.n = n

            def forward(self, x):
                return x.view(self.n, 4)

        net = Net(2)
        """
        self.accepts(code, "net(torch.zeros(8))")
        self.leaves(code, "net.n = 3\nnet(torch.zeros(12))")

    def test_a_constructor_that_fails(self):
        self.rejects("`sizes` has 1 item, so it has no item 1", INDEX, "Net([4])")
        self.rejects("fails", INDEX, "Net([3, 4])")
        self.rejects("this raises an error", INDEX, "Net([4, 0])")
        self.rejects("`out_features` is an int, and it's given 2.5", INDEX, "Net([4, 5])")
        self.accepts(INDEX, "net = Net([4, 8])")

    def test_a_constructor_that_should_fail(self):
        self.leaves(INDEX, "try:\n    Net([4])\nexcept IndexError:\n    pass\n")
        code = "def test():\n    with pytest.raises(IndexError):\n        Net([4])\n"
        self.assertEqual(self.report("import pytest\n", INDEX, code).errors, [])

    def test_one_that_is_not_known(self):
        self.leaves(STACK, "Net([4, int(input())])(torch.zeros(2, 4))")
        self.leaves(STACK, "for n in [4, 5]:\n    Net([4, n])(torch.zeros(2, 4))")

    def test_one_that_takes_forever(self):
        code = STACK.replace("for a, b in zip(sizes, sizes[1:]):", "while True:")
        self.leaves(code.replace("nn.Linear(a, b)", "nn.Linear(4, 4)"), "Net([4])")

    def test_a_function_that_makes_a_network(self):
        make = "def small():\n    return Net([4, 5])\n\n"
        self.accepts(STACK, make, "net = small()\nnet(torch.zeros(2, 4)).view(2, 5)")
        self.rejects(
            "expected in_features = 4", STACK, make, "net = small()\nnet(torch.zeros(2, 3))"
        )

    def test_a_global(self):
        code = "n = 4\ndef change():\n    global n\n    n = 5\n\nchange()\nNet([n, 5])"
        self.assertEqual(self.report(STACK, code).errors, [])


KEYED = """
class K(nn.Module):
    def __init__(self, name):
        super().__init__()
        self.f = nn.Linear(sizes[name][0], 2)

"""

INDEX = """
class Net(nn.Module):
    def __init__(self, sizes):
        super().__init__()
        assert sizes[0] % 2 == 0
        if sizes[1] < 1:
            raise ValueError("too small")
        self.f = nn.Linear(sizes[0], sizes[1] / 2 if sizes[1] % 2 else sizes[1] // 2)

"""


class Changed(unittest.TestCase):
    def test_names(self):
        def changed(code: str) -> set:
            return build.changed_in(ast.parse(textwrap.dedent(code)))

        self.assertEqual(changed("a = [1]\nb = a[0]\nc = len(a)"), set())
        self.assertLessEqual({"a", "b"}, changed("b = a\nb[0] = 1"))
        self.assertLessEqual({"a", "f"}, changed("def f():\n    return a\nf().append(1)"))
        self.assertLessEqual({"a"}, changed("for x in a:\n    x += [1]\n    x += more"))
        self.assertLessEqual({"a"}, changed("def f(x):\n    x.sort()\nf(x=a)"))
        self.assertLessEqual({"a"}, changed("random.shuffle(a)"))


if __name__ == "__main__":
    unittest.main()
