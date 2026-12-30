"""Constructors without type hints, in files that say no shapes (docs/71-known-inputs.md)."""

import ast
import tempfile
import textwrap
import unittest
from pathlib import Path

from shapecheck import hints
from shapecheck.cli import DEFAULT_CHECKER, DEFAULT_STUBS, check_file
from shapecheck.translate import load_stubs

STUBS = load_stubs([DEFAULT_STUBS])

NET = """
import torch
import torch.nn as nn

class Net(nn.Module):
    def __init__(self, size, hidden=8):
        super().__init__()
        self.a = nn.Linear(size, hidden)

    def forward(self, x):
        return self.a(x)

"""


def report(code: str):
    with tempfile.TemporaryDirectory() as d:
        path = Path(d, "script.py")
        path.write_text(textwrap.dedent(code))
        return check_file(path, STUBS, DEFAULT_CHECKER)


def inferred(code: str) -> dict:
    tree = ast.parse(textwrap.dedent(code))
    hints.infer(tree)
    return {
        p.arg: p.annotation.id
        for f in ast.walk(tree)
        if isinstance(f, ast.FunctionDef) and f.name == "__init__"
        for p in f.args.args
        if p.annotation is not None
    }


class Hints(unittest.TestCase):
    def test_what_the_calls_give(self):
        start = "class A(B):\n    def __init__(self, n, m=1): ...\n"
        for call, n in [
            ("A(3)", "int"),
            ("k = 3\nA(k * 2)", "int"),
            ("k = 3\nk = 'x'\nA(k)", None),
            ("A(1.5)\nA(2)", "float"),
            ("A(True)", "bool"),
            ("A(True)\nA(2)", None),
            ("A(4 / 2)", "float"),
            ("A(x.shape[1])", "int"),
            ("A(*xs)", None),
            ("A(f())", None),
            ("", None),
            ("def f():\n    k = 3\n    return A(k)", "int"),
            ("def f(k):\n    return A(k)", None),
        ]:
            with self.subTest(call):
                self.assertEqual(inferred(start + call).get("n"), n)

    def test_arguments_of_the_program(self):
        code = """
        class A(B):
            def __init__(self, n, p, flag): ...

        parser = argparse.ArgumentParser()
        parser.add_argument("--n-hidden", type=int, default=8)
        parser.add_argument("--drop", type=float, default=0.5)
        parser.add_argument("--flag", action="store_true")
        args = parser.parse_args()
        A(args.n_hidden, args.drop, args.flag)
        """
        self.assertEqual(inferred(code), {"n": "int", "p": "float", "flag": "bool"})
        self.assertEqual(inferred(code.replace("default=8", "default=None")).get("n"), None)

    def test_one_that_makes_another(self):
        code = """
        class A(B):
            def __init__(self, n):
                self.c = C(n, 2 * n)

        class C(B):
            def __init__(self, n, k): ...

        A(3)
        """
        self.assertEqual(inferred(code), {"n": "int", "k": "int"})

    def test_a_network(self):
        r = report(NET + "Net(4)(torch.zeros(2, 4)) @ torch.zeros(8, 3)")
        self.assertEqual(r.errors, [])
        self.assertFalse([n for n in r.notes if "not checked" in n])
        r = report(NET + "Net(4)(torch.zeros(2, 5))")
        self.assertIn("expected in_features = 4, got 5", str(r.errors))

    def test_one_that_only_works_for_some_sizes(self):
        wrong = "self.b = torch.eye(size) @ torch.zeros(2 * hidden, 3)\n        self.a ="
        code = NET.replace("self.a =", wrong)
        self.assertEqual(report(code + "net = Net(16)").errors, [])  # it does for this one
        r = report(code + "net = Net(len(open('words').read()))")
        self.assertEqual(r.errors, [])
        self.assertIn("it may not work for every size", str(r.notes))


if __name__ == "__main__":
    unittest.main()
