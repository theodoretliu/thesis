"""Files without shapes, as people write them (docs/69-plain-scripts.md)."""

import textwrap
import unittest

from shapecheck.cli import DEFAULT_STUBS, translate
from shapecheck.translate import load_stubs

STUBS = load_stubs([DEFAULT_STUBS])
START = """
import torch
import torch.nn as nn
"""
SHAPES = "from jaxtyping import Float\n"


def said(code: str, start: str = START) -> tuple:
    _, t = translate(start + textwrap.dedent(code), STUBS)
    errors = [e.message for e in t.errors] + [m.message for m in t.misuses.values()]
    return errors, [n.message for n in t.notes]


class Plain(unittest.TestCase):
    def test_what_isnt_supported_is_a_note(self):
        code = """
        class Net(nn.Module):
            def __init__(self, settings: dict):
                super().__init__()
                self.out = nn.Linear(settings["d"], 4)
        """
        errors, notes = said(code)
        self.assertEqual(errors, [])
        self.assertIn("`Net.__init__` isn't checked: unsupported annotation `dict`", str(notes))
        self.assertIn("unsupported annotation `dict`", str(said(code, START + SHAPES)[0]))

    def test_a_mistake_is_an_error(self):
        self.assertIn("has no `torch.rnadn`", str(said("x = torch.rnadn(3, 4)")[0]))

    def test_hints_that_arent_shapes(self):
        code = "def f(x: torch.Tensor, n: int) -> torch.Tensor:\n    return x\n"
        self.assertEqual(said(code)[0], [])
        self.assertIn("needs a shape", str(said(code, START + SHAPES)[0]))

    def test_ways_to_call_the_inherited_constructor(self):
        for call in (
            "super().__init__()",
            "super(Net, self).__init__()",
            "nn.Module.__init__(self)",
        ):
            code = f"""
            class Net(nn.Module):
                def __init__(self):
                    {call}
                    self.out = nn.Linear(4, 4)
            """
            with self.subTest(call):
                self.assertEqual(said(code), ([], []))

    def test_arrays_of_a_subclass(self):
        code = "x = torch.zeros(3)\nx.node"
        self.assertIn("has no `node`", str(said(code)[0]))
        self.assertEqual(said(code, START + "from torch.fx import Proxy\n")[0], [])
