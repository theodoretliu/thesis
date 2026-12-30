"""Networks whose methods say no shapes, checked where they're called
(docs/70-followed-networks.md)."""

import textwrap
import unittest

from tests.test_checks import report

START = """
class Inner(nn.Module):
    def __init__(self, k: int):
        super().__init__()
        self.lin = nn.Linear(k, k)

    def forward(self, x, scale=None):
        return self.lin(x) if scale is None else self.lin(x) * scale


x = torch.randn(3, 4)
"""


def net(forward: str, made: str = "pass") -> str:
    lines = textwrap.dedent(forward).strip().splitlines()
    body = "\n".join("        " + s for s in lines)
    return f"""
class Net(nn.Module):
    def __init__(self):
        super().__init__()
        self.a = nn.Linear(4, 8)
        {made}

{body[4:] if lines[0].startswith("def ") else "    def forward(self, x):" + chr(10) + body}


net = Net()
"""


class Methods(unittest.TestCase):
    def errors(self, code: str) -> str:
        r = report(START + code)
        if not r.errors:  # what follows from an error isn't known
            self.assertFalse([n for n in r.notes if "not checked" in n])
        return "\n".join(r.errors)

    def test_what_it_gives(self):
        code = net("return self.a(x)")
        self.assertEqual(self.errors(code + "net(x) @ torch.zeros(8, 2)"), "")
        self.assertIn("expected n = 8, got 4", self.errors(code + "net(x) @ x.T"))
        self.assertIn("in Net.forward, `return self.a(x)`", self.errors(code + "net(x.T)"))

    def test_other_modules_in_it(self):
        for made in (
            "self.b = Inner(8)",
            "self.b = nn.Sequential(Inner(8), nn.ReLU(), Inner(8))",
        ):
            code = net("return self.b(self.a(x))", made)
            with self.subTest(made):
                self.assertEqual(self.errors(code + "net(x)"), "")
                wrong = code.replace("Inner(8)", "Inner(4)")
                self.assertIn("in Inner.forward", self.errors(wrong + "net(x)"))
        code = net(
            "x = self.a(x)\nfor b in self.bs:\n    x = b(x, scale=2)\nreturn x",
            "self.bs = nn.ModuleList([Inner(8) for _ in range(3)])",
        )
        self.assertEqual(self.errors(code + "net(x) @ torch.zeros(8, 2)"), "")
        self.assertIn(
            "in Inner.forward", self.errors(code.replace("Inner(8)", "Inner(5)") + "net(x)")
        )

    def test_either_mode(self):
        for test in ("self.training", "not self.training"):
            code = net(f"if {test}:\n    return self.a(x)\nreturn self.a(x).T @ x.T")
            with self.subTest(test):
                self.assertIn("return self.a(x).T @ x.T", self.errors(code + "net(x)"))

    def test_returning_early(self):
        code = net("if x.shape[0] > 2:\n    return x\nreturn self.a(x)")
        self.assertEqual(self.errors(code + "net(x).T"), "")
        self.assertEqual(self.errors(code + "net(x) @ x.T"), "")
        self.assertIn("net(x[:2]) @ x.T", self.errors(code + "net(x[:2]) @ x.T"))

    def test_more_than_one_result(self):
        code = net("h = self.a(x)\nreturn h, h.mean(0)")
        self.assertEqual(self.errors(code + "y, m = net(x)\ny @ m"), "")
        self.assertIn("x @ m", self.errors(code + "y, m = net(x)\nx @ m"))

    def test_what_isnt_followed(self):
        for forward, why in [
            ("return self.forward(x)", "it calls itself"),
            ("for i in range(3):\n    return x", "it returns from inside a loop"),
            ("yield x", "it's a generator"),
        ]:
            with self.subTest(forward):
                r = report(START + net(forward) + "y = net(x)")
                self.assertEqual(r.errors, [])
                self.assertIn(why, str(r.notes))

    def test_from_a_function_with_shapes(self):
        code = net("return self.a(x)") + textwrap.dedent(
            """
            def f(net: Net, x: Float[Tensor, "n 4"]) -> Float[Tensor, "n 8"]:
                return net(x) + 1

            def g(net: Net, x: Float[Tensor, "n 4"]) -> Float[Tensor, "n 4"]:
                return net(x) + 1
            """
        )
        self.assertIn("expected 4, got 8", self.errors(code))
        self.assertNotIn("in f", self.errors(code))
