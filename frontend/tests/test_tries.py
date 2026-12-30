"""Shapes in and after a `try` (docs/68-tries.md)."""

import ast
import textwrap
import unittest

from shapecheck.tries import without_tries
from tests.test_checks import report

START = """
def stop() -> None:
    if torch.rand(()).item() > 0.5:
        raise KeyError("a")


x = torch.randn(3, 4)
y = x + 1
"""


def result(code: str):
    return report(START + textwrap.dedent(code))


class Tries(unittest.TestCase):
    def rewritten(self, code: str) -> str:
        tree = ast.parse(textwrap.dedent(code))
        without_tries(tree)
        return ast.unparse(tree)

    def test_plain(self):
        code = """
        try:
            f(x)
        except KeyboardInterrupt:
            print("stopped")
        except ValueError as e:
            raise TypeError from e
        """
        self.assertEqual(self.rewritten(code), "f(x)")

    def test_a_finally_comes_before_each_return(self):
        code = """
        def f(x):
            try:
                return x @ x
            finally:
                g()
        """
        self.assertIn(
            "returned_1_ = x @ x\n    g()\n    return returned_1_\n", self.rewritten(code)
        )

    def test_either_way(self):
        code = "try:\n    stop()\n    y = x.T\nexcept KeyError:\n    y = x[:, :3].T\n"
        self.assertEqual(result(code + "y[:2]").errors, [])
        self.assertIn("y @ x.T", str(result(code + "y @ x.T").errors))
        # nothing but the name's old value is left
        code = "try:\n    stop()\n    y = x.T\nexcept KeyError:\n    pass\n"
        self.assertIn("y @ x", str(result(code + "y @ x").errors))
        self.assertEqual(result(code + "y.T").errors, [])

    def test_a_handler_that_leaves(self):
        code = """
        for i in range(3):
            try:
                stop()
                z = x.T
            except KeyError:
                continue
            z @ x
        """
        self.assertEqual(result(code).errors, [])

    def test_not_known(self):
        for code, why in [
            ("try:\n    x @ x\nexcept RuntimeError:\n    pass", "`except RuntimeError` may catch"),
            ("try:\n    x @ x\nexcept:\n    pass", "`except` may catch"),
            # y may be x.T here
            ("try:\n    y = x.T\n    stop()\nexcept KeyError:\n    y @ x.T", "`y` may have"),
            ("try:\n    y = x.T\n    stop()\n    y = x\nfinally:\n    y @ x.T", "`y` may have"),
            (
                "try:\n    y = x.T\n    stop()\n    y = x\nexcept KeyError:\n    pass\ny @ x.T",
                "`y` may have",
            ),
        ]:
            with self.subTest(code):
                r = result(code)
                self.assertEqual(r.errors, [])
                self.assertIn(why, str(r.notes))
