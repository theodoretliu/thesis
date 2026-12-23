"""End-to-end checks of small functions: each must check, inferring exactly
the preconditions given, or fail with a message. Needs the checker built."""

import tempfile
import textwrap
import unittest
from pathlib import Path

from shapecheck.cli import DEFAULT_STUBS, Report, check_file, checker_path
from shapecheck.translate import load_stubs

STUBS = load_stubs([DEFAULT_STUBS])
HEADER = """\
import math
from dataclasses import dataclass
from typing import Optional

import torch
import torch.nn as nn
import torch.nn.functional as F
from jaxtyping import Bool, Complex, Float, Int
from torch import Tensor
"""


def report(src: str) -> Report:
    with tempfile.TemporaryDirectory() as d:
        path = Path(d) / "snippet.py"
        path.write_text(HEADER + textwrap.dedent(src))
        return check_file(path, STUBS, checker_path())


class Checks(unittest.TestCase):
    def accepts(self, src: str, inferred: "dict[str, list[str]] | None" = None):
        r = report(src)
        self.assertEqual(r.errors, [])
        self.assertGreater(r.checked, 0)
        self.assertEqual(r.inferred, inferred or {})

    def rejects(self, src: str, *messages: str):
        r = report(src)
        self.assertTrue(r.errors, "no errors")
        for m in messages:
            self.assertIn(m, "\n".join(r.errors))


class RangeLoops(Checks):
    def test_growth(self):
        # one row per iteration: after n of them, t + n
        self.accepts("""
            def grow(x: Float[Tensor, "b t"], n: int) -> Float[Tensor, "b t+n"]:
                assert n >= 0
                for _ in range(n):
                    x = torch.cat((x, torch.ones(x.size(0), 1)), dim=1)
                return x

            def by_k(x: Float[Tensor, "b t"], y: Float[Tensor, "b k"], n: int) -> Float[Tensor, "b t+n*k"]:
                assert n >= 0
                for _ in range(n):
                    x = torch.cat([x, y], dim=1)
                return x

            def shrink(x: Float[Tensor, "9 d"]) -> Float[Tensor, "3 d"]:
                for _ in range(2, 5):
                    x = x[2:]
                return x
        """)

    def test_range_may_be_empty(self):
        self.rejects(
            """
            def grow(x: Float[Tensor, "b t"], n: int) -> Float[Tensor, "b t+n"]:
                for _ in range(n):
                    x = torch.cat((x, torch.ones(x.size(0), 1)), dim=1)
                return x
            """,
            "expected t + n, got t + (max(0, n))",
        )

    def test_not_linear(self):
        self.rejects(
            """
            def double(x: Float[Tensor, "b t"], n: int) -> Float[Tensor, "b m"]:
                for _ in range(n):
                    x = torch.cat([x, x], dim=1)
                return x
            """,
            "`x` must keep its shape in the loop, or grow by the same amount in each iteration",
        )

    def test_loop_variable(self):
        self.accepts("""
            def pairs(x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                n = x.size(0)
                for i in range(1, n):
                    x = x + x[i] * x[i - 1]
                return x

            def counter(x: Float[Tensor, "n d"], n: int) -> Float[Tensor, "n d"]:
                pos = 0
                for _ in range(n):
                    x = x + x[pos]
                    pos = pos + 1
                return x
        """)
        self.rejects(
            """
            def off_end(x: Float[Tensor, "n d"], n: int) -> Float[Tensor, "n d"]:
                for i in range(n):
                    x = x + x[i + 1]
                return x
            """,
            "may be out of range for a dim of size n",
        )

    def test_unsupported(self):
        f = 'def f(x: Float[Tensor, "n"], n: int) -> Float[Tensor, "n"]:\n    '
        for body, msg in [
            ("for i in range(0, n, 2):\n        x = x + 1\n    return x", "only `range(n)`"),
            (
                "for i in x:\n        x = x + i\n    return x",
                "`for` is only supported over a range",
            ),
            ("for i in range(n):\n        y = x\n    return y", "assigned in a loop's body"),
        ]:
            with self.subTest(body):
                self.rejects(f + body, msg)


class Conditionals(Checks):
    def test_facts_and_merging(self):
        self.accepts("""
            def crop(x: Float[Tensor, "n"], k: int) -> Float[Tensor, "k"]:
                assert k >= 0
                return x[:k] if k <= x.size(0) else torch.zeros(k)

            def last(x: Float[Tensor, "b t"], k: int) -> Float[Tensor, "b min_t_k"]:
                return x if x.size(1) <= k else x[:, -k:]

            def sign(x: Float[Tensor, "n d"], p: float) -> Float[Tensor, "n d"]:
                return x if p > 0 and not p >= 3 else -x
        """)

    def test_errors(self):
        self.rejects(
            """
            def f(x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                return x if x > 0 else -x
            """,
            "a condition must be a single value",
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "n d"], p: float) -> Float[Tensor, "n d"]:
                return x if p > 0 else x[0]
            """,
            "the branches of a conditional have different shapes",
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "n"], y: Float[Tensor, "m"], p: float) -> Float[Tensor, "n"]:
                return x if p > 0 else y
            """,
            "expected n",
        )

    def test_static_operands(self):
        # what's known in the case decides, so the rest isn't evaluated
        self.accepts("""
            def f(x: Float[Tensor, "n"], y: Optional[Float[Tensor, "n"]], k: int) -> Float[Tensor, "n"]:
                return x + y if y is not None and k > 0 else x
        """)


class Sampling(Checks):
    def test_masks(self):
        self.accepts("""
            def f(x: Float[Tensor, "n d"], m: Bool[Tensor, "n"]) -> Float[Tensor, "n d"]:
                x[m] = 0
                k = ~m & (x[:, 0] > 0)
                x[k] = -1.0
                x[x < 0] = -float("inf")
                return x
        """, {"f": ["d >= 1"]})  # fmt: skip
        self.rejects(
            """
            def f(x: Float[Tensor, "n d"], i: Int[Tensor, "n"]) -> Float[Tensor, "n d"]:
                x[i] = 0
                return x
            """,
            "an index must be an int, got array of shape [n]",
        )
        # a mask doesn't broadcast
        self.rejects(
            """
            def f(x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                x[x[:, :1] < 0] = 0
                return x
            """,
            "operator.setmask",
        )
        # not a mask from the second iteration on
        self.rejects(
            """
            def f(x: Float[Tensor, "n"], m: Bool[Tensor, "n"], i: Int[Tensor, "n"], k: int) -> Float[Tensor, "n"]:
                for _ in range(k):
                    x[m] = 0
                    m = i
                return x
            """,
            "an index must be an int",
        )

    def test_topk(self):
        self.accepts("""
            def f(x: Float[Tensor, "b v"], k: int) -> Float[Tensor, "b"]:
                v, _ = torch.topk(x, min(k, x.size(-1)))
                return v[:, -1]
        """, {"f": ["v >= 1", "k >= 1"]})  # fmt: skip
        self.rejects(
            """
            def f(x: Float[Tensor, "b v"], k: int) -> Float[Tensor, "b k"]:
                v, _ = torch.topk(x, k)
                return v
            """,
            "Precondition not provable: k <= A[dim] = v",
        )

    def test_multinomial(self):
        self.accepts("""
            def f(p: Float[Tensor, "b v"]) -> Int[Tensor, "b 1"]:
                return torch.multinomial(p, num_samples=1)
        """, {"f": ["v >= 1"]})  # fmt: skip

    def test_cat(self):
        self.accepts("""
            def f(x: Float[Tensor, "a n c"], y: Float[Tensor, "a m c"]) -> Float[Tensor, "a 2*n+m c"]:
                return torch.cat([x, y, x], dim=1)

            def g(x: Float[Tensor, "*b n"], y: Float[Tensor, "*b m"]) -> Float[Tensor, "*b n+m"]:
                return torch.cat((x, y), dim=-1)

            def h(x: Float[Tensor, "n"]) -> Float[Tensor, "n 2"]:
                return torch.stack((x, x), dim=-1)
        """)
        self.rejects(
            """
            def f(x: Float[Tensor, "a n"], y: Float[Tensor, "b n"]) -> Float[Tensor, "a m"]:
                return torch.cat([x, y], dim=1)
            """,
            "parameter tensors[1]",
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "a n"]) -> Float[Tensor, "a m"]:
                xs = x
                return torch.cat(xs, dim=1)
            """,
            "`tensors` takes a tuple or list of arrays, written out",
        )

    def test_decorators(self):
        self.accepts("""
            class C(nn.Module):
                @torch.no_grad()
                def f(self, x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                    return x
        """)
        self.rejects(
            """
            class C(nn.Module):
                @cached
                def f(self, x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                    return x
            """,
            "the decorator `@cached` isn't supported",
        )


if __name__ == "__main__":
    unittest.main()
