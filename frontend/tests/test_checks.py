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


class ShapeValues(Checks):
    """x.shape as a tuple of ints, and {e} in a shape (docs/24)."""

    def test_unpack_index_and_slice(self):
        self.accepts(
            """
            def f(x: Float[Tensor, "a b c"]) -> Float[Tensor, "c a b"]:
                a, _, c = x.shape
                return torch.zeros(c, *x.shape[:-1]) + torch.zeros(x.shape[-1], a, x.shape[1])
            """
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "a b c"]) -> Float[Tensor, "a b"]:
                return torch.zeros(x.shape[1:])
            """,
            "expected a, got b",
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "a b c"]) -> Float[Tensor, "a"]:
                a, b = x.shape
                return torch.zeros(a)
            """,
            "can't unpack shape [a, b, c] into 2 names",
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "a b"]) -> Float[Tensor, "a"]:
                return torch.zeros(x.shape[2])
            """,
            "index 2 is out of range",
        )

    def test_unknown_number_of_dims(self):
        self.accepts(
            """
            def f(x: Float[Tensor, "*b n d"]) -> Float[Tensor, "*b d n"]:
                return torch.zeros(*x.shape[:-2], x.shape[-1], x.shape[-2])
            """
        )
        # *b may have no dims, or several
        self.rejects(
            """
            def f(x: Float[Tensor, "*b n d"]) -> Float[Tensor, "n"]:
                return torch.zeros(x.shape[0])
            """,
            "index 0 is out of range or unknown",
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "*b n d"]) -> Float[Tensor, "n d"]:
                return torch.zeros(x.shape[1:])
            """,
            "the position isn't known",
        )

    def test_comprehensions(self):
        self.accepts(
            """
            def f(x: Float[Tensor, "a b c"]) -> Float[Tensor, "1 b 1"]:
                return torch.zeros([d if i == 1 else 1 for i, d in enumerate(x.shape)])

            def doubled(x: Float[Tensor, "a b"]) -> Float[Tensor, "2*a 2*b"]:
                return torch.zeros(*[2 * d for d in x.shape])
            """
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "a b c"]) -> Float[Tensor, "1 b 1"]:
                return torch.zeros([d if i == 0 else 1 for i, d in enumerate(x.shape)])
            """,
            "expected 1, got a",
        )

    def test_asserted_shapes(self):
        self.accepts(
            """
            def f(x: Float[Tensor, "a b"], y: Float[Tensor, "c d"]) -> Float[Tensor, "a b"]:
                assert x.shape == y.shape
                return x + y

            def g(x: Float[Tensor, "a b"], y: Float[Tensor, "c"]) -> Float[Tensor, "a b"]:
                assert y.shape == (x.shape[1],)
                return x + y
            """
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "a b"], y: Float[Tensor, "c d"]) -> Float[Tensor, "a b"]:
                assert x.shape != y.shape
                return x + y
            """,
            "Cannot compute Broadcasted",
        )

    def test_expressions_in_shapes(self):
        self.accepts(
            """
            class Heads(nn.Module):
                def __init__(self, d: int, h: int):
                    super().__init__()
                    assert d % h == 0
                    self.h = h
                    self.width = d // h

                def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n h {self.width}"]:
                    return x.view(x.size(0), self.h, -1)

            def grid(n: int, m: int = 2) -> Float[Tensor, "{n+1} {n*m}"]:
                return torch.zeros(n + 1, m * n)
            """,
            {
                "Heads.__init__": ["h >= 1"],
                "Heads.forward": ["n >= 1"],
                "grid": ["n >= 0", "m >= 0"],
            },
        )
        self.rejects(
            """
            def grid(n: int) -> Float[Tensor, "{n+1}"]:
                return torch.zeros(n)
            """,
            "expected n + 1, got n",
        )
        self.rejects(
            """
            def grid(n: int) -> Float[Tensor, "{math.sqrt(n)}"]:
                return torch.zeros(n)
            """,
            "isn't an int expression a dim can state",
        )

    def test_reassigned_constructor_parameter(self):
        # self.proj maps d to 2 * d dims, not to d
        self.rejects(
            """
            class Doubled(nn.Module):
                def __init__(self, d: int, e: int):
                    super().__init__()
                    e = 2 * e
                    self.proj = nn.Linear(d, e)

                def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n e"]:
                    return self.proj(x)
            """,
            "`e` is reassigned in `__init__`",
        )

    def test_new_axes_and_ellipsis(self):
        self.accepts(
            """
            def f(x: Float[Tensor, "a b c"]) -> Float[Tensor, "a 1 b"]:
                return x[:, None, ..., 0]

            def last(x: Float[Tensor, "*s n"]) -> Float[Tensor, "*s"]:
                return x[..., -1]
            """,
            {"f": ["c >= 1"], "last": ["n >= 1"]},
        )
        self.rejects(
            """
            def last(x: Float[Tensor, "*s n"]) -> Float[Tensor, "*s"]:
                return x[..., -1, :]
            """,
        )

    def test_expand(self):
        self.accepts(
            """
            def f(x: Float[Tensor, "a 1 c"], k: int) -> Float[Tensor, "2 a {k} c"]:
                return x.expand(2, -1, k, -1)
            """,
            {"f": ["k >= 0"]},
        )
        # a new dim can't be -1, and only a 1 expands
        for sizes in ["-1, 3, 3", "4, 3"]:
            with self.subTest(sizes):
                self.rejects(
                    f"""
                    def f(x: Float[Tensor, "3 3"]) -> Float[Tensor, "3 3"]:
                        return x.expand({sizes})
                    """
                )

    def test_divisibility_is_inferred(self):
        src = """
            def pairs(x: Float[Tensor, "n d"]) -> Float[Tensor, "n d//2 2"]:
                return x.reshape(x.size(0), -1, 2)

            def split(x: Float[Tensor, "n d"], h: int) -> Float[Tensor, "n {h} {d//h}"]:
                return x.view(x.shape[0], h, x.shape[1] // h)
            """
        self.accepts(
            src.replace("{d//h}", "d//h").replace("{h}", "h"),
            {"pairs": ["d % 2 == 0", "n >= 1"], "split": ["d % h == 0", "h >= 1"]},
        )
        # callers prove it, or need it in turn
        self.accepts(
            src[: src.index("def split")]
            + """
            def even(x: Float[Tensor, "n 6"]) -> Float[Tensor, "n 3 2"]:
                return pairs(x)

            def doubled(x: Float[Tensor, "n d"]) -> Float[Tensor, "n d 2"]:
                return pairs(torch.zeros(x.size(0), 2 * x.size(1)))

            def passed(x: Float[Tensor, "n e"]) -> Float[Tensor, "n e//2 2"]:
                return pairs(x)
            """,
            {
                "pairs": ["d % 2 == 0", "n >= 1"],
                "even": ["n >= 1"],
                "doubled": ["n >= 1"],
                "passed": ["e % 2 == 0", "n >= 1"],
            },
        )
        self.rejects(
            src[: src.index("def split")]
            + """
            def odd(x: Float[Tensor, "n 5"]) -> Float[Tensor, "n 2 2"]:
                return pairs(x)
            """,
            "d % 2 == 0 (d = 5)",
        )


class RunTimeIfs(Checks):
    """`if` statements whose tests aren't known until the code runs (docs/25)."""

    def test_early_return(self):
        # the test holds in the branch, and its negation after it
        self.accepts(
            """
            def repeat(x: Float[Tensor, "n d"], k: int) -> Float[Tensor, "n {k}*d"]:
                if k == 1:
                    return x
                return torch.cat([x] * 1 if False else (x, torch.zeros(x.size(0), (k - 1) * x.size(1))), dim=1)
            """.replace("[x] * 1 if False else ", ""),
            {"repeat": ["k >= 1"]},
        )
        self.rejects(
            """
            def repeat(x: Float[Tensor, "n d"], k: int) -> Float[Tensor, "n {k}*d"]:
                if k == 2:
                    return x
                return torch.zeros(x.size(0), k * x.size(1))
            """,
            "return value",
            "expected k * d",
        )

    def test_join(self):
        self.accepts(
            """
            def crop(x: Float[Tensor, "n d"], k: int) -> Float[Tensor, "min(n,{k}) d"]:
                assert k >= 1
                if x.size(0) > k:
                    x = x[:k]
                return x

            def pad(x: Float[Tensor, "n d"], k: int) -> Float[Tensor, "{k} d"]:
                assert k >= x.shape[0]
                n = x.shape[0]
                if n < k:
                    missing = k - n
                    x = torch.cat((x, torch.zeros(missing, x.size(1))), dim=0)
                return x
            """.replace("min(n,{k}) d", "m d")
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "n d"], k: int) -> Float[Tensor, "n d"]:
                if x.size(0) > k:
                    x = x[1:]
                return x
            """,
            "expected n",
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                if x.sum() > 0:
                    x = x.sum(dim=1)
                return x
            """,
            "the branches of a conditional have different shapes",
        )

    def test_elif(self):
        src = """
            def pick(x: Float[Tensor, "n d"], how: int) -> Float[Tensor, "n"]:
                if how == 0:
                    y = x.sum(dim=1)
                elif how == 1:
                    y = x.mean(dim=1)
                else:
                    y = x.sum(dim=-1)
                return y
            """
        self.accepts(src)
        self.rejects(src.replace("dim=-1", "dim=0"), "n if how == 1 else d")

    def test_a_name_from_one_branch(self):
        self.rejects(
            """
            def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                if x.sum() > 0:
                    y = x
                return y
            """,
            "`y` may not be known here",
        )

    def test_none_in_one_branch(self):
        src = """
            def add(x: Float[Tensor, "n"], y: Optional[Float[Tensor, "n"]] = None) -> Float[Tensor, "n"]:
                return x if y is None else x + y

            def f(x: Float[Tensor, "n"], k: int) -> Float[Tensor, "n"]:
                bias = None
                if k > 1:
                    bias = torch.ones(x.size(0))
                y = add(x, bias)
                if bias is not None:
                    y = y * bias
                return y
            """
        self.accepts(src)
        self.rejects(
            src.replace("torch.ones(x.size(0))", "torch.ones(k)"), "add: Could not type check"
        )

    def test_raise(self):
        # like an assert, also for an instance's dims
        self.accepts(
            """
            class Heads(nn.Module):
                def __init__(self, d: int, h: int):
                    super().__init__()
                    if d % h != 0:
                        raise ValueError(f"{d} dims don't divide into {h} heads")
                    self.h = h

                def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n h d//h"]:
                    return x.view(x.size(0), self.h, -1)

            def f(x: Float[Tensor, "n"], y: Float[Tensor, "m"]) -> Float[Tensor, "n"]:
                if x.size(0) != y.size(0):
                    print("sizes", x.size(0), y.size(0))
                    raise ValueError("sizes differ")
                else:
                    z = x + y
                return z
            """,
            {"Heads.__init__": ["h >= 1"], "Heads.forward": ["n >= 1"]},
        )

    def test_asserts_in_a_branch_are_not_ensures(self):
        # d is even only if d > 10
        self.rejects(
            """
            class Pairs(nn.Module):
                def __init__(self, d: int):
                    super().__init__()
                    if d > 10:
                        assert d % 2 == 0
                    self.d = d

            class Uses(nn.Module):
                def __init__(self):
                    super().__init__()
                    self.pairs = Pairs(7)

                def forward(self, x: Float[Tensor, "n 7"]) -> Float[Tensor, "n 3 2"]:
                    return x.reshape(x.size(0), 3, 2)
            """
        )

    def test_missing_return(self):
        self.rejects(
            """
            def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                if x.sum() > 0:
                    return x
            """,
            "missing return",
        )

    def test_in_a_loop(self):
        self.accepts(
            """
            def f(x: Float[Tensor, "n"], k: int) -> Float[Tensor, "n"]:
                for i in range(k):
                    if i % 2 == 0:
                        x = x + i
                    else:
                        x = -x
                return x
            """
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "n"], k: int) -> Float[Tensor, "n"]:
                for i in range(k):
                    if i > 3:
                        return x
                return x
            """,
            "return",
        )

    def test_remainders(self):
        # d % 2 == 0 is a fact in the branch, so the pairs fill d
        self.accepts(
            """
            def pairs(x: Float[Tensor, "n d"]) -> Float[Tensor, "n (d+1)//2 2"]:
                n, d = x.shape
                if d % 2 == 0:
                    return x.view(n, d // 2, 2)
                return torch.cat((x, torch.zeros(n, 1)), dim=1).view(n, (d + 1) // 2, 2)
            """
        )

    def test_unreachable_branch(self):
        # a branch that can't run isn't checked, like the code it guards
        self.accepts(
            """
            def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                if x.size(0) < 0:
                    x = x + torch.ones(3, 4)
                return x
            """
        )
