"""End-to-end checks of small functions: each must check, inferring exactly
the preconditions given, or fail with a message. Needs the checker built."""

import ast
import tempfile
import textwrap
import unittest
from pathlib import Path

from shapecheck import configs
from shapecheck.cli import DEFAULT_STUBS, Report, check_file, checker_path
from shapecheck.translate import load_stubs

STUBS = load_stubs([DEFAULT_STUBS])
HEADER = """\
import math
from dataclasses import dataclass
from typing import Optional, Tuple, Type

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
    def test_a_branch_that_ends_in_an_if(self):
        # y may have either number of dimensions after it
        for test in ("x.shape[0] > k", "x.shape[0] > 2"):  # the second always holds
            code = f"""
                def f(x: Float[Tensor, "5 8"], k: int) -> None:
                    if {test}:
                        if k > 1:
                            y = x.sum()
                        else:
                            y = x
                    else:
                        y = x
                    print(y * 2)
                """
            with self.subTest(test):
                self.accepts(code)
                self.rejects(code.replace("y * 2", "y @ x.T"), "y @ x.T")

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
            (
                "for i in x:\n        x = x + i\n    return x",
                "`for` is only supported over a range",
            ),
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


class ArrayIndices(Checks):
    """What an array of indices holds, which decides x[i]'s shape (see dtypes.py)."""

    def test_assigned(self):
        self.accepts("""
            def f(x: Float[Tensor, "n d"], i: Int[Tensor, "m"], v: Float[Tensor, "m d"]) -> Float[Tensor, "n d"]:
                x[i] = 0
                x[i] = v
                x[i] += v
                x[i, 0] = 1.0
                return x
        """, {"f": ["d >= 1"]})  # fmt: skip
        self.rejects(
            """
            def f(x: Float[Tensor, "n d"], i: Int[Tensor, "m"], v: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                x[i] = v
                return x
            """,
            "operator.setitem",
        )

    def test_attributes(self):
        # known from __init__, or from the class's annotation
        self.accepts("""
            class Table(nn.Module):
                other: Int[Tensor, "n"]

                def __init__(self, n: int, d: int):
                    super().__init__()
                    order = torch.arange(n)
                    self.register_buffer("order", order.flip(0))
                    self.other = order
                    self.w = nn.Parameter(torch.zeros(n, d))

                def forward(self, i: Int[Tensor, "b"]) -> Float[Tensor, "b d"]:
                    return self.w[self.order[i]] + self.w[self.other][i]
        """, {"Table.__init__": ["n >= 0", "d >= 0"]})  # fmt: skip

    def test_calls(self):
        self.accepts("""
            def order(x: Float[Tensor, "n"]) -> Int[Tensor, "n"]:
                return x.argsort()

            def both(x: Float[Tensor, "n"]) -> tuple[Float[Tensor, "n"], Int[Tensor, "n"]]:
                return x, x.argsort()

            def f(x: Float[Tensor, "n d"], y: Float[Tensor, "n"]) -> Float[Tensor, "n d"]:
                _, i = both(y)
                return x[order(y)] + x[both(y)[1]] + x[i]
        """)

    def test_annotated_locals(self):
        self.accepts("""
            def g(x):
                return x

            def f(x: Float[Tensor, "n d"], y: Float[Tensor, "m"]) -> Float[Tensor, "m d"]:
                i: Int[Tensor, "m"] = y.round().long()
                return x[i]
        """)
        self.rejects(
            """
            def f(x: Float[Tensor, "n d"], y: Float[Tensor, "n"]) -> Float[Tensor, "n d"]:
                i: Int[Tensor, "n"] = y > 0
                return x[i]
            """,
            "`y > 0` is an array of bools, not of ints",
        )

    def test_not_known(self):
        # either one, so its shape as an index isn't known
        for body in [
            "i = i if p > 0 else m",
            "i = i\n    if p > 0:\n        i = m",
            "for _ in range(k):\n        y = x[i]\n        i = m",
        ]:
            self.rejects(
                f"""
def f(
    x: Float[Tensor, "n d"], i: Int[Tensor, "n"], m: Bool[Tensor, "n"], p: float, k: int
) -> Float[Tensor, "n d"]:
    {body}
    return x[i]
""",
                "an index must be an int, or an array that's known",
            )

    def test_uint8(self):
        # torch takes it for a mask
        self.rejects(
            """
            from jaxtyping import UInt8

            def f(x: Float[Tensor, "n d"], i: UInt8[Tensor, "n"]) -> Float[Tensor, "n d"]:
                return x[i]
            """,
            "an index must be an int, or an array that's known",
        )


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
            def f(x: Float[Tensor, "n d"], i: Float[Tensor, "n"]) -> Float[Tensor, "n d"]:
                x[i] = 0
                return x
            """,
            "an index must be an int, or an array that's known to hold ints or bools",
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
        # a caller has to give a k that x has
        src = """
            def f(x: Float[Tensor, "b v"], k: int) -> Float[Tensor, "b k"]:
                v, _ = torch.topk(x, k)
                return v
            """
        self.accepts(src, {"f": ["k >= 0", "k <= v"]})
        self.rejects(
            src.replace("topk(x, k)", "topk(x[:, :3], 4)"), "not provable: k = 4 <= A[dim]"
        )

    def test_numpy_names(self):
        self.accepts("""
            def f(x: Float[Tensor, "b v"]) -> Float[Tensor, "b 1"]:
                return torch.softmax(x, axis=0).sum(axis=1, keepdims=True)
        """)  # fmt: skip
        # but not for functions that torch has in Python
        for call in ["F.softmax(x, axis=0)", "x.split(1, axis=0)"]:
            self.rejects(
                f"""
                import torch.nn.functional as F

                def f(x: Float[Tensor, "b v"]) -> Float[Tensor, "b v"]:
                    return {call}
                """,
                "unexpected keyword argument `axis`",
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
            "expected e, got 2 * e",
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


class Settings(Checks):
    """Optional[int] and Optional[float] settings, and what __init__ computes
    from its parameters (docs/26)."""

    GROUPED = """
        class Grouped(nn.Module):
            def __init__(self, d: int, heads: int, kv_heads: Optional[int] = None):
                super().__init__()
                assert d % heads == 0
                self.kv_heads = heads if kv_heads is None else kv_heads
                self.k = d // heads
                self.keys = nn.Linear(d, self.kv_heads * self.k)

            def forward(self, x: Float[Tensor, "b t d"]) -> Float[Tensor, "b t"]:
                b, t, _ = x.shape
                keys = self.keys(x).view(b, t, self.kv_heads, self.k)
                return keys.sum(dim=-1).sum(dim=-1)
        """

    def test_optional_int(self):
        self.accepts(
            self.GROUPED
            + """
        class Uses(nn.Module):
            def __init__(self, d: int, kv_heads: Optional[int]):
                super().__init__()
                self.default = Grouped(12, 3)
                self.none = Grouped(12, 3, None)
                self.one = Grouped(12, 3, kv_heads=1)
                self.passed = Grouped(12, 4, kv_heads)

            def forward(self, x: Float[Tensor, "b t 12"]) -> Float[Tensor, "b t"]:
                return self.default(x) + self.none(x) + self.one(x) + self.passed(x)
        """,
            {
                "Grouped.__init__": ["heads >= 1", "d >= 0", "kv_heads >= 0"],
                "Uses.__init__": ["kv_heads >= 0"],
            },
        )
        # each case is checked: only one of them has as many key heads
        self.rejects(
            self.GROUPED.replace("view(b, t, self.kv_heads,", "view(b, t, heads(self),").replace(
                "heads(self)", "self.k"
            ),
            "Grouped.forward[kv_heads=None]",
            "Grouped.forward[kv_heads!=None]",
        )

    def test_a_setting_that_may_be_none(self):
        self.rejects(
            """
            class C(nn.Module):
                def __init__(self, d: int, e: Optional[int] = None):
                    super().__init__()
                    self.proj = nn.Linear(d, e)
            """,
            "C.__init__[e=None]: `e` is None here",
        )
        # a signature that's over it is another in each case, so each is a class
        self.rejects(
            self.GROUPED.replace('Float[Tensor, "b t"]', 'Float[Tensor, "b t {self.kv_heads}"]'),
            "in Grouped[kv_heads=None].forward",
            "matching heads",
            "in Grouped[kv_heads=given].forward",
        )

    def test_reassigned_default(self):
        self.accepts(
            """
            @dataclass
            class Args:
                dim: int
                hidden: Optional[int] = None
                scale: Optional[float] = None

            class MLP(nn.Module):
                def __init__(self, args: Args, mult: Optional[int] = None):
                    super().__init__()
                    hidden = args.hidden
                    if hidden is None:
                        hidden = 4 * args.dim
                    if mult is None:
                        mult = 2
                    self.args = args
                    self.up = nn.Linear(args.dim, hidden * mult)
                    self.down = nn.Linear(mult * hidden, args.dim)

                def forward(self, x: Float[Tensor, "*b dim"]) -> Float[Tensor, "*b dim"]:
                    y = self.down(F.relu(self.up(x)))
                    return y if self.args.scale is None else y * self.args.scale
            """,
            {"MLP.__init__": ["dim >= 0", "mult >= 0", "hidden >= 0"]},
        )

    def test_or(self):
        src = """
            class C(nn.Module):
                def __init__(self, d: int, e: Optional[int] = None):
                    super().__init__()
                    e = e or 2 * d
                    self.up = nn.Linear(d, e)
                    self.down = nn.Linear(e, d)

                def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                    return self.down(self.up(x))
            """
        self.accepts(src, {"C.__init__": ["d >= 0", "e >= 0"]})
        self.rejects(
            src.replace("nn.Linear(e, d)", "nn.Linear(2 * d, d)"), "got 2 * d if e == 0 else e"
        )

    def test_locals_of_init(self):
        src = """
            class C(nn.Module):
                def __init__(self, d: int, deep: bool):
                    super().__init__()
                    a, b = d, 2 * d
                    a, b = b, a
                    if deep:
                        a = a + 1
                    pe = torch.zeros(7, d)
                    pe[:, :] = 1.0
                    pe = pe.unsqueeze(0)
                    self.up = nn.Linear(b, a)
                    self.down = nn.Linear(a, b)
                    self.register_buffer("pe", pe)

                def forward(self, x: Float[Tensor, "n 7 d"]) -> Float[Tensor, "n 7 d"]:
                    return self.down(self.up(x + self.pe))
            """
        self.accepts(src, {"C.__init__": ["d >= 0"]})
        self.rejects(src.replace("nn.Linear(a, b)", "nn.Linear(2 * d, b)"), "(2 * d) + 1")
        self.rejects(
            src.replace("pe.unsqueeze(0)", "pe.unsqueeze(1)"), "Cannot compute Broadcasted"
        )

    def test_locals_that_are_not_known(self):
        self.rejects(
            """
            class C(nn.Module):
                def __init__(self, d: int, n: int):
                    super().__init__()
                    e = d
                    for _ in range(n):
                        e = e + 1
                    self.proj = nn.Linear(e, d)

                def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                    return self.proj(x)
            """,
            "`e (reassigned)` isn't an int or float parameter",
        )

    HIDDEN = """
        class Hidden(nn.Module):
            def __init__(self, d: int, p: float):
                super().__init__()
                hidden = int(p * d)
                self.up = nn.Linear(d, hidden)
                self.down = nn.Linear(hidden, d)
                self.other = nn.Linear(int(p * d), d)

            def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                return self.down(self.up(x))
        """

    def test_an_int_from_a_float(self):
        self.accepts(self.HIDDEN, {"Hidden.__init__": ["d >= 0"]})
        # nothing else is known about it
        for a, b, message in [
            ("nn.Linear(hidden, d)", "nn.Linear(d, d)", "in_features = d, got int(p * d)"),
            ("self.up(x)", "self.up(x)[:, :5]", ""),
            ("self.down(self", "self.other(self", "got int(p * d)"),
        ]:
            with self.subTest(b):
                self.rejects(self.HIDDEN.replace(a, b), message)

    def test_an_int_from_a_quotient(self):
        self.accepts(
            """
            def f(n: int, k: int) -> Float[Tensor, "{n//k} {(n+k-1)//k}"]:
                assert n >= 0
                return torch.zeros(int(n / k), math.ceil(n / k))

            def g(x: Float[Tensor, "n"]) -> Float[Tensor, "n//3"]:
                return x[: math.floor(x.size(0) / 3)]
            """,
            {"f": ["k >= 1"]},
        )
        # rounded down, and up
        self.rejects(
            """
            def f(n: int) -> Float[Tensor, "{n//2+1}"]:
                assert n >= 0
                return torch.zeros(math.ceil(n / 2))
            """,
            "expected (n // 2) + 1",
        )

    def test_reassigned_in_a_branch(self):
        self.accepts(
            """
            class C(nn.Module):
                def __init__(self, d: int, e: int):
                    super().__init__()
                    if e < d:
                        e = d
                    self.up = nn.Linear(d, e)
                    self.down = nn.Linear(e, d)
                    assert e >= d

                def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                    return self.down(self.up(x))
            """,
            {"C.__init__": ["d >= 0"]},
        )

    FACT = """
        class C(nn.Module):
            def __init__(self, d: int, e: Optional[int] = None):
                super().__init__()
                self.e = e
                if e is not None:
                    assert d == e

            def forward(
                self, x: Float[Tensor, "n d"], y: Float[Tensor, "n e"]
            ) -> Float[Tensor, "n d"]:
                return x if self.e is None else x + y
        """

    def test_a_fact_of_one_case(self):
        self.accepts(self.FACT)
        # the method doesn't test e, so it can't use what one case asserts
        self.rejects(
            self.FACT.replace("x if self.e is None else x + y", "x + y"),
            "Cannot compute Broadcasted",
        )
        # a reassigned parameter isn't the instance dim
        self.rejects(
            self.FACT.replace("self.e = e\n", "self.e = e\n                e = d\n"),
            "Cannot compute Broadcasted",
        )

    def test_nothing_else_is_assumed_of_an_unknown_int(self):
        for body, message in [
            ("x.view(k, -1).sum()", "n may not be divisible by int(p)"),
            ("x[k]", "index int(p) may be out of range"),
            ("x.view(k, x.size(0) // k).sum()", "Precondition not provable"),
        ]:
            with self.subTest(body):
                self.rejects(
                    f"""
                    def f(x: Float[Tensor, "n"], p: float) -> Float[Tensor, ""]:
                        k = int(p)
                        return {body}
                    """,
                    message,
                )


class UpdatedAttributes(Checks):
    """Attributes that methods assign and write into (docs/27)."""

    CACHE = """
        class Cache(nn.Module):
            def __init__(self, m: int, d: int):
                super().__init__()
                self.kept = torch.zeros(m, d)

            def forward(
                self, x: Float[Tensor, "t d"], start: int
            ) -> Float[Tensor, "{start}+t d"]:
                end = start + x.size(0)
                self.kept[start:end] = x
                return self.kept[:end]
        """

    def test_a_window(self):
        window = ["start >= 0", "start + t <= m"]
        self.accepts(
            self.CACHE
            + """
        # start + t isn't in this signature, or computed here
        class Uses(nn.Module):
            def __init__(self, m: int, d: int):
                super().__init__()
                self.cache = Cache(m, d)

            def forward(self, x: Float[Tensor, "t d"], start: int) -> Float[Tensor, "d"]:
                return self.cache(x, start).sum(dim=0)
        """,
            {
                "Cache.__init__": ["m >= 0", "d >= 0"],
                "Cache.forward": window,
                "Uses.__init__": ["m >= 0", "d >= 0"],
                "Uses.forward": window,
            },
        )

    def test_callers_prove_the_window(self):
        uses = (
            self.CACHE
            + """
        class Uses(nn.Module):
            def __init__(self):
                super().__init__()
                self.cache = Cache(10, 4)

            def forward(self, x: Float[Tensor, "3 4"]) -> Float[Tensor, "10 4"]:
                return self.cache(x, 7)
        """
        )
        self.accepts(
            uses, {"Cache.__init__": ["m >= 0", "d >= 0"],
                   "Cache.forward": ["start >= 0", "start + t <= m"]},
        )  # fmt: skip
        self.rejects(
            uses.replace("self.cache(x, 7)", "self.cache(x, 8)"),
            "Precondition not provable: start + t = 11 <= m = 10",
        )
        self.rejects(
            uses.replace("self.cache(x, 7)", "self.cache(x, -1)"), "Precondition not provable"
        )

    def test_assignment_keeps_the_shape(self):
        for body, message in [
            ("self.kept = self.kept * 2", None),
            ("self.kept = x", "expected *A = [m, d] next"),
            ("self.kept = self.kept.sum(dim=0)", "expected *A = [m, d] next"),
            ("self.kept = None", "can't be None"),
            ("self.none = x", "is None in `__init__`"),
            ("self.size = 4", "expected an array"),
            ("self.flag = False", "is a flag"),
            ("self.lin = self.lin", "is a module"),
            ("self.new = x", "must be assigned in `__init__` too"),
            ("self.kept[:2] = x", "doesn't broadcast"),
            ("self.lin.weight = x", "can only be assigned by the module it belongs to"),
        ]:
            src = f"""
                class C(nn.Module):
                    def __init__(self, m: int, d: int, flag: bool):
                        super().__init__()
                        self.kept = torch.zeros(m, d)
                        self.none = None
                        self.size = m
                        self.flag = flag
                        self.lin = nn.Linear(d, d)

                    def forward(self, x: Float[Tensor, "t d"]) -> None:
                        {body}
                """
            with self.subTest(body):
                if message is None:
                    self.accepts(src, {"C.__init__": ["m >= 0", "d >= 0"]})
                else:
                    self.rejects(src, message)

    def test_a_function_cannot_assign_a_modules_attribute(self):
        self.rejects(
            self.CACHE
            + """
        def reset(cache: Cache) -> None:
            cache.kept = torch.zeros(3, 4)
        """,
            "`cache.kept` can only be assigned by the module it belongs to",
        )


class ModuleLists(Checks):
    """nn.ModuleList filled by append, and numbered modules (docs/28)."""

    LAYER = """
        class Layer(nn.Module):
            def __init__(self, a: int, b: int):
                super().__init__()
                self.proj = nn.Linear(a, b)

            def forward(self, x: Float[Tensor, "*n a"]) -> Float[Tensor, "*n b"]:
                return self.proj(x)
        """

    def stack(self, init: str, forward: str) -> str:
        """A module whose __init__ and forward have these lines."""
        pad = "\n" + " " * 16
        return (
            self.LAYER
            + f"""
        class Stack(nn.Module):
            def __init__(self, n: int, d: int):
                super().__init__()
                {pad.join(init.splitlines())}

            def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                {pad.join(forward.splitlines())}
                return x
        """
        )

    LOOP = "for layer in self.layers:\n    x = layer(x)"

    def checks(self, init: str, forward: str = LOOP):
        r = report(self.stack(init, forward))
        self.assertEqual(r.errors, [])

    def test_append(self):
        for item in ["Layer(d, d)", "Layer(d + i - i, d)"]:
            with self.subTest(item):
                self.checks(
                    "self.layers = nn.ModuleList()\n"
                    f"for i in range(n):\n    k = d\n    self.layers.append({item})"
                )

    def test_appends_that_are_not_one_kind_of_module(self):
        empty = "self.layers = nn.ModuleList()\n"
        for init in [
            empty,
            empty + "self.layers.append(Layer(d, d))",
            empty + "for i in range(n):\n    if i > 0:\n        self.layers.append(Layer(d, d))",
            empty
            + "for i in range(n):\n    if i > 0:\n        self.layers.append(Layer(d, 3))\n"
            + "    self.layers.append(Layer(d, d))",
            empty + "for i in range(n):\n    self.layers.append(Layer(d, d))\n" * 2,
        ]:
            with self.subTest(init):
                self.rejects(self.stack(init, self.LOOP), "an nn.ModuleList must be built as")

    def test_a_size_from_an_earlier_iteration(self):
        self.rejects(
            self.stack(
                "self.layers = nn.ModuleList()\nk = d\n"
                "for i in range(n):\n    self.layers.append(Layer(k, d))\n    k = 2 * d",
                self.LOOP,
            ),
            "`k (reassigned)` isn't an int or float parameter",
        )

    def test_sizes_that_differ(self):
        init = "self.layers = nn.ModuleList([Layer(d + i, d + i) for i in range(n)])"
        use = "for i, layer in enumerate(self.layers):\n    y = layer(torch.zeros(x.size(1){}))"
        self.checks(init, use.format(" + i"))
        self.rejects(self.stack(init, use.format("")), "expected a = d + (layer (index)), got d")
        self.rejects(self.stack(init, self.LOOP), "expected a = d + (layer (index)), got d")
        # enumerate counts from 0, whatever the range
        init = init.replace("range(n)", "range(2, n)")
        self.checks(init, use.format(" + i + 2"))
        self.rejects(self.stack(init, use.format(" + i")), "expected a = d")

    def test_two_loops_over_one_list(self):
        init = "self.layers = nn.ModuleList([Layer(d + i, d + i) for i in range(n)])"
        use = (
            "for i, layer in enumerate(self.layers):\n    y = torch.zeros(x.size(1) + i)\n"
            "    for j, layer in enumerate(self.layers):\n        z = layer(y)"
        )
        self.rejects(self.stack(init, use), "expected a = d + (layer (index))")

    def test_the_index_is_in_range(self):
        init = "self.layers = nn.ModuleList([Layer(d, d) for _ in range(n)])\n"
        use = "for i, layer in enumerate(self.layers):\n    y = self.w[i]"
        self.checks(init + "self.w = torch.zeros(n)", use)
        self.rejects(self.stack(init + "self.w = torch.zeros(3)", use), "may be out of range")

    def test_mask_or_none(self):
        """A mask that a dim decides whether there is, passed on (L9)."""
        src = """
            def attend(
                x: Float[Tensor, "t d"], mask: Optional[Float[Tensor, "t t"]]
            ) -> Float[Tensor, "t d"]:
                scores = x @ x.transpose(0, 1)
                if mask is not None:
                    scores = scores + mask
                return scores @ x

            def f(x: Float[Tensor, "t d"], n: int) -> Float[Tensor, "t d"]:
                t = x.size(0)
                mask = None
                if t > 1:
                    mask = torch.full((t, t), float("-inf"))
                    mask = torch.triu(mask, diagonal=1)
                    mask = torch.hstack([torch.zeros((t, 0)), mask])
                for _ in range(n):
                    x = attend(x, mask)
                return x
            """
        self.accepts(src)
        self.rejects(src.replace("zeros((t, 0))", "zeros((t, 1))"), "attend")


class Decoding(Checks):
    """Loops that stop early or start differently, writes in place, and arrays
    made from lists (docs/29)."""

    def test_break_and_continue(self):
        self.accepts(
            """
            def good_break(x: Float[Tensor, "n d"], k: int, e: float) -> Float[Tensor, "n d"]:
                for i in range(k):
                    x = x * 2
                    if x.sum() > e:
                        break
                    x = x + 1
                return x

            def good_break_grow(x: Float[Tensor, "n"], k: int, e: float) -> Float[Tensor, ""]:
                for i in range(k):
                    x = torch.cat((x, torch.zeros(1)))
                    if x.sum() > e:
                        break
                return x.sum()

            def good_continue(x: Float[Tensor, "n"], k: int, e: float) -> Float[Tensor, "n"]:
                for i in range(k):
                    if x.sum() > e:
                        continue
                    x = x + 1
                return x
            """,
            {},
        )
        for src, message in [
            (
                """
                def bad_break_grow(x: Float[Tensor, "n"], k: int, e: float) -> Float[Tensor, "n+k"]:
                    assert k >= 0
                    for i in range(k):
                        x = torch.cat((x, torch.zeros(1)))
                        if x.sum() > e:
                            break
                    return x
                """,
                "expected n + k, got ?",
            ),
            (
                """
                def bad_break_mid(x: Float[Tensor, "n d"], k: int, e: float) -> Float[Tensor, "n d"]:
                    for i in range(k):
                        y = x
                        x = x.sum(dim=0)
                        if x.sum() > e:
                            break
                        x = y
                    return x
                """,
                "where it's left",
            ),
            (
                """
                def bad_break_mid2(x: Float[Tensor, "n d"], k: int, e: float) -> Float[Tensor, "n d"]:
                    for i in range(k):
                        y = x
                        x = x.transpose(0, 1)
                        if x.sum() > e:
                            break
                        x = y
                    return x
                """,
                "expected n, got ?",
            ),
            (
                """
                def bad_all_break(x: Float[Tensor, "n"], k: int) -> Float[Tensor, "n"]:
                    for i in range(k):
                        x = x[:1]
                        break
                    return x
                """,
                "expected n, got ?",
            ),
            (
                """
                def bad_continue(x: Float[Tensor, "n d"], k: int, e: float) -> Float[Tensor, "n d"]:
                    for i in range(k):
                        y = x
                        x = x.transpose(0, 1)
                        if x.sum() > e:
                            continue
                        x = y
                    return x
                """,
                "must keep its shape",
            ),
            (
                """
                def bad_continue_grow(x: Float[Tensor, "n"], k: int, e: float) -> Float[Tensor, "n+k"]:
                    assert k >= 0
                    for i in range(k):
                        if x.sum() > e:
                            continue
                        x = torch.cat((x, torch.zeros(1)))
                    return x
                """,
                "must keep its shape",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)

    def test_a_first_iteration_unlike_the_others(self):
        self.accepts(
            """
            def good_window(x: Float[Tensor, "n"], a: int) -> Float[Tensor, "n"]:
                assert a >= 1
                prev = 0
                for cur in range(a, x.size(0)):
                    w = x[prev:cur]
                    assert_len = w[0]
                    prev = cur
                return x

            def good_after(x: Float[Tensor, "n"], a: int) -> Float[Tensor, "n-1"]:
                assert a >= 1
                assert a < x.size(0)
                prev = 0
                for cur in range(a, x.size(0)):
                    prev = cur
                return torch.zeros(prev)
            """,
            {},
        )
        for src, message in [
            (
                """
                def bad_window(x: Float[Tensor, "n"], a: int) -> Float[Tensor, "n"]:
                    assert a >= 1
                    prev = 0
                    for cur in range(a, x.size(0)):
                        w = x[prev:cur] + torch.zeros(7)
                        prev = cur
                    return x
                """,
                "A = [cur], B = [7]",
            ),
            (
                """
                def bad_after(x: Float[Tensor, "n"], a: int) -> Float[Tensor, "{a}"]:
                    assert a >= 1
                    prev = 0
                    for cur in range(a, x.size(0)):
                        prev = cur
                    return torch.zeros(prev)
                """,
                "if (max(0, n",
            ),
            (
                """
                def bad_after_break(x: Float[Tensor, "n"], a: int, e: float) -> Float[Tensor, "n-1"]:
                    assert a >= 1
                    assert a < x.size(0)
                    prev = 0
                    for cur in range(a, x.size(0)):
                        prev = cur
                        if x[cur] > e:
                            break
                    return torch.zeros(prev)
                """,
                "expected n - 1, got prev",
            ),
            (
                """
                def bad_third(x: Float[Tensor, "n"], k: int) -> Float[Tensor, "n"]:
                    m = 0
                    for i in range(k):
                        m = m + i + 1
                    return torch.zeros(m)
                """,
                "expected n, got m",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)

    def test_in_place(self):
        self.accepts(
            """
            def good_aug(x: Float[Tensor, "d"], y: Float[Tensor, "n d"], n: int) -> Float[Tensor, "n d"]:
                y += x
                k = 0
                for i in range(3):
                    k += 2
                y[:, 0] += torch.zeros(y.size(0))
                assert k == 6
                y.add_(x).mul_(torch.ones(y.size(0), 1))
                y.clamp_(0, 1)
                y.zero_()
                return y
            """,
            {"good_aug": ["d >= 1"]},
        )
        for src, message in [
            (
                """
                def bad_aug(x: Float[Tensor, "d"], y: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                    x += y
                    return x
                """,
                "operator.inplace",
            ),
            (
                """
                def bad_inplace(x: Float[Tensor, "d"], y: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                    x.add_(y)
                    return y
                """,
                "operator.inplace",
            ),
            (
                """
                def bad_unsq(x: Float[Tensor, "d"]) -> Float[Tensor, "d"]:
                    x.unsqueeze_(0)
                    return x
                """,
                "operator.inplace",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)

    def test_arrays_from_lists(self):
        self.accepts(
            """
            def data(n: int) -> Float[Tensor, "2 3"]:
                a = torch.tensor([[1, 2, 3], [4, 5, n]])
                b = torch.tensor([False] * n)
                c = torch.tensor([[0, 1]] * 3)
                d = torch.tensor(3.0)
                e = torch.tensor([0 for _ in range(n)])
                return a + c.transpose(0, 1) + d + (b & b).sum() + e.sum()
            """,
            {"data": ["n >= 0"]},
        )
        for src, message in [
            (
                """
                def bad_data(x: Float[Tensor, "2"]) -> Float[Tensor, "2"]:
                    return torch.tensor([x, x])
                """,
                "torch.full",
            ),
            (
                """
                def bad_data2(x: Float[Tensor, "2"]) -> Float[Tensor, "2"]:
                    return torch.tensor([[1.0, 2.0], [3.0]])
                """,
                "have different lengths",
            ),
            (
                """
                def bad_all(x: Float[Tensor, "2 3"]) -> Float[Tensor, "2 3"]:
                    if all(x):
                        x = x + 1
                    return x
                """,
                "builtins.all",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)

    def test_branches_with_different_numbers_of_dims(self):
        self.accepts(
            """
            def good_rank(x: Float[Tensor, "n"], e: float) -> Float[Tensor, "n"]:
                if x.sum() > e:
                    y = x.reshape(-1, 1)
                else:
                    y = x
                return y.reshape(-1)
            """,
            {},
        )
        for src, message in [
            (
                """
                def bad_rank(x: Float[Tensor, "n"], e: float) -> Float[Tensor, "n"]:
                    if x.sum() > e:
                        y = x.reshape(-1, 1)
                    else:
                        y = x
                    return y + x
                """,
                "checked after each branch, because",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)

    def test_a_count(self):
        """An int that changes irregularly is some int."""
        src = """
            def f(x: Float[Tensor, "n"], k: int) -> Float[Tensor, "n"]:
                count = 0
                last = 0
                for i in range(k):
                    w = torch.zeros(last)
                    if x.sum() > i:
                        count += 1
                    last = i
                y = x / count
                return y
            """
        self.accepts(src)
        self.rejects(src.replace("x / count", "x[count:]"), "expected n")
        self.rejects(src.replace("x / count", "x[count] + x"), "may be out of range")


class Patterns(Checks):
    """einops and einsum, whose patterns are signatures (docs/31)."""

    def check(self, call, x, ret, inferred=None):
        self.accepts(self.source(call, x, ret), {"f": inferred} if inferred else {})

    def source(self, call, x, ret):
        return f"""
            from einops import einsum, rearrange, reduce, repeat

            def f(x: Float[Tensor, "{x}"], h: int) -> Float[Tensor, "{ret}"]:
                return {call}
            """

    def test_accepted(self):
        for call, x, ret, inferred in [
            ("rearrange(x, 'b n d -> b d n')", "b n d", "b d n", None),
            ("rearrange(x, 'a b c -> b (c a)')", "b n d", "n d*b", None),
            ("rearrange(x, 'b (h d) -> h b d', h=h)", "b d", "h b d//h", ["h >= 1", "d % h == 0"]),
            ("rearrange(x, 'b (h d) -> h b d', d=4)", "b 8", "2 b 4", None),
            ("rearrange(x, '(a b c) -> a b c', a=2, c=3)", "12", "2 2 3", None),
            ("rearrange(x, '... h w -> ... (h w)')", "*b h w", "*b h*w", None),
            ("rearrange(x, 'b 1 () n -> 1 (n b)')", "b 1 1 n", "1 n*b", None),
            ("rearrange(tensor=x, pattern='n d -> d n')", "n d", "d n", None),
            ("rearrange(x, 'n d -> d n', n=2)", "2 d", "d 2", None),
            ("repeat(x, 'n -> h n 2', h=3)", "n", "3 n 2", None),
            ("repeat(x, 'n d -> (n r) d', r=2)", "n d", "n*2 d", None),
            ("reduce(x, 'n d -> d', 'mean')", "n d", "d", None),
            ("reduce(x, '... d -> 1 d', reduction='sum')", "*b d", "1 d", None),
            ("reduce(x, 'n (w 2) -> n w', 'max')", "n w", "n w//2", ["w % 2 == 0"]),
            ("einsum(x, x, 'n d, m d -> n m')", "n d", "n n", None),
            ("einsum(x, 'n d -> ')", "n d", "", None),
            ("torch.einsum('nd,md->nm', x, x)", "n d", "n n", None),
            ("torch.einsum('...d,...d', [x, x])", "*b d", "*b", None),
            ("torch.einsum('dc', x)", "n d", "d n", None),
            ("torch.einsum('ii->i', x)", "n n", "n", None),
        ]:
            with self.subTest(call):
                self.check(call, x, ret, inferred)

    def test_rejected(self):
        for call, x, ret, msg in [
            ("rearrange(x, 'b n d -> b d n')", "b n d", "b n d", "expected n, got d"),
            ("rearrange(x, 'b n -> n b')", "b n d", "n b", "parameter x (array[b, n]"),
            ("rearrange(x, 'b (h d) -> b h d', h=3)", "b 8", "b 3 k", "(h d) % h == 0"),
            ("rearrange(x, 'b (h d) -> b h d', h=0)", "b 8", "b 0 k", "h = 0 >= 1"),
            ("rearrange(x, '(a b) -> a b', a=2, b=3)", "7", "2 3", "not provable"),
            ("rearrange(x, 'n d -> d n', n=2)", "3 d", "d n", "expected n = 2, got 3"),
            ("rearrange(x, 'b (h d) -> b h d')", "b d", "b h d", "all its axes but one"),
            ("rearrange(x, 'n d -> n')", "n d", "n", "`d` is only on the left"),
            ("rearrange(x, 'n -> n d')", "n", "n d", "`d` is only on the right"),
            ("rearrange(x, 'n d -> d n', k=2)", "n d", "d n", "no axis `k`"),
            ("rearrange(x, 'n n -> n')", "n n", "n", "`n` is there twice"),
            ("rearrange(x, 'n d -> (n d')", "n d", "n*d", "unbalanced"),
            ("rearrange(x, 'n 2 -> n 2')", "n 2", "n 2", "a number other than 1"),
            ("rearrange(x, 'n d')", "n d", "n d", "one `->`"),
            ("rearrange(x, 'n d -> ... n d')", "n d", "n d", "`...` is only on the right"),
            ("rearrange(x, h)", "n d", "n d", "must be a string written out"),
            ("rearrange([x, x], 'b n -> n b')", "n", "n 2", "list of arrays"),
            ("repeat(x, 'n -> n k')", "n", "n k", "the new axis `k` needs a length"),
            ("reduce(x, 'n d -> d', 'median')", "n d", "d", "`reduce` takes one of"),
            ("einsum(x, x, 'n d, d m -> n m')", "n d", "n n", "expected d, got n"),
            ("einsum(x, 'n d -> n k')", "n d", "n k", "`k` is only on the right"),
            ("einsum(x, '(n d) -> n')", "n", "n", "only names and `...`"),
            ("torch.einsum('nd,md->nm', x)", "n d", "n n", "missing argument `operand 2`"),
            ("torch.einsum('nd->dn', x)", "n d", "n d", "expected n, got d"),
        ]:
            with self.subTest(call):
                self.rejects(self.source(call, x, ret), msg)

    def test_dividing_a_product(self):
        """(d * h) // h is d, through any number of steps."""
        src = """
            from einops import rearrange

            class Split(nn.Module):
                def __init__(self, dim: int, h: int, d: int):
                    super().__init__()
                    self.h = h
                    self.qkv = nn.Linear(dim, d * h * 3)

                def forward(self, x: Float[Tensor, "b dim"]) -> Float[Tensor, "b h d"]:
                    q, k, v = self.qkv(x).chunk(3, dim=-1)
                    return rearrange(q + k + v, "b (h d) -> b h d", h=self.h)
            """
        self.accepts(
            src, {"Split.__init__": ["dim >= 0", "h >= 0", "d >= 0"], "Split.forward": ["h >= 1"]}
        )
        self.rejects(src.replace("d * h * 3", "d * h * 4"), "(h d) % h == 0")
        self.rejects(src.replace("d * h * 3", "(d * h + 1) * 3"), "expected d, got (d * h) + 1")
        self.rejects(src.replace('"b h d"]', '"b d h"]'), "expected d, got h")


class ArrayLists(Checks):
    """Lists of arrays that a loop appends to (docs/32)."""

    def test_filled_by_a_loop(self):
        self.accepts(
            """
            def ok1(x: Float[Tensor, "t b d"]) -> Float[Tensor, "b t d"]:
                ys = []
                for i in range(x.size(0)):
                    ys.append(x[i] * 2)
                return torch.stack(ys, dim=1)

            def ok2(x: Float[Tensor, "b d"], k: int) -> Float[Tensor, "b d*{k}"]:
                assert k >= 1
                ys = []
                for i in range(k):
                    ys.append(x)
                return torch.cat(ys, dim=-1)

            def ok3(x: Float[Tensor, "b d"], k: int) -> Float[Tensor, "{k+1} b d"]:
                assert k >= 0
                ys = [x]
                for i in range(k):
                    ys.append(torch.relu(ys[-1]))
                return torch.stack(ys)

            def ok5(x: Float[Tensor, "b d"], k: int) -> Float[Tensor, "{k} b d//2"]:
                assert k >= 1
                ys = []
                for i in range(k):
                    h = x[:, : x.size(1) // 2]
                    ys.append(h)
                return torch.stack(ys)

            def ok6(x: Float[Tensor, "b d"], k: int, m: int) -> Float[Tensor, "{k} {m} b d"]:
                assert k >= 1
                assert m >= 1
                rows = []
                for i in range(k):
                    row = []
                    for j in range(m):
                        row.append(x)
                    rows.append(torch.stack(row))
                return torch.stack(rows)

            def ok9(x: Float[Tensor, "*b d"], k: int) -> Float[Tensor, "{k} *b d"]:
                assert k >= 1
                ys = []
                for i in range(k):
                    ys.append(x)
                return torch.stack(ys)

            def bad2(x: Float[Tensor, "b d"], k: int) -> Float[Tensor, "{k} b d"]:
                assert k >= 0
                ys = []
                for i in range(k):
                    ys.append(x)
                return torch.stack(ys)
            """,
            {"ok1": ["t >= 1"], "bad2": ["k >= 1"]},
        )
        for src, message in [
            (
                """
                def bad1(x: Float[Tensor, "t b d"]) -> Float[Tensor, "t b d"]:
                    ys = []
                    for i in range(x.size(0)):
                        ys.append(x[i])
                    return torch.stack(ys, dim=1)
                """,
                "expected t, got b",
            ),
            (
                """
                def bad4(x: Float[Tensor, "b d"]) -> Float[Tensor, "2 b d"]:
                    ys = [x]
                    ys.append(x.sum(dim=0))
                    return torch.stack(ys)
                """,
                "must all have the same shape",
            ),
            (
                """
                def bad5(x: Float[Tensor, "b d"], k: int) -> Float[Tensor, "b d"]:
                    ys = []
                    for i in range(k):
                        ys.append(x[:i])
                    return x
                """,
                "must all have the same shape",
            ),
            (
                """
                def bad11(x: Float[Tensor, "b d"], k: int, e: float) -> Float[Tensor, "{k} b d"]:
                    assert k >= 1
                    ys = []
                    for i in range(k):
                        if x.sum() > e:
                            ys.append(x)
                    return torch.stack(ys)
                """,
                "`ys` must keep its shape",
            ),
            (
                """
                def bad14(x: Float[Tensor, "b d"], k: int) -> Float[Tensor, "b d"]:
                    ys = []
                    for i in range(k):
                        x = torch.cat((x, x[:1]))
                        ys.append(x)
                    return ys[0]
                """,
                "`x` must keep its shape",
            ),
            (
                """
                def bad16(x: Float[Tensor, "b d"], k: int) -> Float[Tensor, "b d"]:
                    ys = []
                    for i in range(3):
                        ys.append(3)
                    return x
                """,
                "only an array can be in a list",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)

    def test_uses(self):
        self.accepts(
            """
            def ok4(x: Float[Tensor, "b d"], y: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                ys = []
                ys.append(x)
                ys += [y, x]
                assert len(ys) == 3
                out = torch.zeros_like(x)
                for i, z in enumerate(ys):
                    out = out + z
                return out + ys[2]

            def ok8(x: Float[Tensor, "b d"], e: float) -> Float[Tensor, "b d"]:
                ys = [x]
                if x.sum() > e:
                    ys.append(x)
                return torch.stack(ys).sum(dim=0)
            """,
            {},
        )
        for src, message in [
            (
                """
                def bad3(x: Float[Tensor, "b d"]) -> Float[Tensor, "n b d"]:
                    ys = [x]
                    zs = ys
                    ys.append(x)
                    return torch.stack(zs)
                """,
                "`ys` is a list, which can only be",
            ),
            (
                """
                def bad8(x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    ys = [x]
                    ys.append(x)
                    return ys
                """,
                "`ys` is a list, which can only be",
            ),
            (
                """
                def bad9(x: Float[Tensor, "b d"]) -> Float[Tensor, "2 b d"]:
                    ys = [x]
                    ys.append(x)
                    return ys * 2
                """,
                "`ys` is a list, which can only be",
            ),
            (
                """
                def bad12(x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    ys = [x]
                    for y in ys:
                        ys.append(y)
                    return x
                """,
                "the loop can't change `ys`",
            ),
            (
                """
                def bad13(x: Float[Tensor, "b d"], ys: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    ys.append(x)
                    return x
                """,
                "`ys` is an array, which has no `append`",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)

    def test_stopping_early(self):
        self.accepts(
            """
            def ok7(x: Float[Tensor, "b d"], k: int, e: float) -> Float[Tensor, "b d"]:
                ys = [x]
                for i in range(k):
                    if x.sum() > e:
                        break
                    ys.append(x)
                return torch.stack(ys).sum(dim=0)

            def grewlen(x: Float[Tensor, "n"], y: Float[Tensor, "1"], k: int, e: float) -> Float[Tensor, "n"]:
                n = x.size(0)
                for i in range(k):
                    x = torch.cat((x, y))
                    if x.sum() > e:
                        break
                return x[: n]

            def first(x: Float[Tensor, "b d"], k: int, e: float) -> Float[Tensor, "b d"]:
                assert k >= 1
                ys = []
                for i in range(k):
                    ys.append(x)
                    if x.sum() > e:
                        break
                return torch.stack(ys)[0]
            """,
            {},
        )
        for src, message in [
            (
                """
                def bad10(x: Float[Tensor, "b d"], k: int, e: float) -> Float[Tensor, "{k} b d"]:
                    assert k >= 1
                    ys = []
                    for i in range(k):
                        ys.append(x)
                        if x.sum() > e:
                            break
                    return torch.stack(ys)
                """,
                "expected k, got ?",
            ),
            (
                """
                def notfirst(x: Float[Tensor, "b d"], k: int, e: float) -> Float[Tensor, "b d"]:
                    assert k >= 1
                    ys = []
                    for i in range(k):
                        if x.sum() > e:
                            break
                        ys.append(x)
                    return torch.stack(ys)[0]
                """,
                "Precondition not provable: n = ? >= 1",
            ),
            (
                """
                def shrank(x: Float[Tensor, "n"], k: int, e: float) -> Float[Tensor, "n"]:
                    n = x.size(0)
                    z = x
                    for i in range(k):
                        x = x[1:]
                        if x.sum() > e:
                            break
                        x = z
                    return x[: n]
                """,
                "expected n, got ?[:n]",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)

    def test_what_holds_only_in_the_loop(self):
        self.accepts(
            """
            def bad15(x: Float[Tensor, "b d"], k: int) -> Float[Tensor, "b d"]:
                ys = []
                for i in range(k):
                    ys = []
                    ys.append(x)
                return torch.stack(ys).sum(dim=0)
            """,
            {"bad15": ["k >= 1"]},
        )
        for src, message in [
            (
                """
                def neg(x: Float[Tensor, "n"], y: Float[Tensor, "m"], k: int) -> Float[Tensor, "n"]:
                    ys = []
                    for i in range(k):
                        assert y.size(0) >= x.size(0)
                        ys.append(torch.zeros(y.size(0) - x.size(0)))
                    return torch.zeros(y.size(0) - x.size(0))
                """,
                "may be negative",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)

    def test_split_by_sizes(self):
        self.accepts(
            """
            def split2(x: Float[Tensor, "b 7"]) -> Float[Tensor, "b 3"]:
                a, b, c = torch.split(x, split_size_or_sections=[1, 3, 3], dim=-1)
                return b
            """,
            {},
        )
        for src, message in [
            (
                """
                def badsplit(x: Float[Tensor, "b 7"]) -> Float[Tensor, "b 3"]:
                    a, b = x.split([3, 3], dim=-1)
                    return b
                """,
                "a + b = 6",
            ),
            (
                """
                def badsplit2(x: Float[Tensor, "b 7"]) -> Float[Tensor, "b 3"]:
                    a, b = x.split([3, -1], dim=-1)
                    return a
                """,
                "-1 can't be inferred",
            ),
            (
                """
                def split1(x: Float[Tensor, "b d"], k: int) -> Float[Tensor, "b {k}"]:
                    a, b = x.split([k, x.size(1) - k], dim=1)
                    return a
                """,
                "d - k may be negative",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)


class PostInit(Checks):
    """Fields that a dataclass's __post_init__ works out (docs/33)."""

    def source(self, fields, post, body, ret):
        post = "\n".join(" " * 20 + s for s in post.split("\n"))
        fields = "\n".join(" " * 16 + s for s in fields.split("\n"))
        return f"""
            import math
            from dataclasses import dataclass
            from typing import Union

            @dataclass
            class C:
{fields}
                def __post_init__(self):
{post}
                def fix(self):
                    self.m = 7

            def reset(c):
                c.n = 9

            def f(c: C, x: Float[Tensor, "{{c.n}}"]) -> Float[Tensor, "{ret}"]:
                return {body}
            """

    def test_known(self):
        n_m = "n: int\nm: int = 0"
        for fields, post, body, ret in [
            ("n: int", "self.k = 2 * self.n", "torch.cat((x, x))", "{c.k}"),
            ("n: int", "self.k = int(self.n * 2)", "torch.cat((x, x))", "{c.k}"),
            ("n: int", 'object.__setattr__(self, "k", self.n)', "x", "{c.k}"),
            (n_m, "assert self.n == self.m", "x", "{c.m}"),
            (n_m, "if self.n != self.m:\n    raise ValueError()", "x", "{c.m}"),
            (n_m, "self.m += 1\nassert self.n == self.m", "x", "{c.m}"),
        ]:
            with self.subTest(post):
                self.accepts(self.source(fields, post, body, ret))

    def test_kinds(self):
        for fields, post, inferred in [
            ("n: int\nm: Optional[int] = None", "if self.m is None:\n    self.m = self.n", []),
            ("n: int\nm: Optional[int] = None", "self.m = self.m or self.n", []),
            ("n: int\nm: Union[int, str] = 'auto'", "if self.m == 'auto':\n    self.m = 4", []),
            ("n: int\nm: int | str = 'auto'", "self.m = 4 if self.m == 'auto' else self.m", []),
            ("n: int", "self.m = math.ceil(self.n / 3)", None),
            ("n: int", "self.m = max(self.n, 3)", None),
        ]:
            with self.subTest(post):
                src = self.source(fields, post, "torch.zeros(c.m)", "{c.m}")
                self.accepts(src, {"f": ["m >= 0"]} if inferred is not None else {})

    def test_not_known(self):
        n_m = "n: int\nm: int = 0"
        for fields, post, msg in [
            # facts about values that the fields no longer have
            (n_m, "assert self.n == self.m\nself.n += 1", "expected m, got n"),
            (n_m, "self.m = self.n\nself.n = self.n + 1", "expected m, got n"),
            (n_m, "self.m = self.m + self.n", "expected m, got n"),
            # or that may not be reached
            (n_m, "if self.n > 3:\n    return\nassert self.n == self.m", "expected m, got n"),
            (n_m, "if self.n > 3:\n    self.m = self.n", "expected m, got n"),
            (n_m, "k = 3\nassert self.n == self.m + k - 3 * 1", "expected m, got n"),
            # fields that aren't ints, or may not be
            (n_m, "self.m = self.n\nself.fix()", "`C.m` isn't one"),
            (n_m, "self.m = self.n\nreset(self)", "isn't one"),
            (n_m, "for i in range(3):\n    self.m = i", "`C.m` isn't one"),
            ("n: int", "if self.n > 3:\n    self.m = 3", "`C.m` isn't one"),
            ("n: int\nm: Union[int, str] = 'auto'", "pass", "`C.m` isn't one"),
            ("n: int\nm: Union[int, str] = 'a'", "if self.n == 3:\n    self.m = 3", "isn't one"),
        ]:
            with self.subTest(post):
                self.rejects(self.source(fields, post, "x", "{c.m}"), msg)

    def test_methods(self):
        """A module's methods know the facts about the config it was given."""
        src = """
            from dataclasses import dataclass

            @dataclass
            class C:
                d: int
                h: int

                def __post_init__(self):
                    assert self.d % self.h == 0
                    self.k = self.d // self.h

            class M(nn.Module):
                def __init__(self, c: C):
                    super().__init__()
                    self.c = c

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b h k"]:
                    return x.view(x.size(0), self.c.h, self.c.k)
            """
        self.accepts(src, {"M.__init__": ["h >= 1"]})
        self.rejects(src.replace("assert self.d % self.h == 0", "pass"), "in M.forward")

    def test_modes(self):
        src = """
            class M(nn.Module):
                def __init__(self, d: int):
                    super().__init__()
                    self.d = d

                def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                    return x

            def f(m: M, x: Float[Tensor, "n {m.d}"]) -> Float[Tensor, "n"]:
                m.eval()
                with torch.no_grad(), torch.autocast("cuda"):
                    y = m(x)
                    with torch.inference_mode():
                        return y.sum(dim=1)
            """
        self.accepts(src)
        self.rejects(src.replace("dim=1", "dim=0"), "expected n, got m.d")
        self.rejects(
            src.replace("return x", "self.eval()\n                    return x"), "own method"
        )
        self.rejects(src.replace("torch.no_grad()", "open('f')"), "`with` isn't supported")


class MadeModules(Checks):
    """Functions that make a module, and class constants (docs/34, G1 and G2)."""

    HEAD = """
            def conv3x3(i: int, o: int, stride: int = 1, *, groups: int = 1) -> nn.Conv2d:
                k = 3
                return nn.Conv2d(i, o, k, stride=stride, padding=k // 2, groups=groups)

            def twice(i: int) -> nn.Conv2d:
                return conv3x3(i, 2 * i)
"""

    def module(self, init, body, params="", ret=""):
        lines = "\n".join(" " * 20 + s for s in init.split("\n"))
        return f"""{self.HEAD}
            class M(nn.Module):
                expansion: int = 2
                flag = True

                def __init__(self, c: int, o: int):
                    super().__init__()
{lines}

                def forward(self, x: Float[Tensor, "{params}"]) -> Float[Tensor, "{ret}"]:
                    return {body}
            """

    def test_functions(self):
        for init, body, params, ret in [
            ("self.a = conv3x3(c, o)", "self.a(x)", "b c h w", "b o h w"),
            ("self.a = conv3x3(o=o, i=c, stride=2)", "self.a(x)", "b c 9 9", "b o 5 5"),
            ("self.a = twice(c)", "self.a(x)", "b c h w", "b {self.a.out_channels} h w"),
            ("self.a = twice(c)", "self.a(x)", "b c h w", "b 2*c h w"),
            ("m = 3 * c\nself.a = twice(m)", "self.a(x)", "b 3*c h w", "b 6*c h w"),
            ("self.a = conv3x3(c, o * self.expansion)", "self.a(x)", "b c h w", "b o*2 h w"),
            ("self.a = conv3x3(c, M.expansion)", "self.a(x)", "b c h w", "b 2 h w"),
            ("self.a = twice(c)", "x if self.flag else self.a(x)", "b c h w", "b c h w"),
        ]:
            with self.subTest(init, ret=ret):
                self.assertEqual(report(self.module(init, body, params, ret)).errors, [])

    def test_function_errors(self):
        for init, body, params, ret, message in [
            ("self.a = conv3x3(c, o)", "self.a(x)", "b c h w", "b c h w", "expected c, got o"),
            ("self.a = conv3x3(c)", "self.a(x)", "b c h w", "b c h w", "missing argument `o`"),
            ("self.a = conv3x3(c, o, 1, 1)", "self.a(x)", "b c h w", "b o h w", "too many"),
            ("self.a = conv3x3(4, 6, groups=4)", "x", "n", "n", "Precondition not provable"),
        ]:
            with self.subTest(init, message=message):
                self.rejects(self.module(init, body, params, ret), message)

    def test_bodies(self):
        for body, message in [
            ("return nn.Conv2d(n, n, 1)", "this must return a new module, `Linear(...)`"),
            ("return f(n)", "`f` calls itself"),
            ("return n", "`f` makes a module, so it can only assign"),
            ("for _ in range(2):\n    n = n + 1\nreturn nn.Linear(n, n)", "can only assign"),
            ("return nn.Linear(-1, n)", "Precondition not provable"),
        ]:
            lines = "\n".join(" " * 20 + s for s in body.split("\n"))
            with self.subTest(body):
                self.rejects(f"""
                def f(n: int) -> nn.Linear:
{lines}
                """, message)  # fmt: skip

    def test_shadowed(self):
        """A name that a function reads isn't its caller's parameter."""
        self.rejects(
            """
            def f(n: int) -> nn.Linear:
                return nn.Linear(n, M.k)

            class M(nn.Module):
                k = 3

                def __init__(self, n: int, M: int):
                    super().__init__()
                    self.a = f(n)

                def forward(self, x: Float[Tensor, "b n"]) -> Float[Tensor, "b 3"]:
                    return self.a(x)
            """,
            "`f` uses `M`, which is a parameter of `M.__init__` here",
        )

    def test_constants(self):
        for changed in ["self.k = n", "M.k = 5"]:
            self.rejects(
                f"""
                class M(nn.Module):
                    k: int = 3

                    def __init__(self, n: int):
                        super().__init__()
                        {changed}
                """,
                "nothing may assign it again",
            )

    def test_layers(self):
        for init, body, params, ret in [
            ("self.a = nn.BatchNorm2d(c)", "self.a(x)", "b c h w", "b c h w"),
            ("self.a = nn.MaxPool2d(2)", "self.a(x)", "b c 8 7", "b c 4 3"),
            ("self.a = nn.MaxPool2d(3, 2, 1)", "self.a(x)", "c 8 7", "c 4 4"),
            ("self.a = nn.AdaptiveAvgPool2d((3, 5))", "self.a(x)", "b c h w", "b c 3 5"),
            ("self.a = nn.AdaptiveAvgPool2d(1)", "self.a(x)", "c h w", "c 1 1"),
        ]:
            with self.subTest(init):
                self.assertEqual(report(self.module(init, body, params, ret)).errors, [])
        for init, body, params, ret in [
            ("self.a = nn.BatchNorm2d(c)", "self.a(x)", "c h w", "c h w"),
            ("self.a = nn.MaxPool2d(3)", "self.a(x)", "b c 8 7", "b c 4 4"),
            ("self.a = nn.MaxPool2d(3)", "self.a(x)", "b c 2 7", "b c 1 2"),
            ("self.a = nn.MaxPool2d(2, padding=2)", "x", "n", "n"),
            ("self.a = nn.AdaptiveAvgPool2d((3, 5))", "self.a(x)", "b c h w", "b c 5 3"),
            ("self.a = nn.AdaptiveAvgPool2d((3, 5, 1))", "x", "n", "n"),
        ]:
            with self.subTest(init, ret=ret):
                self.assertNotEqual(report(self.module(init, body, params, ret)).errors, [])


class Sequentials(Checks):
    """nn.Sequential (docs/35)."""

    def module(self, init, body, params, ret):
        lines = "\n".join(" " * 20 + s for s in init.split("\n"))
        return f"""
            def mlp(d: int, k: int) -> nn.Sequential:
                return nn.Sequential(nn.Linear(d, k), nn.GELU(), nn.Linear(k, d))

            class Block(nn.Module):
                def __init__(self, d: int):
                    super().__init__()
                    self.a = mlp(d, 2 * d)

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    return x + self.a(x)

            class M(nn.Module):
                def __init__(self, d: int, k: int, n: int):
                    super().__init__()
{lines}

                def forward(self, x: Float[Tensor, "{params}"]) -> Float[Tensor, "{ret}"]:
                    return {body}
            """

    def test_accepts(self):
        for init, body, params, ret in [
            ("self.a = nn.Sequential(nn.Linear(d, k), nn.ReLU())", "self.a(x)", "b d", "b k"),
            ("self.a = nn.Sequential()", "self.a(x)", "b d", "b d"),
            ("self.a = mlp(d, k)", "self.a(x)", "b d", "b d"),
            (
                "self.a = nn.Sequential(*[Block(d) for _ in range(n)], nn.Linear(d, k))",
                "self.a(x)",
                "b d",
                "b k",
            ),
            (
                "self.a = nn.Sequential(nn.Sequential(nn.Linear(d, k)), nn.Linear(k, n))",
                "self.a(x)",
                "b d",
                "b n",
            ),
            (
                "self.a = nn.Sequential(*[Block(d) for _ in range(n)])",
                "self.a(self.a(x)) + self.a(x)",
                "b d",
                "b d",
            ),
            (
                "self.a = nn.Sequential(nn.SiLU(), nn.Tanh(), nn.Sigmoid(), nn.Identity())",
                "self.a(x)",
                "b d",
                "b d",
            ),
            ("self.a = nn.Sequential(nn.Flatten())", "self.a(x)", "b d k", "b d*k"),
            ("self.a = nn.Sequential(nn.ReLU())", "self.a(x).view(-1)", "b d", "b*d"),
        ]:
            with self.subTest(init, body=body):
                self.assertEqual(report(self.module(init, body, params, ret)).errors, [])

    def test_rejects(self):
        for init, body, params, ret, message in [
            (
                "self.a = nn.Sequential(nn.Linear(d, k), nn.Linear(d, k))",
                "self.a(x)",
                "b d",
                "b k",
                "expected in_features = d, got k",
            ),
            (
                "self.a = nn.Sequential(*[nn.Linear(d, k) for _ in range(n)])",
                "self.a(x)",
                "b d",
                "b k",
                "`self.a(x)` must keep its shape in the loop",
            ),
            (
                "self.a = nn.Sequential(nn.Linear(d, k), *[Block(d) for _ in range(n)])",
                "self.a(x)",
                "b d",
                "b k",
                "in M.forward",
            ),
            (
                "self.a = nn.Sequential(nn.Linear(d, -1))",
                "x",
                "b d",
                "b d",
                "Precondition not provable",
            ),
            (
                "self.a = nn.Sequential(*[nn.Linear(d, d - 1) for _ in range(1, 3)])",
                "x",
                "b d",
                "b k",
                "in M.forward",
            ),
            ("self.a = nn.Sequential(nn.ReLU())", "self.a(x, x)", "b d", "b d", "one argument"),
            ("self.a = nn.Sequential(d)", "x", "b d", "b d", "must be built as"),
            (
                "self.a = nn.Sequential(*[nn.Linear(i, i) for i in range(n)])",
                "x",
                "b d",
                "b d",
                "can't use `i`",
            ),
            (
                "self.a = nn.Sequential(*[Block(d) for _ in range(n)])",
                "self.a(x) if x.size(0) > 3 else x",
                "b d",
                "b d",
                "in a statement of its own",
            ),
            (
                "self.a = nn.Sequential(nn.ReLU())",
                "self.a(x.transpose(0, 1)).view(-1)",
                "b d",
                "b*d",
                "`view` needs an array that's contiguous",
            ),
            ("self.a = nn.Sequential(nn.Flatten())", "self.a(x)", "d", "d 1", "in M.forward"),
        ]:
            with self.subTest(init, body=body):
                self.rejects(self.module(init, body, params, ret), message)

    def test_a_repeated_module_may_not_run(self):
        """What a module of *[...] asserts isn't known after it: there may be
        none."""
        self.rejects(
            """
            class Pick(nn.Module):
                def __init__(self, d: int):
                    super().__init__()

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    assert x.size(0) >= 3
                    return x

            class M(nn.Module):
                def __init__(self, d: int, n: int):
                    super().__init__()
                    self.a = nn.Sequential(*[Pick(d) for _ in range(n)])

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "d"]:
                    return self.a(x)[2]
            """,
            "index 2 may be out of range",
        )

    def test_unknown_modules(self):
        self.rejects(
            """
            def f(m: nn.Sequential, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                return m(x)
            """,
            "the modules of this nn.Sequential aren't known here",
        )


class Specialised(Checks):
    """Constructors that take classes, functions, lists and flags, and build
    modules in a method (docs/36)."""

    HEAD = """
            from typing import Callable, List, Type, Union

            class A(nn.Module):
                k: int = 1

                def __init__(self, i: int, o: int):
                    super().__init__()
                    self.a = nn.Linear(i, o * self.k)

                def forward(self, x: Float[Tensor, "b i"]) -> Float[Tensor, "b {self.a.out_features}"]:
                    return self.a(x)

            class B(nn.Module):
                k: int = 2

                def __init__(self, i: int, o: int):
                    super().__init__()
                    if o > 100:
                        raise ValueError("too large")
                    self.a = nn.Linear(i, o * self.k)

                def forward(self, x: Float[Tensor, "b i"]) -> Float[Tensor, "b {self.a.out_features}"]:
                    return self.a(x)
"""

    def module(self, params, init, ret="b o", body="self.net(x)", more=""):
        def lines(s, n):
            return textwrap.indent(textwrap.dedent(s).strip("\n"), " " * n)

        return f"""{self.HEAD}
            class M(nn.Module):
                def __init__(self, i: int, o: int, {params}):
                    super().__init__()
{lines(init, 20)}

{lines(more, 16)}

                def forward(self, x: Float[Tensor, "b i"]) -> Float[Tensor, "{ret}"]:
                    return {body}
            """

    CLASS = "c: Type[Union[A, B]]"

    def test_classes(self):
        for params, init in [
            (self.CLASS, "self.net = nn.Sequential(c(i, 3), nn.Linear(3 * c.k, o))"),
            ("c: Type[A] = A", "self.net = c(i, o)"),
            ("c: Optional[Type[A]] = None", "if c is None:\n    c = A\nself.net = c(i, o)"),
            ("c: Optional[Type[A]] = None", "self.net = nn.Linear(i, o) if c is None else c(i, o)"),
            (self.CLASS, "self.net = nn.Linear(i, o) if c is A else c(i, o // 2 * 1)"),
        ]:
            with self.subTest(init):
                self.assertEqual(report(self.module(params, init)).errors, [])
        self.rejects(
            self.module(self.CLASS, "self.net = nn.Sequential(c(i, 3), nn.Linear(3, o))"),
            "in M[c=B].forward",
            "expected in_features = 3, got 6",
        )
        self.rejects(
            self.module("c: Optional[Type[A]] = None", "self.net = c(i, o)"),
            "in M[c=None].__init__: unsupported call `None(i, o)`",
        )

    def test_calls(self):
        """The arguments select a specialisation."""
        m = self.module(self.CLASS + ", wide: bool = False", """
            n = 7
            if wide:
                n *= 2
            self.net = nn.Sequential(c(i, n), nn.Linear(n * c.k, o))
            """)  # fmt: skip
        for call, message in [
            ("M(n, n, B, True)", None),
            ("M(n, n, wide=False, c=A)", None),
            ("M(n, n, nn.Linear)", "`c` of `M` must be one of the classes `A`, `B`"),
            ("M(n, n, A, n > 3)", "`wide` of `M` decides what it's made of"),
            ("M(n, n)", "missing argument `c`"),
            ("M(n, -1, A)", "Precondition not provable"),
        ]:
            src = f"""{m}
            def make(n: int) -> M:
                return {call}
            """
            with self.subTest(call):
                if message is None:
                    self.assertEqual(report(src).errors, [])
                else:
                    self.rejects(src, message)

    def test_methods(self):
        """A method that __init__ calls runs there, and changes self."""
        make = """
            def make(self, c, n: int, k: int, wide=False) -> nn.Sequential:
                layers = []
                if wide or self.at != n * c.k:
                    layers.append(nn.Linear(self.at, n * c.k))
                self.at = n * c.k
                for _ in range(k):
                    layers.append(nn.Linear(self.at, self.at))
                return nn.Sequential(*layers)
            """
        params = self.CLASS + ", sizes: List[int]"
        init = """
            self.at = 8
            self.up = nn.Linear(i, self.at)
            self.l1 = self.make(c, 8, sizes[0])
            self.l2 = self.make(c, 16, sizes[1], wide=True)
            self.net = nn.Linear(16 * c.k, o)
            """
        body = "self.net(self.l2(self.l1(self.up(x))))"
        self.assertEqual(report(self.module(params, init, body=body, more=make)).errors, [])
        for old, new, message in [
            ("nn.Linear(16 * c.k, o)", "nn.Linear(16, o)", "in M[c=B].forward"),
            ("self.l2(self.l1(self.up(x)))", "self.l1(self.l2(self.up(x)))", "in M"),
            ("nn.Linear(self.at, self.at)", "nn.Linear(self.at, self.at + 1)", "in M[c=A].forward"),
        ]:
            src = self.module(params, init, body=body, more=make)
            self.assertIn(old, src)
            with self.subTest(new):
                self.rejects(src.replace(old, new), message)
        src = self.module(params, init, body=body, more=make)
        call = (
            "\n            def f(n: int) -> M:\n                return M(n, n, A, {})\n            "
        )
        self.assertEqual(report(src + call.format("[1, 2]")).errors, [])
        self.rejects(src + call.format("[1]"), "`sizes` needs at least 2 items, and has 1")
        self.rejects(src + call.format("n"), "`sizes` must be a list written out here")

    FUNCTION = """f: Optional[
                        Callable[[Float[Tensor, "b i"]], Float[Tensor, "b o"]]] = None"""

    def test_functions(self):
        """What a Callable is given is checked to do what it says."""
        block = self.module(
            self.FUNCTION,
            """
            assert f is not None or i == o
            self.net = nn.Linear(i, o)
            self.f = f
            """,
            body="self.net(x) + (x if self.f is None else self.f(x))",
        )
        self.assertEqual(report(block).errors, [])
        self.rejects(
            block.replace("assert f is not None or i == o", "pass"), "in M[f=None].forward"
        )
        self.rejects(block.replace("else self.f(x)", "else self.f(self.f(x))"), "in M[f=given]")
        for made, message in [
            ("M(n, n)", None),
            ("M(n, 3, nn.Linear(n, 3))", None),
            ("M(n, 3, f=nn.Sequential(nn.Linear(n, 5), nn.Linear(5, 3)))", None),
            # N needs n == 3, which is assumed: see the gaps in docs/36
            ("M(n, 3)", None),
            ("M(3, 4)", "always raises AssertionError"),
            ("M(n, 3, nn.Linear(n, 4))", "in N.__init__, `nn.Linear(n, 4)`"),
            ("M(n, 3, nn.Linear(4, 3))", "in N.__init__, `nn.Linear(4, 3)`"),
            ("M(n, 3, n)", "whether `n` is None isn't known here"),
        ]:
            src = f"""{block}
            class N(nn.Module):
                def __init__(self, n: int):
                    super().__init__()
                    self.m = {made}

                def forward(self, x: Float[Tensor, "b n"]) -> Float[Tensor, "b o"]:
                    return self.m(x)
            """
            with self.subTest(made):
                if message is None:
                    self.assertEqual(report(src).errors, [])
                else:
                    self.rejects(src, message)

    def test_guards(self):
        """What a specialised module needs, a specialised one that makes it
        needs too, if it makes any."""
        inner = self.module("c: Type[A]", """
            if o > 100:
                raise ValueError("too large")
            self.net = c(i, o)
            """)  # fmt: skip
        src = f"""{inner}
            class N(nn.Module):
                def __init__(self, o: int, c: Type[M], n: int):
                    super().__init__()
                    layers = []
                    for _ in range(n):
                        layers.append(M(o, o, A))
                    self.net = nn.Sequential(*layers)

                def forward(self, x: Float[Tensor, "b o"]) -> Float[Tensor, "b o"]:
                    return self.net(x)

            def f() -> N:
                return N(OUT, M, TIMES)
            """
        for o, n, fails in [(100, 3, False), (101, 0, False), (101, 1, True)]:
            made = src.replace("OUT", str(o)).replace("TIMES", str(n))
            with self.subTest(o=o, n=n):
                if fails:
                    self.rejects(made, "always raises ValueError")
                else:
                    self.assertEqual(report(made).errors, [])

    def test_lists_have_one_name(self):
        for init in [
            "xs = []\nys = xs\nys.append(nn.Linear(i, o))\nself.net = nn.Sequential(*xs)",
            "xs = []\nself.add(xs)\nself.net = nn.Sequential(*xs)",
            "xs = []\nxs = self.same(xs)\nself.net = nn.Sequential(*xs)",
        ]:
            more = """
                def add(self, xs):
                    self.n = 3
                    xs.append(nn.Linear(3, 3))

                def same(self, xs):
                    self.n = 3
                    return xs
                """
            with self.subTest(init):
                self.rejects(self.module("c: Type[A]", init, ret="b i", more=more), "in M.__init__")

    def test_loops(self):
        for init, ret, message in [
            # each iteration doubles it: unrolled, since the range is known
            (
                "n = i\nxs = []\nfor _ in range(3):\n    xs.append(nn.Linear(n, 2 * n))\n"
                "    n = 2 * n\nself.net = nn.Sequential(*xs)",
                "b 8*i",
                None,
            ),
            (
                "n = i\nxs = []\nfor _ in range(o):\n    xs.append(nn.Linear(n, 2 * n))\n"
                "    n = 2 * n\nself.net = nn.Sequential(*xs)",
                "b 8*i",
                "what this makes depends on `o`",
            ),
            (
                "xs = []\nfor n in [i, 3, 5]:\n    xs.append(nn.Linear(n, n))\n"
                "self.net = nn.Sequential(*xs[:1])",
                "b i",
                None,
            ),
            (
                "xs = []\nfor a, b in [(i, 3), (3, 5)]:\n    xs.append(nn.Linear(a, b))\n"
                "self.net = nn.Sequential(*xs)",
                "b 5",
                None,
            ),
            (
                "n = 4\nxs = [nn.Linear(i, n)]\nfor _ in range(o):\n"
                "    xs += [nn.ReLU(), nn.Linear(n, n)]\nself.net = nn.Sequential(*xs)",
                "b 4",
                None,
            ),
        ]:
            with self.subTest(init):
                src = self.module("c: Type[A]", init, ret=ret)
                if message is None:
                    self.assertEqual(report(src).errors, [])
                else:
                    self.rejects(src, message)

    def test_exact_quotients(self):
        """p * (n / 64.0) is a quotient of ints, if 64 is a power of 2."""
        for width, message in [
            ("int(p * (128 / 64.0))", None),
            ("int((128 / 64) * p)", None),
            ("int(p * (128 / 48.0))", "in f"),
            ("int(p * (96 / 64.0)) + 1", "in f"),
            ("int(p * 0.5 * (256 / 64.0))", "in f"),
        ]:
            src = f"""
            def f(p: int) -> Float[Tensor, "2*p"]:
                return torch.zeros({width})
            """
            with self.subTest(width):
                if message is None:
                    self.assertEqual(report(src).errors, [])
                else:
                    self.rejects(src, message)

    def test_an_int_that_decides(self):
        init = "if i > 3:\n    i = 3\nself.net = c(i, o)"
        # x has the i that's given, not what it's reassigned
        self.rejects(self.module(self.CLASS, init), "expected i = 3 if 3 < i else i, got i")
        # one that decides which modules there are makes another class
        init = "self.net = nn.Sequential(c(i, 4), nn.Linear(4, o)) if e > 0 else c(i, o)"
        src = self.module("c: Type[A], e: int = 0", init)
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace("nn.Linear(4, o)", "nn.Linear(4, 4)"), "in M.forward[e>0]")

    def test_optional_ints(self):
        src = self.module("c: Type[A], h: Optional[int] = None", """
            if h is None:
                self.net = c(i, o)
            else:
                self.net = nn.Sequential(c(i, h), nn.Linear(h, o))
            """)  # fmt: skip
        self.assertEqual(report(src).errors, [])

    def test_wrong_program_is_not_ok(self):
        """A parameter annotated with the class isn't one of its choices."""
        src = f"""{self.module(self.CLASS, "self.net = c(i, o)", ret="b _")}
            def f(m: M, x: Float[Tensor, "b n"]) -> Float[Tensor, "b n"]:
                return m(x)
            """
        self.rejects(src, "in f")


class MoreStubs(Checks):
    """What agents used while editing the goal models (docs/37), and more like
    it. tests/fuzz_stubs.py compares the stubs with torch."""

    def test_strings(self):
        """A stub names the strings it's right for."""
        for call, message in [
            ('F.pad(x, (1, 2), mode="constant")', None),
            ("F.pad(x, (1, 2))", None),
            ('F.pad(x, (1, 2), mode="reflect")', "l = 1 < n"),
            ("F.pad(x, (1, 1))", "in f"),
            ("F.pad(x, (1, 2, 0, 0))", None),
            ("F.pad(x, (0, 0, 1, 2))", "in f"),
        ]:
            src = f"""
            def f(x: Float[Tensor, "b n"]) -> Float[Tensor, "b n+3"]:
                return {call}
            """
            with self.subTest(call):
                if message is None:
                    self.assertEqual(report(src).errors, [])
                else:
                    self.rejects(src, message)

    def test_reduction(self):
        src = """
            def f(x: Float[Tensor, "b n"], y: Float[Tensor, "b n"]) -> Float[Tensor, "b n"]:
                return F.mse_loss(x, y, reduction="none")
            """
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace('"none"', '"sum"'), "in f")

    def test_ceil_mode(self):
        """It gives a strided convolution's size for odd images too."""
        src = """
            class Down(nn.Module):
                def __init__(self, c: int):
                    super().__init__()
                    self.pool = nn.AvgPool2d(2, 2, ceil_mode=True)
                    self.conv = nn.Conv2d(c, c, 3, stride=2, padding=1)

                def forward(self, x: Float[Tensor, "b c h w"]) -> Float[Tensor, "b c _ _"]:
                    return self.pool(x) + self.conv(x)
            """
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace(", ceil_mode=True", ""), "in Down.forward")

    def test_device_parameter(self):
        src = """
            def f(n: int, device: torch.device, dtype: Optional[torch.dtype] = None) -> Float[Tensor, "n"]:
                return torch.zeros(n, device=device, dtype=dtype)

            def g(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                return x + f(x.size(0), x.device)
            """
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace("x.size(0), x.device", "x.size(0), 3"), "takes a `torch.device`")
        self.rejects(src.replace("f(x.size(0),", "f(x.size(0) + 1,"), "in g")

    def test_annotated_optional_local(self):
        src = """
            def f(x: Float[Tensor, "n"], y: Optional[Float[Tensor, "n"]] = None) -> Float[Tensor, "n"]:
                z: Optional[Float[Tensor, "n"]] = None if y is None else y * 2
                return x if z is None else x + z
            """
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace('"n"]] = None if', '"n+1"]] = None if'), "in f")


class Comprehensions(Checks):
    """Lists of arrays that a comprehension makes, which are checked as loops."""

    MODULE = """
        class Heads(nn.Module):
            def __init__(self, d: int, n: int, o: int):
                super().__init__()
                self.score = nn.Linear(d, n)
                self.fs = nn.ModuleList([nn.Linear(d, o) for _ in range(n)])

            def forward(self, x: Float[Tensor, "b s d"]) -> Float[Tensor, "b s o"]:
                y = torch.stack([f(x) for f in self.fs], dim=2)
                return (y * self.score(x).unsqueeze(-1)).sum(dim=2)
        """

    def test_module_list(self):
        self.assertEqual(report(self.MODULE).errors, [])
        # n is where the dims of a head's output are
        self.rejects(self.MODULE.replace("dim=2)\n", "dim=1)\n", 1), "in Heads.forward")
        self.rejects(self.MODULE.replace("[f(x) ", "[f(x.mT) "), "in Heads.forward", "f(x.mT)")

    def test_assigned(self):
        src = self.MODULE.replace(
            "y = torch.stack([f(x) for f in self.fs], dim=2)",
            "ys = [f(x) for f in self.fs]\n                y = torch.stack(ys, dim=2)",
        )
        self.assertEqual(report(src).errors, [])

    def test_range(self):
        src = """
            def f(x: Float[Tensor, "b t"], k: int) -> Float[Tensor, "b t {k}"]:
                assert 1 <= k and k <= x.size(1)
                h = 7
                y = torch.stack([F.pad(x[:, h:], (0, h)) for h in range(k)], dim=2)
                return y * h
            """
        self.accepts(src)
        self.rejects(src.replace("(0, h)", "(0, k)"), "must all have the same shape")
        self.rejects(src.replace("{k}", "{k+1}"), "in f")

    def test_its_variable_is_its_own(self):
        src = """
            def f(x: Float[Tensor, "b t"], y: Float[Tensor, "b t"]) -> Float[Tensor, "b t"]:
                z = torch.stack([y[i] for i in range(y.size(0))])
                return z + i
            """
        self.rejects(src, "`i` isn't a local variable")

    def test_of_ints_is_a_shape(self):
        self.accepts("""
            def f(x: Float[Tensor, "b t"]) -> Float[Tensor, "2*b 2*t"]:
                return torch.zeros([2 * d for d in x.shape])
            """)


class SeveralDims(Checks):
    """Reductions over a tuple of dims."""

    def test_shapes(self):
        for call, shape in [
            ("x.mean((2, 3))", "b c"),
            ("x.mean(dim=[-2, -1])", "b c"),
            ("x.sum((3, 1), keepdim=True)", "b 1 h 1"),
            ("torch.amax(x, dim=(0, 2))", "c w"),
            ("torch.mean(x, (-1, -3), True)", "b 1 h 1"),
            ("x.flip(dims=[1, 2])", "b c h w"),
            ("x.std((1,))", "b h w"),
        ]:
            src = f"""
                def f(x: Float[Tensor, "b c h w"]) -> Float[Tensor, "{shape}"]:
                    return {call}
                """
            with self.subTest(call):
                self.assertEqual(report(src).errors, [])
                self.rejects(src.replace(f'{shape}"]:', f'{shape} 1"]:'), "in f")

    def test_rejected(self):
        for call, message in [
            ("x.mean((1, 1))", "is over the same dim twice"),
            ("x.mean((3, -1), keepdim=True)", "counted both from the first and from the last"),
            ("x.mean((1, 4))", "in f"),
        ]:
            with self.subTest(call):
                self.rejects(
                    f"""
                    def f(x: Float[Tensor, "b c h w"]) -> Float[Tensor, "_ _"]:
                        return {call}
                    """,
                    message,
                )


class SeveralFields(Checks):
    CLASS = """
        class C(nn.Module):
            def __init__(self, a: int, b: int):
                super().__init__()
                self.a, self.b = VALUES
                self.proj = nn.Linear(self.a, self.b)

            def twice(self) -> int:
                return 2 * self.a

            def forward(self, x: Float[Tensor, "n {self.a}"]) -> Float[Tensor, "n {self.b}"]:
                return self.proj(x)
        """

    def test_assigned_together(self):
        needs = {"C.__init__": ["a >= 0", "b >= 0"]}
        self.accepts(self.CLASS.replace("VALUES", "a, b"), needs)
        self.rejects(
            self.CLASS.replace("VALUES", "a, b").replace("(self.a, self.b)", "(self.b, self.a)"),
            "in C.forward",
        )

    def test_a_value_that_reads_another(self):
        for values in ("a, self.a", "a, self.twice()", "a, len([self])", "(a, b)[::-1]"):
            with self.subTest(values):
                self.rejects(self.CLASS.replace("VALUES", values), "in C.__init__")


class Multiples(Checks):
    """64 divides 2 * n * w if it divides n * w, which the solver can't tell."""

    BLOCK = """
        class Block(nn.Module):
            def __init__(self, planes: int, base: int):
                super().__init__()
                self.conv = nn.Conv2d(planes, int(planes * (base / 64.0)), 1)

        class Net(nn.Module):
            def __init__(self, width: int, base: int):
                super().__init__()
                self.a = Block(width, base)
                self.b = Block(2 * width, base)
                self.c = Block(FACTOR, base)
        """
    NEEDS = {"Block.__init__": ["(planes * base) % 64 == 0", "planes >= 1", "base >= 1"]}
    SIGNS = ["width >= 1", "base >= 1"]

    def test_a_multiple_needs_nothing_more(self):
        self.accepts(
            self.BLOCK.replace("FACTOR", "8 * width"),
            {**self.NEEDS, "Net.__init__": ["(width * base) % 64 == 0", *self.SIGNS]},
        )

    def test_another_size_does(self):
        code = self.BLOCK.replace("FACTOR", "width + 1")
        needs = ["(width * base) % 64 == 0", *self.SIGNS, "((width + 1) * base) % 64 == 0"]
        self.accepts(code, {**self.NEEDS, "Net.__init__": needs})
        self.rejects(
            code
            + """
        def f() -> Net:
            return Net(2, 32)
        """,
            "((width + 1) * base) % 64 == 0",
        )


class Structure(Checks):
    """Modules made of lists of different modules, whose methods are unrolled
    (docs/42). See also tests/fuzz_unroll.py, which compares random ones with
    torch."""

    NET = """
        from typing import Tuple

        class Net(nn.Module):
            def __init__(self, d: int, mult: Tuple[int, ...], blocks: int = 1):
                super().__init__()
                self.levels = len(mult)
                self.blocks = blocks
                self.down = nn.ModuleList()
                last = d
                for i in range(self.levels):
                    level = nn.Module()
                    level.block = nn.ModuleList()
                    for j in range(blocks):
                        level.block.append(nn.Linear(last, d * mult[i]))
                        last = d * mult[i]
                    self.down.append(level)
                self.up = nn.ModuleList()
                for i in reversed(range(self.levels)):
                    level = nn.Module()
                    level.block = nn.ModuleList()
                    for j in range(blocks):
                        level.block.append(nn.Linear(last + d * mult[i], d * mult[i]))
                        last = d * mult[i]
                    self.up.insert(0, level)
                self.out = nn.Linear(last, d)

            def forward(self, x: Float[Tensor, "b d"], k: int = 0) -> Float[Tensor, "b d"]:
                FORWARD

        def small(d: int) -> Net:
            return Net(d, (1, 2))

        def large() -> Net:
            return Net(8, (1, 2, 2, 3), blocks=2)
        """
    FORWARD = """
                hs = [x]
                for i in range(self.levels):
                    for j in range(self.blocks):
                        hs.append(self.down[i].block[j](hs[-1]))
                h = hs[-1]
                for i in reversed(range(self.levels)):
                    for j in range(self.blocks):
                        h = self.up[i].block[j](torch.cat([h, hs.pop()], dim=1))
                return self.out(h)
"""

    def net(self, forward: str) -> str:
        body = textwrap.indent(textwrap.dedent(forward).strip("\n"), " " * 16).strip()
        return self.NET.replace("FORWARD", body)

    def test_skip_connections(self):
        src = self.net(self.FORWARD)
        self.assertEqual(report(src).errors, [])
        for old, new, message in [
            ("hs.pop()", "hs[0]", "blocks=1,mult=(1,2)].forward"),
            ("hs.pop()", "hs.pop(0)", "only the last item can be popped yet"),
            ("range(self.blocks):\n                        h =", "range(3):\n                        h =",
             "`self.up[i].block[j]` is out of range"),
            ("self.up.insert(0, level)", "self.up.append(level)", "(i=1, j=0)"),
            ("hs = [x]", "hs = []", "is out of range: `hs` has 0 items here"),
            ("return self.out(h)", "hs.pop()\n                hs.pop()\n                return self.out(h)",
             "`hs.pop()` fails"),
        ]:  # fmt: skip
            with self.subTest(new):
                self.assertIn(old, src)
                self.rejects(src.replace(old, new), message)

    def test_values_decide(self):
        """It's checked for the values that the file gives."""
        src = self.net(self.FORWARD)
        self.rejects(src[: src.index("        def small")], "what this makes depends on")
        self.rejects(
            src.replace("def small(d: int)", "def small(d: int, m: int)").replace(
                "(1, 2))", "(1, m))"
            ),
            "its value must be written out here",
        )

    def test_lists(self):
        """A list's item keeps its value, whatever happens to the list."""
        a, b = "self.down[0].block[0](x)", "self.down[1].block[0](self.down[0].block[0](x))"
        first = "return self.up[0].block[0](torch.cat([x, xs[0]], dim=1))"  # as wide as x
        for lines, message in [
            (f"xs = [{a}, {b}]", None),
            (f"xs = [{b}, {a}]", "in Net.forward"),
            (f"xs = [{b}, {a}]\nxs = [xs[1], xs[0]]", None),
            (f"xs = [{a}, {b}]\nxs = [xs[1], xs[0]]", "in Net.forward"),
            (f"xs = [{b}, {a}]\nxs = xs[::-1]", None),
            (f"xs = [{a}, {b}]\ny = xs.pop()\nxs.append(y)\nxs.pop()", None),
            # both branches leave as many items
            (f"xs = [{b}]\nif k > 2:\n    xs = [{a}]\nelse:\n    xs = [x]", None),
            (f"xs = [{a}]\nif k > 2:\n    xs = [{b}]", "in Net.forward"),
            (f"xs = [{b}]\nif k > 2:\n    xs = [{a}, x]", "isn't known here, after an `if`"),
            # it may not run
            (f"xs = [{b}]\nfor _ in range(k):\n    xs = [{a}]", "in Net.forward"),
            (f"xs = [{b}]\nys = xs\nxs.append({a})\nxs = ys", "a second name"),
            (f"xs = [{a}]\nfor y in xs:\n    xs.append(y)", "this loop changes `xs`"),
            (f"xs = [y for y in [{a}, {b}]]", None),
        ]:
            src = self.net(f"{lines}\n{first}").replace(
                "def large() -> Net:\n            return Net(8, (1, 2, 2, 3), blocks=2)", ""
            ).replace("last + d * mult[i]", "2 * d if i == 0 else last")  # fmt: skip
            src = src.replace(
                "nn.Linear(2 * d if i == 0 else last, d * mult[i])", "nn.Linear(2 * d, d)"
            )
            with self.subTest(lines):
                if message is None:
                    self.assertEqual(report(src).errors, [])
                else:
                    self.rejects(src, message)

    def test_different_modules(self):
        src = """
        class M(nn.Module):
            def __init__(self, c: int):
                super().__init__()
                self.lateral = nn.ModuleList([nn.Linear(c * e, 7) for e in (1, 2, 4)])
                self.last = nn.ModuleList([nn.Linear(7, 3), nn.ReLU()])

            def forward(self, x: Float[Tensor, "b 2*c"]) -> Float[Tensor, "b 3"]:
                x = self.lateral[1](x)
                for f in self.last:
                    x = f(x)
                return x
        """
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace("lateral[1]", "lateral[2]"), "in M.forward")
        self.rejects(src.replace("lateral[1]", "lateral[3]"), "is out of range")

    def test_pairs_and_slices(self):
        """enumerate, zip and slices of what the caller gives."""
        src = """
        from typing import Tuple

        class M(nn.Module):
            def __init__(self, dims: Tuple[int, ...]):
                super().__init__()
                self.net = nn.ModuleList()
                for i, (a, b) in enumerate(list(zip(dims[:-1], dims[1:]))):
                    self.net.append(nn.Linear(a, b))

            def forward(self, x: Float[Tensor, "b 3"]) -> Float[Tensor, "b 7"]:
                for f in self.net:
                    x = f(x)
                return x

        def make() -> M:
            return M((3, 5, 7))
        """
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace("dims[1:]", "dims[:-1]"), "in M.forward")
        self.rejects(src.replace("(3, 5, 7)", "(3, 7, 5)"), "in M.forward")

    def test_optional_sizes(self):
        """{self.o} is one size in each class."""
        src = """
        class M(nn.Module):
            def __init__(self, i: int, o: Optional[int] = None, twice: bool = False):
                super().__init__()
                o = i if o is None else o
                self.o = 2 * o if twice else o
                self.net = nn.Linear(i, self.o)

            def forward(self, x: Float[Tensor, "b i"]) -> Float[Tensor, "b {self.o}"]:
                return self.net(x)

        class N(nn.Module):
            def __init__(self):
                super().__init__()
                self.one = M(3)
                self.two = M(3, 5, twice=True)

            def forward(self, x: Float[Tensor, "b 3"]) -> Float[Tensor, "b 10"]:
                return self.two(self.one(x))
        """
        src = "from typing import Optional\n" + textwrap.dedent(src)
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace("b 10", "b 5"), "in N.forward")

    def test_asserted_not_none(self):
        src = """
        from typing import Optional

        def f(x: Float[Tensor, "b"], t: Optional[Float[Tensor, "b"]] = None) -> Float[Tensor, "b"]:
            assert t is not None
            return x + t

        def g(x: Float[Tensor, "b"]) -> Float[Tensor, "b"]:
            return f(x, x)
        """
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace("f(x, x)", "f(x)"), "`t` is None here, and `f` always raises then")
        # it's needed for what comes before the assert too
        early = src.replace("assert t is not None", "x = x + t\n            assert t is not None")
        self.assertEqual(report(early).errors, [])

    def test_whole_floats(self):
        for scale, message in [("2.0", None), ("2", None), ("2.5", "must be a whole number")]:
            src = f"""
            def f(x: Float[Tensor, "b c h w"]) -> Float[Tensor, "b c 2*h 2*w"]:
                return F.interpolate(x, scale_factor={scale}, mode="nearest")
            """
            with self.subTest(scale):
                if message is None:
                    self.assertEqual(report(src).errors, [])
                else:
                    self.rejects(src, message)

    def test_inferred_facts_agree(self):
        """After an assert that e is 0, e >= 1 isn't inferred to prove what
        needs c >= 1."""
        src = """
        def f(x: Float[Tensor, "b c h w"], e: int) -> Float[Tensor, "b h w"]:
            assert e == 0
            return x.amax(1)

        def g(x: Float[Tensor, "b c h w"]) -> Float[Tensor, "b h w"]:
            assert x.shape[1] >= 1
            return f(x, 0)
        """
        self.assertEqual(report(src).errors, [])


class OptionalLayers(Checks):
    """Layers that are only made when a setting is on (docs/39). See also
    tests/fuzz_cases.py, which compares random ones with torch."""

    SRC = """
        class M(nn.Module):
            def __init__(self, d: int, e: int = 0):
                super().__init__()
                self.e = e
                self.up = nn.Linear(d, e) if MADE else None
                self.down = nn.Linear(e, d) if MADE else None

            def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                if USED:
                    x = self.down(self.up(x))
                return x
        """

    def written(self, made: str, used: str) -> str:
        return self.SRC.replace("MADE", made).replace("USED", used)

    def test_conditions(self):
        """The ways to write a condition agree."""
        for made, used in [
            ("e != 0", "self.e != 0"),
            ("e != 0", "self.e"),
            ("e", "not self.e == 0"),
            ("e > 0", "self.e >= 1"),
            ("0 < e", "self.e > 0"),
            ("e > 0", "self.up is not None"),
            ("e > 0", "self.e > 0 and self.up is not None"),
            ("e != d", "self.up is not None"),
            # stronger than what's needed
            ("e > 0", "self.e > 3"),
            ("e != 0", "self.e % 2 == 1"),
        ]:
            with self.subTest(made=made, used=used):
                self.assertEqual(report(self.written(made, used)).errors, [])

    def test_wrong_conditions(self):
        for made, used, message in [
            ("e != 0", "True", "in M.forward[e=0]"),
            ("e > 1", "self.e > 0", "in M.forward[e<=1]"),
            ("e > 1", "self.e != 0", "in M.forward[e<=1]"),
            ("e != 0", "self.e == 0", "is None here, so it can't be called"),
            # -1 is odd
            ("e > 0", "self.e % 2 == 1", "in M.forward[e<=0]"),
        ]:
            with self.subTest(made=made, used=used):
                self.rejects(self.written(made, used), message)

    def test_shapes_in_a_case(self):
        src = self.written("e != 0", "self.e != 0")
        self.rejects(src.replace("nn.Linear(e, d)", "nn.Linear(d, d)"), "in M.forward[e!=0]")

    def test_assert_rules_out_a_case(self):
        src = self.written("e != 0", "True")
        made = src.replace("if True:", "assert ASSERTED\n                if True:")
        for asserted, ok in [
            ("self.up is not None", True),
            ("self.e > 2", True),
            ("self.e % 2 == 1", True),
            ("self.e >= 0", False),
        ]:
            with self.subTest(asserted):
                r = report(made.replace("ASSERTED", asserted))
                self.assertEqual(not r.errors, ok, r.errors)

    def test_named_test(self):
        src = """
            class M(nn.Module):
                def __init__(self, d: int, e: int = 0, on: bool = False):
                    super().__init__()
                    self.has_up = on and e != 0
                    if self.has_up:
                        self.up = nn.Linear(d, e)
                        self.down = nn.Linear(e, d)

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    return self.down(self.up(x)) if self.has_up else x
            """
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace("x)) if self.has_up else x", "x))"), "isn't assigned in this case")

    def test_config(self):
        src = """
            @dataclass
            class Config:
                d: int = 4
                gated: bool = False

            class M(nn.Module):
                def __init__(self, c: Config):
                    super().__init__()
                    self.c = c
                    self.gate = nn.Linear(c.d, c.d) if c.gated else None

                def forward(self, x: Float[Tensor, "b {self.c.d}"]) -> Float[Tensor, "b {self.c.d}"]:
                    return self.gate(x) if self.c.gated else x
            """
        self.assertEqual(report(src).errors, [])
        self.rejects(src.replace("if self.c.gated", "if not self.c.gated"), "is None here")


class CallsThatFail(Checks):
    """What a function asserts whenever it returns is known of a call, which is an
    error if it can't be so."""

    ALWAYS = "this call always fails: it asserts "

    def calls(self, body: str, call: str, n: str = "n: int") -> str:
        """f, with this body, and a call of it."""
        body = textwrap.indent(textwrap.dedent(body).strip(), "    ")
        return (
            f"def f(x: Float[Tensor, 'b h'], {n}) -> Float[Tensor, 'b h']:\n{body}\n    return x\n\n"
            f"def g(x: Float[Tensor, 'b 12']) -> Float[Tensor, 'b 12']:\n    return {call}\n"
        )

    def test_a_multiple(self):
        body = "b, h = x.shape\nassert n > 0 and h % n == 0, 'whole windows'"
        self.accepts(self.calls(body, "f(x, 4)"))
        self.rejects(self.calls(body, "f(x, 5)"), "in g, `return f(x, 5)`", self.ALWAYS)
        self.rejects(self.calls(body, "f(x, 0)"), self.ALWAYS + "n = 0 > 0")

    def test_what_a_local_is(self):
        for body in (
            "assert x.shape[1] == n",
            "assert x.size(-1) == n",
            "h = x.shape[1]\nassert n == h",
            "b, h = x.size()\nk = h // 2\nassert k * 2 == n",
            "n = n + 1\nassert n == 13",
        ):
            with self.subTest(body):
                self.accepts(self.calls(body, "f(x, 12)"))
                self.rejects(self.calls(body, "f(x, 13)"), self.ALWAYS)

    def test_an_assert_that_may_not_run(self):
        for body in (
            "if n == 13:\n    return x\nassert n == 12",
            "for _ in range(n - 13):\n    assert n == 12",
            "if n < 13:\n    assert n == 12",
        ):
            with self.subTest(body):
                self.accepts(self.calls(body, "f(x, 13)"))

    def test_a_name_that_changes(self):
        self.accepts(self.calls("n = n - 1\nassert n == 12", "f(x, 13)"))
        self.accepts("""
            def f(x: Float[Tensor, "b h"]) -> Float[Tensor, "h b"]:
                x = x.transpose(0, 1)
                assert x.shape[0] == 3
                return x

            def g(x: Float[Tensor, "5 3"]) -> Float[Tensor, "3 5"]:
                return f(x)
        """)

    def test_a_flag(self):
        body = "if big:\n    assert n == 4"
        self.accepts(self.calls(body, "f(x, 3, False)", "n: int, big: bool"))
        body = "assert n == 4\nif big:\n    x = x + 1"
        self.rejects(self.calls(body, "f(x, 3, False)", "n: int, big: bool"), self.ALWAYS + "n = 3")

    MODULES = """
        class A(nn.Module):
            def __init__(self, size: Tuple[int, int], d: int):
                super().__init__()
                self.size = size
                self.f = nn.Linear(d, d)

            def forward(self, x: Float[Tensor, "b n d"]) -> Float[Tensor, "b n d"]:
                h, w = self.size
                b, n, d = x.shape
                assert n == h * w, "wrong size"
                return self.f(x)

        class B(nn.Module):
            def __init__(self, d: int):
                super().__init__()
                self.a = A((3, 4), d)

            def forward(self, x: Float[Tensor, "b 12 d"]) -> Float[Tensor, "b 12 d"]:
                return self.a(x)
    """

    def test_a_method(self):
        requires = {"A.__init__": ["d >= 0"], "B.__init__": ["d >= 0"]}
        self.accepts(self.MODULES, requires)
        self.rejects(self.MODULES.replace("b 12 d", "b 13 d"), "in B.forward", self.ALWAYS)

    def test_a_case_that_nothing_makes(self):
        src = """
            class Half(nn.Module):
                def __init__(self, n: int):
                    super().__init__()
                    self.n = n

                def forward(self, x: Float[Tensor, "b h"]) -> Float[Tensor, "b h//2"]:
                    b, h = x.shape
                    assert h % 2 == 0
                    return x[:, : h // 2]

            class Stage(nn.Module):
                def __init__(self, sizes: Tuple[int, ...], half: bool):
                    super().__init__()
                    self.n = sizes[0]
                    self.layers = nn.ModuleList()
                    for i in range(len(sizes)):
                        self.layers.append(nn.Linear(sizes[i], sizes[i]))
                    self.half = Half(sizes[0]) if half else nn.Identity()
                    self.out = sizes[0] // 2 if half else sizes[0]

                def forward(self, x: Float[Tensor, "b {self.n}"]) -> Float[Tensor, "b {self.out}"]:
                    for f in self.layers:
                        x = f(x)
                    return self.half(x)

            def make() -> Stage:
                return Stage((7, 7), False)
        """
        r = report(src)
        self.assertEqual(r.errors, [])
        self.assertIn("can't run", "\n".join(r.notes))
        self.rejects(src.replace("(7, 7), False", "(7, 7), True"), "h % 2 == 0")
        # another error is one, even there
        self.rejects(src.replace("Half(sizes[0])", "nn.Linear(9, 3)"), "nn.Linear.forward")

    CALLEE = "this call always fails: what it calls asserts "
    ASSERTS = """
        def f(x: Float[Tensor, "b h"], n: int) -> Float[Tensor, "b h"]:
            b, h = x.shape
            assert n > 0 and h % n == 0
            return x

        def g(x: Float[Tensor, "b h"], n: int, go: bool) -> Float[Tensor, "b h"]:
            BODY

        def h(x: Float[Tensor, "b 12"]) -> Float[Tensor, "b 12"]:
            return g(x, N, True)
    """

    def through(self, body: str, n: int) -> str:
        body = textwrap.indent(textwrap.dedent(body).strip(), " " * 12).strip()
        return self.ASSERTS.replace("BODY", body).replace("N,", f"{n},")

    def test_through_a_call(self):
        for body in (
            "return f(x, n)",
            "y = x + 1\nreturn f(y, n) * 2",
            "if go:\n    return f(x, n)\nreturn f(x + 1, n)",
            "if n > 2:\n    return f(x, n)\nreturn f(x + 1, n)",
            "x = f(x, n)\nfor _ in range(n):\n    x = x + 1\nreturn x",
            "return f(x, 2 * n)",
        ):
            with self.subTest(body):
                self.accepts(self.through(body, 3))
                self.rejects(self.through(body, 5), "in h, `return g(x, 5, True)`", self.CALLEE)

    def test_a_call_that_may_not_run(self):
        for body in (
            "if go:\n    x = f(x, n)\nreturn x",
            "if n == 5:\n    return x\nreturn f(x, n)",
            "for _ in range(n - 5):\n    x = f(x, n)\nreturn x",
            "return f(x, n) if n < 5 else x",
        ):
            with self.subTest(body):
                self.accepts(self.through(body, 5))

    def test_what_a_call_asserts_is_known(self):
        self.accepts("""
            def f(x: Float[Tensor, "b h"], n: int) -> Float[Tensor, "b h"]:
                b, h = x.shape
                assert n > 0 and h % n == 0
                return x

            def g(x: Float[Tensor, "b h"], n: int) -> Float[Tensor, "b h"]:
                return f(x, n) * 2

            def h(x: Float[Tensor, "b h"], n: int) -> Float[Tensor, "b h"]:
                x = g(x, n)
                b, h = x.shape
                return x.view(b, h // n, n).view(b, h)
        """)

    def test_recursion(self):
        src = """
            def f(x: Float[Tensor, "b h"], n: int, go: bool) -> Float[Tensor, "b h"]:
                assert n != 5 and n < 9
                return f(x, STEP, go) if go else x

            def g(x: Float[Tensor, "b h"], n: int) -> Float[Tensor, "b h"]:
                return f(x, n, True)

            def h(x: Float[Tensor, "b h"]) -> Float[Tensor, "b h"]:
                return g(x, N)
        """
        for step in ("n", "2 * n", "n + 1"):
            with self.subTest(step):
                self.accepts(src.replace("STEP", step).replace("N)", "4)"))
                self.rejects(src.replace("STEP", step).replace("N)", "9)"), self.CALLEE)

    def test_through_a_module(self):
        src = (
            self.MODULES
            + """
        class C(nn.Module):
            def __init__(self, d: int):
                super().__init__()
                self.b = Middle(d)

            def forward(self, x: Float[Tensor, "b 13 d"]) -> Float[Tensor, "b 13 d"]:
                return self.b(x)

        class Middle(nn.Module):
            def __init__(self, d: int):
                super().__init__()
                self.a = A((3, 4), d)

            def forward(self, x: Float[Tensor, "b n d"]) -> Float[Tensor, "b n d"]:
                return self.a(x)
        """
        )
        self.rejects(src, "in C.forward", self.CALLEE + "n = 13 = 12")

    def test_through_constructors(self):
        src = """
            class Heads(nn.Module):
                def __init__(self, d: int, k: int):
                    super().__init__()
                    assert k > 0 and d % k == 0
                    self.f = nn.Linear(d, d)

            class Block(nn.Module):
                def __init__(self, d: int, k: int):
                    super().__init__()
                    self.a = Heads(d, k)

            def make() -> Block:
                return Block(64, 7)
        """
        self.rejects(src, "in make", "this call always fails", "d % k == 0")
        self.assertEqual(report(src.replace("7)", "8)")).errors, [])


class Padding(Checks):
    """A size that's padded to a multiple of an int, and branches that agree on one."""

    def padded(self, pad: str, size: str = "((t+n-1)//n)*n", given: str = "n > 0") -> str:
        return f"""
            def f(x: Float[Tensor, "b t"], n: int) -> Float[Tensor, "b {size}"]:
                t = x.size(1)
                assert {given}
                return F.pad(x, (0, {pad}))
        """

    def test_ways_to_write_it(self):
        for pad in (
            "(n - t % n) % n",
            "-t % n",
            "-(-t // n) * n - t",
            "(t + n - 1) // n * n - t",
            "((t - 1) // n + 1) * n - t",
        ):
            with self.subTest(pad):
                self.accepts(self.padded(pad))

    def test_what_is_not_it(self):
        for pad in ("n - t % n", "(t // n + 1) * n - t"):
            with self.subTest(pad):
                self.rejects(self.padded(pad), "in f")
        for pad in ("t % n", "(-t // n) * n + t"):
            with self.subTest(pad):
                # it is if n divides t, which could be inferred
                self.rejects(self.padded(pad, given="n > 0 and t % n > 0"), "in f")
        self.accepts(self.padded("-t % n", given="n < 9"), {"f": ["n >= 1"]})

    BRANCH = """
        def f(x: Float[Tensor, "b t"], n: int) -> Float[Tensor, "b t+n"]:
            assert GIVEN
            if TEST:
                x = F.pad(x, (0, n))
            return x
    """

    def branch(self, test: str, given: str = "n >= 0") -> str:
        return self.BRANCH.replace("TEST", test).replace("GIVEN", given)

    def test_a_branch_that_need_not_run(self):
        for test in ("n > 0", "n", "n != 0", "n >= 1", "not n == 0"):
            with self.subTest(test):
                self.accepts(self.branch(test))

    def test_a_branch_that_must(self):
        for test in ("n > 1", "n > 5", "not n", "x.sum() > 0"):
            with self.subTest(test):
                self.rejects(self.branch(test), "in f")
        self.rejects(self.branch("n > 0", "n >= -1"), "in f")
        # it always runs, if n is even
        self.accepts(self.branch("n % 2 == 0"), {"f": ["n % 2 == 0"]})

    def test_an_int_is_true_unless_it_is_0(self):
        src = """
            def f(n: int) -> Float[Tensor, "m"]:
                assert n >= 0
                if TEST:
                    return torch.zeros(n - 1)
                return torch.zeros(1)
        """
        self.accepts(src.replace("TEST", "n"))
        self.rejects(src.replace("TEST", "not n"), "in f", "n - 1")

    def test_two_slices_in_a_statement(self):
        src = """
            def f(
                x: Float[Tensor, "h w d"], rows: Float[Tensor, "side d"], cols: Float[Tensor, "side d"]
            ) -> Float[Tensor, "h w d"]:
                h, w, d = x.shape
                return x + rows[:h, None] + cols[None, :w]
        """
        self.accepts(src, {"f": ["h <= side", "w <= side"]})
        self.rejects(src.replace("cols[None, :w]", "cols[None, :h]"), "in f")


class Windows(Checks):
    """What Swin Transformer needs: sizes as (height, width), and what depends on them."""

    PAIR = """
        class A(nn.Module):
            def __init__(self, size: Tuple[int, int]):
                super().__init__()
                self.size = size
                self.h, self.w = size

            def forward(self, x: Float[Tensor, "b {self.size[0]} {self.w}"]) -> Float[Tensor, "b {self.h*self.w}"]:
                return x.view(x.shape[0], -1)

        class B(nn.Module):
            def __init__(self, n: int):
                super().__init__()
                self.a = A((n, 2 * n))

            def forward(self, x: Float[Tensor, "b n 2*n"]) -> Float[Tensor, "b 2*n*n"]:
                return self.a(x)
    """

    def test_a_pair_of_ints(self):
        self.accepts(self.PAIR, {"A.forward": ["b >= 1"], "B.forward": ["b >= 1"]})
        self.rejects(
            self.PAIR.replace('"b n 2*n"', '"b 2*n n"'),
            "in B.forward",
            "expected size[0] = n, got 2 * n",
        )

    def test_a_class_with_a_default(self):
        src = """
            class A(nn.Module):
                def __init__(self, d: int, norm: Type[nn.Module] = nn.LayerNorm):
                    super().__init__()
                    self.norm = norm(d)

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    return self.norm(x)

            class B(nn.Module):
                def __init__(self, d: int):
                    super().__init__()
                    self.a, self.b = A(d), A(d, norm=nn.LayerNorm)

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    return self.a(self.b(x))
        """
        inferred = {"A[norm=nn.LayerNorm].__init__": ["d >= 0"], "B.__init__": ["d >= 0"]}
        self.accepts(src, inferred)
        self.rejects(src.replace("= A(d),", "= A(d + 1),"), "in B.forward", "expected d = d + 1")

    def test_a_layer_that_depends_on_a_float(self):
        src = """
            class Drop(nn.Module):
                def __init__(self, p: float = 0.0):
                    super().__init__()
                    self.p = p

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    return x * (1 - self.p)

            class A(nn.Module):
                def __init__(self, d: int, p: float = 0.0):
                    super().__init__()
                    self.drop = Drop(p) if p > 0.0 else nn.Identity()
                    self.f = nn.Linear(d, d)

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    return self.drop(self.f(x))

            def make(d: int) -> A:
                return A(d, 0.1)
        """
        self.accepts(src, {"A.__init__": ["d >= 0"], "make": ["d >= 0"]})
        self.rejects(src.replace("nn.Identity()", "nn.Linear(d, 3)"), "in A.forward")

    def test_a_float_that_may_be_none(self):
        src = """
            class A(nn.Module):
                def __init__(self, d: int, scale: Optional[float] = None):
                    super().__init__()
                    self.scale = scale or d**-0.5

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    return x * self.scale
        """
        self.accepts(src)
        self.rejects(
            """
            def f(n: int) -> Float[Tensor, "k"]:
                return torch.zeros(n**0.5)
            """,
            "expected an int in a shape",
        )

    def test_a_convolution_whose_stride_is_its_size(self):
        # what's left of h once p is taken off has one p fewer in it
        src = """
            def f(x: Float[Tensor, "b h"], p: int) -> Float[Tensor, "b h//p"]:
                assert p >= 1 and x.shape[1] >= p
                b, h = x.shape
                return torch.zeros(b, (h - p) // p + 1)
        """
        self.accepts(src)
        self.rejects(src.replace("(h - p)", "(h - p + 1)"), "expected h // p")

    def test_a_size_left_out_of_a_product_of_halves(self):
        src = """
            def f(x: Float[Tensor, "b l c"], h: int, w: int) -> Float[Tensor, "b l//4 4*c"]:
                b, l, c = x.shape
                assert l == h * w and h >= 0 and w >= 0 and c >= 1 and b >= 1
                assert h % 2 == 0 and w % 2 == 0
                x = x.view(b, h, w, c)
                x0, x1 = x[:, 0::2, 0::2, :], x[:, 1::2, 0::2, :]
                x2, x3 = x[:, 0::2, 1::2, :], x[:, 1::2, 1::2, :]
                return torch.cat([x0, x1, x2, x3], -1).view(b, -1, 4 * c)
        """
        self.accepts(src)
        self.rejects(src.replace("x[:, 1::2, 0::2, :]", "x[:, 1::2, :, :]"), "torch.cat")
        self.rejects(src.replace("b l//4 4*c", "b l//2 4*c"), "expected l // 2")

    def test_roll(self):
        src = """
            def f(x: Float[Tensor, "b h w"], s: int) -> Float[Tensor, "b h w"]:
                return torch.roll(x, shifts=(-s, s), dims=(1, 2))
        """
        self.accepts(src)
        self.rejects(src.replace("(1, 2)", "(1, 3)"), "Precondition not provable: dims = 3")

    def test_meshgrid(self):
        src = """
            def f(h: int, w: int) -> Float[Tensor, "2 h w"]:
                assert h >= 0 and w >= 0
                a, b = torch.arange(h), torch.arange(w)
                return torch.stack(torch.meshgrid([a, b], indexing="ij")) * 1.0
        """
        self.accepts(src)
        self.rejects(src.replace('"ij"', '"xy"'), "expected h, got w")

    def test_whether_a_sequence_is_a_list(self):
        src = """
            class Net(nn.Module):
                def __init__(self, dims: Tuple[int, ...]):
                    super().__init__()
                    self.n = dims[0]
                    self.f = nn.Linear(3, 3) if isinstance(dims, KIND) else nn.Linear(3, 4)

                def forward(self, x: Float[Tensor, "b 3"]) -> Float[Tensor, "b 3"]:
                    return self.f(x)

            def make() -> Net:
                return Net((1, 2))
        """
        self.accepts(src.replace("KIND", "(list, tuple)"))
        self.rejects(src.replace("KIND", "int"), "in Net.forward", "expected 3, got 4")
        # it isn't one
        self.rejects(src.replace("KIND", "list"), "whether `dims` is a list or a tuple isn't known")
        # a class for each, though the ints are the same
        both = (
            src.replace("KIND", "list").replace("Tuple[int, ...]", "list[int]")
            + """
            def other() -> Net:
                return Net([1, 2])
        """
        )
        self.accepts(both.replace("(1, 2)", "[1, 2]"))
        self.rejects(both, "isn't known")

    def test_a_wrong_constructor_call_gives_one_error(self):
        r = report("""
            class Net(nn.Module):
                def __init__(self, dims: Tuple[int, ...]):
                    super().__init__()
                    self.f = nn.Linear(dims[0], dims[2])

                def forward(self, x: Float[Tensor, "b {self.f.in_features}"]) -> Float[Tensor, "b {self.f.out_features}"]:
                    return self.f(x)

            def right() -> Net:
                return Net((3, 4, 5))

            def small() -> Net:
                return Net((3, 4))
        """)
        self.assertEqual(len(r.errors), 1, r.errors)
        self.assertIn("in small: `dims` needs at least 3 items, and has 2", r.errors[0])


class Unsound(Checks):
    """Wrong code that once checked, found by working out the theory."""

    def test_loops(self):
        for src, message in [
            # what's true if the loop runs isn't of x before it
            (
                """
                def f(n: int, x: Float[Tensor, "n"]) -> Float[Tensor, "n+1"]:
                    assert n >= 0 and n <= 1
                    for i in range(n):
                        x = torch.cat((x, torch.zeros(1)), dim=0)
                    return x
                """,
                "expected n + 1",
            ),
            # the loop may not reach the break
            (
                """
                class M(nn.Module):
                    def __init__(self, d: int, k: int):
                        super().__init__()
                        self.ls = nn.ModuleList([nn.Linear(d, d) for _ in range(k)])

                    def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "d"]:
                        n = x.size(0)
                        for l in self.ls:
                            x = torch.cat((x, torch.zeros(1, x.size(1))), dim=0)
                            break
                        return x[n]
                """,
                "index n may be out of range",
            ),
            # the first iteration may end in a continue
            (
                """
                def f(n: int, p: int) -> Float[Tensor, "7"]:
                    assert n >= 1
                    x = torch.zeros(5)
                    for i in range(n):
                        if i == 0:
                            if p > 0:
                                x = torch.zeros(9)
                                continue
                        x = torch.zeros(7)
                    return x
                """,
                "`x` must keep its shape in the loop",
            ),
        ]:
            with self.subTest(message):
                self.rejects(src, message)

    def test_an_unknown_int_of_different_arguments(self):
        """half's two calls run the same int(...), on different numbers."""
        module = """
            def half(n: int, k: int) -> nn.Linear:
                return nn.Linear(k, int(n * 0.5))

            class M(nn.Module):
                def __init__(self, a: int, b: int, k: int):
                    super().__init__()
                    self.a = half(a, k)
                    self.b = half({}, k)

                def forward(self, x: Float[Tensor, "t k"]) -> Float[Tensor, "t m"]:
                    return self.a(x) + self.b(x)
            """
        self.rejects(module.format("b"), "in M.forward")
        self.assertEqual(report(module.format("a")).errors, [])

    def test_a_loop_that_shrinks_an_array_once(self):
        """The guess, one less each time, goes negative: that once made
        everything after the loop check."""
        loop = """
                y = torch.zeros(1)
                for i in range(2):
                    y = torch.zeros(0)
            """
        for params, result, ret in [
            ('x: Float[Tensor, "a b"], w: Float[Tensor, "c d"]', "x @ w", "a d"),
            ("n: int", "y", "5"),
        ]:
            with self.subTest(result):
                self.rejects(
                    f"""
            def f({params}) -> Float[Tensor, "{ret}"]:{loop}
                return {result}
            """,
                    "in f",
                )
        self.accepts(f"""
            def f(n: int) -> Float[Tensor, "0"]:{loop}
                return y
            """)

    def test_a_guessed_size_may_not_exist(self):
        """What a loop would leave after some iteration isn't known to be a
        size if that iteration may not run, or not end."""
        for body, inferred in [
            # there may be no iteration, and then a may be 0
            (
                """
                    y = x
                    for i in range(n):
                        if i == 0:
                            assert a >= 1
                            y = torch.zeros(a - 1)
                    return torch.zeros(a - 1)
                """,
                ["a >= 1"],
            ),
            # the first iteration always breaks
            (
                """
                    for i in range(a):
                        x = torch.cat((x, torch.zeros(1)))
                        if i == 0:
                            x = torch.cat((x, torch.zeros(1)))
                            break
                    return torch.zeros(a - 1)
                """,
                ["a >= 1"],
            ),
        ]:
            with self.subTest(body):
                head = 'def f(x: Float[Tensor, "a"], a: int, n: int) -> Float[Tensor, "a-1"]:\n'
                body = textwrap.indent(textwrap.dedent(body), "    ")
                self.accepts(head + body, {"f": inferred})
        # x[1:] of an empty array is empty: it isn't one shorter
        for result, declared in [("x", "a-n"), ("torch.zeros(a - n)", "k")]:
            with self.subTest(result):
                self.rejects(
                    f"""
                    def f(x: Float[Tensor, "a"], a: int, n: int) -> Float[Tensor, "{declared}"]:
                        assert a >= 1 and n >= 0
                        for i in range(n):
                            x = x[1:]
                        return {result}
                    """,
                    "`x` must keep its shape in the loop",
                )

    def test_a_break_where_more_is_known(self):
        """What's known where a loop is left, like that *S is empty, doesn't
        change which dims are compared."""
        src = """
            def f(x: Float[Tensor, "*S a"], n: int) -> Float[Tensor, "*S a"]:
                for i in range(n):
                    if x.ndim == RANK:
                        x = VALUE
                        break
                return x
            """
        for rank, other in [
            ("1", "torch.zeros(x.size(-1) + 1)"),
            ("2", "torch.zeros(x.size(0) + 1, x.size(1))"),
        ]:
            with self.subTest(rank):
                at = src.replace("RANK", rank)
                self.accepts(at.replace("VALUE", "torch.relu(x)"))
                self.rejects(at.replace("VALUE", other))
        # and a break that can't be reached isn't a way out
        self.accepts("""
            def f(x: Float[Tensor, "a"]) -> Float[Tensor, "a"]:
                for i in range(1):
                    x = torch.relu(x)
                    assert i == 1
                    break
                return x
        """)

    def test_unknown_ints(self):
        """An int that's only known to be one may be negative: it's assumed
        not to be, and that's reported."""
        r = report("""
            def g(n: int) -> int:
                return n - 5

            def f(n: int) -> Float[Tensor, "k"]:
                return torch.zeros(g(n))
        """)
        # what g returns is known
        self.assertIn("shape entry n - 5 may be negative", "\n".join(r.errors))

        r = report("""
            def g(n: int) -> int:
                for _ in range(n):
                    n = n - 5
                return n

            def f(n: int) -> Float[Tensor, "k"]:
                return torch.zeros(g(n))
        """)
        self.assertEqual(r.errors, [])
        self.assertIn("f assumes g(n) >= 0, which the checker can't know", "\n".join(r.notes))

        r = report("""
            def f(n: int) -> Float[Tensor, "k"]:
                k = 3
                for i in range(n):
                    k = k - i
                return torch.zeros(k)
        """)
        self.assertEqual(r.errors, [])
        self.assertIn("f assumes k (after the loop) >= 0", "\n".join(r.notes))

    def test_an_inherited_post_init(self):
        """It may change any field, so what's known before it isn't after."""
        src = """
            @dataclass
            class Base:
                e: int = 4

                def __post_init__(self):
                    self.e = 5

            @dataclass
            class C(Base):
                e: int = 4

                def __post_init__(self):
                    assert self.e == 4
                    super().__post_init__()

            class A(nn.Module):
                def __init__(self, c: C):
                    super().__init__()
                    self.w = nn.Linear(4, c.e)

                def forward(self, x: Float[Tensor, "n 4"]) -> Float[Tensor, "n 4"]:
                    return self.w(x)
            """
        self.rejects(src, "in A.forward")

    def test_a_constructor_that_fails(self):
        src = """
            class A(nn.Module):
                def __init__(self, d: int, h: int):
                    super().__init__()
                    assert d % h == 0
                    self.w = nn.Linear(d, h)

                def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n h"]:
                    return self.w(x)

            class B(nn.Module):
                def __init__(self):
                    super().__init__()
                    self.a = A(7, 2)

                def forward(self, x: Float[Tensor, "n 7"]) -> Float[Tensor, "n 2"]:
                    return self.a(x)
            """
        self.rejects(src, "in B.__init__", "this call always fails: it asserts d % h == 0")
        self.accepts(src.replace("7", "8"), {"A.__init__": ["h >= 1", "d >= 0"]})

    def test_an_assert_of_one_case(self):
        """An assert that only one value of a flag reaches is assumed by the
        methods where the flag has it, so the constructor must reach it."""
        src = """
            class M(nn.Module):
                def __init__(self, d: int, h: int, c: int, fast: bool):
                    super().__init__()
                    assert h >= 1 and d >= 1
                    self.h = h
                    self.d = d
                    self.fast = fast
                    if fast:
                        BEFORE
                            pass
                        assert d % h == 0

                def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n _ _"]:
                    if self.fast:
                        return x.reshape(x.size(0), self.h, self.d // self.h)
                    return x[:, :, None]
            """
        self.accepts(src.replace("BEFORE", "if c > 0:"))
        for body in [
            src.replace("BEFORE", "if c > 0:").replace("pass", "return"),
            src.replace("BEFORE", "for i in range(c):").replace(
                "pass\n                        assert", "assert"
            ),
        ]:
            self.rejects(body, "Postcondition not provable: d % h == 0")

    def test_edge_cases_of_torch(self):
        """Each of these raises in torch 2."""
        for params, call, message in [
            ('x: Float[Tensor, "n d"]', "x.softmax(dim=2)", "dim = 2 < max(rank(A), 1) = 2"),
            ('x: Float[Tensor, "n d"]', "torch.cumsum(x, dim=-3)", "<= dim = -3"),
            ('x: Float[Tensor, "n d"]', "F.log_softmax(x, dim=4)", "dim = 4"),
            ('x: Float[Tensor, "n d"]', "torch.sort(x, dim=3)[0]", "dim = 3"),
            ('x: Float[Tensor, "n"]', "x.flatten(1)", "rank(A) = 0 >= 1"),
            ('x: Float[Tensor, "n 0"]', "x.argmax(-1)", "A[dim] = 0 >= 1"),
            ('x: Float[Tensor, "n 0"]', "x.amax(-1)", "A[dim] = 0 >= 1"),
            (
                'x: Float[Tensor, "b 3 1 1"]',
                "F.max_pool2d(x, 2)",
                "kernel_size = 2 <= h + (2 * padding) = 1",
            ),
            ('x: Float[Tensor, "8 8"]', "F.max_pool2d(x, 2)", "No overload"),
            ('x: Float[Tensor, "a b c 8 8"]', "F.avg_pool2d(x, 2)", "No overload"),
            (
                'x: Float[Tensor, "b c 8 8"], w: Float[Tensor, "4 c 3 3"]',
                "F.conv2d(x, w, padding=-1)",
                "padding_h = -1 >= 0",
            ),
            (
                'x: Float[Tensor, "b c 8 8"], w: Float[Tensor, "4 c 0 0"]',
                "F.conv2d(x, w)",
                "kh = 0 >= 1",
            ),
            ('x: Float[Tensor, "3 d"]', "x[True]", "a bool as an index"),
        ]:
            with self.subTest(call):
                self.rejects(f"def f({params}) -> None:\n    y = {call}\n", message)
        # a number counts as having one dim here
        for dims in ("", "*A"):
            t = f'Float[Tensor, "{dims}"]'
            self.accepts(f"def f(x: {t}) -> {t}:\n    return x.softmax(-1)\n")

    def test_names_that_are_replaced(self):
        """A def that something else replaces isn't what a call runs."""
        f = 'def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:\n    return x\n'
        module = (
            "class M(nn.Module):\n"
            "    def __init__(self, d: int):\n"
            "        super().__init__()\n"
            "        self.k = d\n"
            '    def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:\n'
            "        return x\n"
        )
        for src, message in [
            (f + "f = torch.sum\n", "`f` is bound again here"),
            (f + "if torch:\n    f = torch.sum\n", "`f` is bound again here"),
            (f + "def g(h):\n    global f\n    f = h\n", "`f` is bound again here"),
            ("@staticmethod\n" + f, "the decorator `@staticmethod` isn't supported"),
            (
                "relu = torch.sum\n" + f.replace("return x", "return relu(x)"),
                "unknown function `relu`",
            ),
            (module + "    forward = torch.sum\n", "`forward` is bound again here"),
            (module + "M.forward = torch.sum\n", "`M.forward` is assigned here"),
            (
                module + "    def __call__(self, x):\n        return 1\n",
                "a module that defines `__call__` isn't supported",
            ),
        ]:
            with self.subTest(src):
                self.rejects(src, message)
        r = report(module + "    def grow(self):\n        self.k = self.k + 1\n")
        self.assertIn("`M.grow` has no annotations, so it isn't checked", "\n".join(r.notes))

    def test_view_needs_a_contiguous_array(self):
        """Each of these was run in torch, with whether view(-1) raises."""
        for body, ok in [
            ("x.transpose(0, 1)", False),
            ("x.T", False),
            ("x.permute(1, 0)", False),
            ("rearrange(x, 'n m -> m n')", False),
            ("F.relu(x.T)", False),
            ("x.T.clone()", False),
            ("(1 - x.T)", False),
            ("x.T.unsqueeze(0)", False),
            ("x.T[:2]", False),
            ("x.unsqueeze(0).expand(3, -1, -1)", False),
            ("x", True),
            ("x.T.contiguous()", True),
            ("x.T.softmax(-1)", True),
            ("(x.T @ x)", True),
            ("torch.cat([x.T, x.T])", True),
            ("(x.unsqueeze(0).expand(3, -1, -1) + 1)", True),
            ("rearrange(x, 'n m -> (m n)')", True),
        ]:
            src = f"""
            from einops import rearrange

            def direct(x: Float[Tensor, "n m"]) -> None:
                y = {body}.view(-1)

            def named(x: Float[Tensor, "n m"], p: float) -> None:
                y = {body}
                if p > 0:
                    y = y + 0
                z = y.view(-1)
            """
            with self.subTest(body):
                if ok:
                    self.accepts(src)
                else:
                    self.rejects(src, "in direct: `view` needs", "in named: `view` needs")
        # the second iteration has what the first left
        self.rejects(
            """
            def f(x: Float[Tensor, "n n"], k: int) -> None:
                for i in range(k):
                    y = x.view(-1)
                    x = x.T
            """,
            "`view` needs an array that's contiguous in memory, which `x.T` may not be",
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "1 m"]) -> None:
                y = x.expand(4, -1)
                y += 1
            """,
            "`y` can't be written in place",
        )

    def test_a_module_list_may_be_empty(self):
        """What a layer's constructor asserts isn't known if there are none."""
        src = """
            class A(nn.Module):
                def __init__(self, d: int, h: int):
                    super().__init__()
                    assert h >= 1 and d % h == 0

            class B(nn.Module):
                def __init__(self, k: int, d: int, h: int):
                    super().__init__()
                    assert h >= 1 and d >= 0
                    self.layers = nn.ModuleList([A(d, h) for _ in range(k)])
                    self.w = nn.Parameter(torch.zeros(d).reshape(h, d // h))
            """
        self.accepts(src, {"B.__init__": ["d % h == 0"]})

    def test_more_edge_cases_of_torch(self):
        """Found by fuzz_stubs.py."""
        for call, message in [
            ("x.reshape()", "`shape` needs a size, or `()` for none"),
            ("torch.zeros()", "`size` needs a size, or `()` for none"),
            ("F.cross_entropy(torch.zeros(2, 0), torch.zeros(2).long())", "c = 0 >= 1"),
        ]:
            with self.subTest(call):
                self.rejects(f'def f(x: Float[Tensor, ""]) -> None:\n    y = {call}\n', message)
        self.accepts(
            'def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:\n    return x.permute(-1)'
        )
        self.rejects(
            """
            def f(x: Float[Tensor, "b n d"], m: Bool[Tensor, "n n"]) -> Float[Tensor, "b n d"]:
                return F.scaled_dot_product_attention(x, x, x, attn_mask=m, is_causal=True)
            """,
            "`attn_mask` can't be given if `is_causal` is true",
        )
        self.accepts(
            """
            from einops import reduce

            def f(x: Float[Tensor, "n m"]) -> Float[Tensor, "n"]:
                return reduce(x, "n m -> n", "max")
            """,
            {"f": ["m >= 1"]},
        )


class Returned(Checks):
    """What Segment Anything's image encoder needs: pairs of ints as parameters, ints
    that a function returns, and settings that are tested twice."""

    def test_a_pair_as_a_parameter(self):
        src = """
            def f(x: Float[Tensor, "{size[0]} {size[1]} c"], size: Tuple[int, int]) -> Float[Tensor, "{size[1]}*{size[0]} c"]:
                h, w = size
                return x.reshape(h * size[-1], x.shape[2])

            def g(x: Float[Tensor, "h w c"], other: Tuple[int, int] = (3, 4)) -> Float[Tensor, "w*h c"]:
                size = x.shape[:2]
                return f(x, (x.shape[0], x.shape[1])) + f(x, size=size)
        """
        self.accepts(src)
        for old, new, message in [
            ("h * size[-1]", "h * size[0]", "prod(A)"),
            ("(x.shape[0], x.shape[1])", "(x.shape[1], x.shape[0])", "expected"),
            ("(x.shape[0], x.shape[1])", "x.shape", "into 2 names"),
            ("(x.shape[0], x.shape[1])", "(3, 4, 5)", "takes a tuple of 2 ints, not of 3"),
            ("(x.shape[0], x.shape[1])", "7", "takes a tuple of 2 ints"),
            ("size=size", "size=other", "expected"),
        ]:
            with self.subTest(new):
                self.assertIn(old, src)
                self.rejects(
                    src.replace(old, new), "in g" if old not in "h * size[-1]" else "in f", message
                )

    def test_a_pair_is_replaced(self):
        """{size[0]} is of the argument, whatever the body does with the name."""
        src = """
            def f(size: Tuple[int, int]) -> Float[Tensor, "{size[0]} {size[1]}"]:
                assert size[0] >= 0 and size[1] >= 0
                x = torch.zeros(size[0], size[1])
                size = (size[1], size[0])
                return x
        """
        self.accepts(src)
        self.rejects(src.replace("return x", "return torch.zeros(size[0], size[1])"), "in f")

    def test_returned_ints(self):
        src = """
            def up(n: int, k: int) -> int:
                assert k > 0
                return n + -n % k

            def both(n: int, k: int) -> Tuple[int, int]:
                m = up(n, k)
                return m, m // k

            def f(n: int, k: int) -> Float[Tensor, "k (n+k-1)//k"]:
                assert n >= 0 and k > 0
                m, parts = both(n, k)
                return torch.zeros(m).view(k, parts)
        """
        self.accepts(src)
        self.rejects(src.replace("return m, m // k", "return m, n // k"), "in f")
        self.rejects(src.replace("n + -n % k", "n + n % k"), "in f")

    def test_only_what_every_return_gives(self):
        src = """
            def g(n: int, go: bool) -> int:
                if go:
                    return n + 1
                return 1 + n

            def f(n: int, go: bool) -> Float[Tensor, "n+1"]:
                assert n >= 0
                return torch.zeros(g(n, go))
        """
        self.accepts(src)
        self.rejects(src.replace("return 1 + n", "return 2 + n"), "in f", "got g(n, go)")
        # a name that's assigned again isn't the argument any more
        self.rejects(src.replace("if go:", "n = n * 2\n                if go:"), "in f")

    def test_ints_of_a_recursive_function(self):
        self.rejects(
            """
            def g(n: int) -> int:
                if n > 3:
                    return g(n - 1)
                return n

            def f(n: int) -> Float[Tensor, "n"]:
                assert n >= 0
                return torch.zeros(g(n))
            """,
            "in f",
        )

    TWICE = """
        class A(nn.Module):
            def __init__(self, d: int, n: int):
                super().__init__()
                self.n = n
                self.proj = nn.Linear(d, d)

            def forward(self, x: Float[Tensor, "b t d"]) -> Float[Tensor, "b t d"]:
                if self.n > 0:
                    b, t, d = x.shape
                    x = x.reshape(b * t, d)
                x = self.proj(x)
                if self.n > 0:
                    x = x.reshape(b, t, d)
                return x
    """

    def test_a_setting_tested_twice(self):
        self.accepts(self.TWICE, {"A.__init__": ["d >= 0"]})
        first, rest = self.TWICE.split("x = self.proj(x)")
        # b may not have a value, or isn't what's given back
        self.rejects(first + "x = self.proj(x)" + rest.replace("self.n > 0", "self.n > 1"), "in A")
        self.rejects(first + "x = self.proj(x)" + rest.replace("self.n > 0", "self.n <= 0"), "in A")
        self.rejects(first + "x = self.proj(x)" + rest.replace("(b, t, d)", "(t, b, d)"), "in A")

    def test_a_partial_of_a_class(self):
        src = """
            from functools import partial

            class A(nn.Module):
                def __init__(self, d: int, norm: Callable[..., nn.Module] = nn.LayerNorm):
                    super().__init__()
                    self.norm = norm(d)

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    return self.norm(x)

            class B(nn.Module):
                def __init__(self, d: int):
                    super().__init__()
                    self.a = A(d + 1, partial(nn.LayerNorm, eps=1e-6))

                def forward(self, x: Float[Tensor, "b d+1"]) -> Float[Tensor, "b d+1"]:
                    return self.a(x)

            def make(d: int) -> A:
                return A(d, norm=partial(nn.GroupNorm, 2))
        """
        # a setting that isn't given by its name isn't supported
        self.rejects(src, "in make")
        src = src[: src.index("            def make")]
        r = report(src)
        self.assertEqual(r.errors, [])
        self.assertEqual(
            r.inferred,
            {
                "A[norm=partial(nn.LayerNorm,eps=1e-06)].__init__": ["d >= 0"],
                "B.__init__": ["d >= 0"],
            },
        )
        self.rejects(src.replace('"b d+1"]:', '"b d"]:'), "in B.forward")
        self.rejects(src.replace("eps=1e-6", "epsilon=1e-6"), "epsilon")

    def test_a_pair_or_none(self):
        src = """
            class A(nn.Module):
                def __init__(self, d: int, size: Optional[Tuple[int, int]] = None):
                    super().__init__()
                    assert d >= 0
                    self.pos = None
                    if size is not None:
                        assert size[0] >= 0 and size[1] >= 0
                        self.pos = nn.Parameter(torch.zeros(size[0] * size[1], d))

                def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
                    return x

            class B(nn.Module):
                def __init__(self, n: int):
                    super().__init__()
                    self.a = A(8, (4, 4) if n > 2 else (7, 7))
                    self.b = A(8, size=(n * n, 2) if n > 2 else (7, 7))
                    self.c = A(8)
                    self.e = A(8, size=None)

                def forward(self, x: Float[Tensor, "b 8"]) -> Float[Tensor, "b 8"]:
                    return self.e(self.c(self.b(self.a(x))))
        """
        self.accepts(src)
        # only one of the two makes an array
        self.rejects(src.replace("(4, 4) if", "None if"), "`n > 2` decides what")
        self.rejects(src.replace("(4, 4) if", "(4, 4, 4) if"), "in B")

    def test_unbind(self):
        self.accepts("""
            def f(x: Float[Tensor, "3 b n"]) -> Float[Tensor, "b n"]:
                q, k, v = x.unbind(0)
                return q + k * v
        """)
        self.rejects(
            """
            def f(x: Float[Tensor, "m b n"]) -> Float[Tensor, "b n"]:
                q, k, v = x.unbind(0)
                return q + k * v
            """,
            "in f",
        )

    def test_interpolate_a_line(self):
        src = """
            def f(x: Float[Tensor, "b c l"], n: int) -> Float[Tensor, "b c n"]:
                assert x.shape[1] > 0 and x.shape[2] > 0 and n > 0
                return F.interpolate(x, size=n, mode="linear")
        """
        self.accepts(src)
        self.rejects(src.replace('mode="linear"', 'mode="bilinear"'), "in f")

    def test_the_larger_of_two_floats(self):
        """It isn't an int, even if one of them is."""
        src = """
            def f(x: Float[Tensor, "n"], a: int, b: int) -> Float[Tensor, "n"]:
                return x * max(a / b, 1.0) + min(a, 2.5)
        """
        self.accepts(src)
        self.rejects(
            """
            def f(n: int) -> Float[Tensor, "n"]:
                assert n >= 1
                return torch.zeros(max(n, 1.0))
            """,
            "expected an int in a shape",
        )


class CasesThatFail(Checks):
    """What only some ways through a function assert, and the networks a file makes."""

    SEVENS = """
        def g(x: Float[Tensor, "b"], n: int) -> Float[Tensor, "b"]:
            assert n % 7 == 0
            return x
    """

    def calls(self, body: str, good: list[str], bad: list[str]) -> None:
        """f(x, n, k, j) with this body, called with each of these arguments."""
        lines = "".join(f"            {s}\n" for s in body.split("\n"))
        head = '        def f(x: Float[Tensor, "b"], n: int, k: int, j: int) -> Float[Tensor, "b"]:'
        for ints, ok in [(x, True) for x in good] + [(x, False) for x in bad]:
            src = f"""{self.SEVENS}
{head}
{lines}
        def main(x: Float[Tensor, "b"]) -> Float[Tensor, "b"]:
            return f(x, {ints})
            """
            with self.subTest(body=body, ints=ints):
                if ok:
                    self.accepts(src)
                else:
                    self.rejects(src, "in main", "this call always fails", "asserts n % 7 == 0")

    def test_in_a_branch(self):
        self.calls(
            "if k > 3:\n    x = g(x, n)\nreturn x",
            good=["5, 3, 0", "7, 4, 0", "0, 9, 0"],
            bad=["5, 4, 0", "8, 9, 0"],
        )

    def test_in_the_other_branch(self):
        self.calls(
            "if k > 3:\n    x = x + 1\nelse:\n    x = g(x, n)\nreturn x",
            good=["5, 4, 0", "7, 3, 0"],
            bad=["5, 3, 0"],
        )

    def test_in_both_branches(self):
        self.calls(
            "if k > 3:\n    x = g(x, n)\nelse:\n    x = g(x, n) + 1\nreturn x",
            good=["7, 4, 0", "7, 3, 0"],
            bad=["5, 3, 0", "5, 4, 0"],
        )

    def test_before_an_early_return(self):
        self.calls(
            "x = g(x, n)\nif k > 3:\n    return x\nreturn x + 1",
            good=["7, 4, 0", "7, 3, 0"],
            bad=["5, 3, 0", "5, 4, 0"],
        )

    def test_after_an_early_return(self):
        self.calls(
            "if k > 3:\n    return x\nreturn g(x, n)",
            good=["5, 4, 0", "7, 3, 0"],
            bad=["5, 3, 0"],
        )

    def test_two_conditions(self):
        self.calls(
            "if k > 3 and j == 2:\n    x = g(x, n)\nreturn x",
            good=["5, 4, 1", "5, 3, 2", "7, 4, 2"],
            bad=["5, 4, 2"],
        )
        self.calls(
            "if k > 3:\n    if j == 2:\n        x = g(x, n)\nreturn x",
            good=["5, 4, 1", "5, 3, 2", "7, 4, 2"],
            bad=["5, 4, 2"],
        )

    def test_either_condition(self):
        """Not every such call is found, but one that runs is never an error."""
        self.calls(
            "if k > 3 or j == 2:\n    x = g(x, n)\nreturn x",
            good=["5, 3, 1", "7, 4, 2", "7, 3, 2"],
            bad=[],
        )

    def test_a_condition_that_is_changed(self):
        self.calls(
            "k = k + 1\nif k > 3:\n    x = g(x, n)\nreturn x",
            good=["5, 2, 0", "7, 3, 0"],
            bad=["5, 3, 0"],
        )
        self.calls(
            "if k > 3:\n    k = 0\n    n = n + 1\n    x = g(x, n)\nreturn x",
            good=["6, 4, 0", "5, 3, 0"],
            bad=[],
        )

    def test_a_test_in_a_loop(self):
        """What an iteration tested before `continue` isn't known after the loop."""
        self.calls(
            "for _ in range(j):\n    if k > 3:\n        continue\n    x = x + 1\n"
            "if n > 100:\n    return x\nif k > 3:\n    x = g(x, n)\nreturn x",
            good=["101, 9, 3", "101, 9, 0", "5, 3, 2", "7, 9, 3"],
            bad=["5, 9, 3"],
        )

    def test_through_two_calls(self):
        src = f"""{self.SEVENS}
            def f(x: Float[Tensor, "b"], n: int, k: int) -> Float[Tensor, "b"]:
                if k > 3:
                    x = g(x, n)
                return x

            def h(x: Float[Tensor, "b"], n: int, k: int) -> Float[Tensor, "b"]:
                if n > 0:
                    x = f(x, n + 1, k)
                return x

            def main(x: Float[Tensor, "b"]) -> Float[Tensor, "b"]:
                return h(x, 5, 4)
        """
        src = textwrap.dedent(self.SEVENS) + textwrap.dedent(src[len(self.SEVENS) :])
        self.rejects(src, "in main", "this call always fails", "(n + 1) % 7 == 0")
        for ints in ("6, 4", "5, 3", "0, 4", "-5, 4"):
            self.accepts(src.replace("5, 4", ints))

    NET = """
        def windows(x: Float[Tensor, "b h c"], n: int) -> Float[Tensor, "b h c"]:
            b, h, c = x.shape
            assert h % n == 0
            return x.view(b, h // n, n, c).reshape(b, h, c)

        class Layer(nn.Module):
            def __init__(self, dim: int, window: int, shift: bool = False):
                super().__init__()
                self.window = window
                self.shift = shift
                self.proj = nn.Linear(dim, dim)

            def forward(self, x: Float[Tensor, "b h dim"]) -> Float[Tensor, "b h dim"]:
                if self.window > 0:
                    x = windows(x, self.window)
                return self.proj(x)

        class Net(nn.Module):
            def __init__(self, size: int, dim: int, window: int):
                super().__init__()
                self.a = Layer(dim, window)
                self.b = Layer(dim, 0)

            def forward(self, x: Float[Tensor, "b size dim"], mask: Optional[Float[Tensor, "b size"]] = None) -> Float[Tensor, "b size dim"]:
                if mask is not None:
                    x = x * mask[:, :, None]
                return self.b(self.a(x))

        def make() -> Net:
            return Net(14, 8, 7)
    """

    def runs(self, src: str) -> None:
        self.assertEqual(report(src).errors, [])

    def test_made_networks(self):
        self.runs(self.NET)
        self.runs(self.NET.replace("8, 7)", "8, 0)"))
        self.rejects(
            self.NET.replace("8, 7)", "8, 5)"),
            "in make: what this makes can't run",
            "this call always fails",
            "size % window == 0 (size = 14, window = 5)",
        )

    def test_made_networks_with_a_parameter(self):
        src = self.NET.replace("make()", "make(size: int, dim: int = 8)")
        self.runs(src.replace("Net(14, 8, 7)", "Net(size, dim, 7)"))
        self.runs(src.replace("Net(14, 8, 7)", "Net(size * 7, dim, 7)"))
        self.rejects(
            src.replace("Net(14, 8, 7)", "Net(7 * size + 1, dim, 7)"), "in make: what this makes"
        )
        src = src.replace("return Net(", "assert size % 7 == 1\n            return Net(")
        self.rejects(src.replace("Net(14, 8, 7)", "Net(size, dim, 7)"), "in make: what this makes")
        self.runs(src.replace("Net(14, 8, 7)", "Net(size + 6, dim, 7)"))

    def test_made_networks_that_only_run_one_way(self):
        """It's an error if no way to call forward works."""
        src = self.NET.replace("x = x * mask[:, :, None]", "return x")
        self.runs(src)
        self.runs(src.replace("8, 7)", "8, 5)"))

    def test_an_assert_in_a_branch(self):
        self.calls(
            "if k > 3:\n    assert n % 7 == 0\nreturn x",
            good=["5, 3, 0", "7, 4, 0"],
            bad=["5, 4, 0"],
        )
        self.calls(
            "if k > 3:\n    n = n + 1\n    assert n % 7 == 1\nreturn x",
            good=["5, 3, 0", "7, 4, 0"],
            bad=[],
        )

    def test_made_networks_with_a_name(self):
        src = self.NET.replace(
            "return Net(14, 8, 7)", "net = Net(14, 8, 7)\n            return net"
        )
        self.assertIn("return net", src)
        self.runs(src)
        self.rejects(src.replace("8, 7)", "8, 5)"), "in make: what this makes can't run")


class AssertsThatFail(Checks):
    """An assert that can't hold wherever the function is called from."""

    def body(self, *lines: str) -> str:
        body = "".join(f"    {s}\n" for s in lines)
        return f'def f(x: Float[Tensor, "b n"], k: int) -> Float[Tensor, "b n"]:\n{body}'

    def test_contradictions(self):
        for lines in [
            ("assert k > 3", "assert k < 2", "return x"),
            ("assert k > 3 and k < 2", "return x"),
            ("assert x.shape[1] % 4 == 0", "assert x.shape[1] % 4 == 2", "return x"),
            ("assert x.shape[1] < 0", "return x"),
            ("assert k == 3", "m = 2 * k", "assert m != 6", "return x"),
            ("if k > 3:", "    x = x + 1", "assert k > 4 and k < 4", "return x"),
            ("assert k > 3", "assert k < 2", "return x.view(7)"),
        ]:
            with self.subTest(lines):
                self.rejects(self.body(*lines), "in f, `assert", "this assert always fails")

    def test_what_may_hold(self):
        for lines in [
            ("assert k > 3", "assert k > 2", "return x"),
            ("if k > 3:", "    return x", "assert k > 5", "return x"),
            ("if k > 3:", '    assert k < 2, "unreachable"', "return x"),
            ("for i in range(k):", "    assert i > k", "return x"),
            ('assert False, "not written yet"',),
            ("if k > 3:", "    return x", "assert False"),
        ]:
            with self.subTest(lines):
                self.accepts(self.body(*lines))

    def test_in_one_case(self):
        """A setting that can't have some value is fine, if it may have another."""
        src = """
            class A(nn.Module):
                def __init__(self, k: int, wide: bool):
                    super().__init__()
                    self.k = k
                    self.wide = wide

                def forward(self, x: Float[Tensor, "b n"]) -> Float[Tensor, "b n"]:
                    k = 1 if self.wide else 4
                    assert k > 3
                    if self.wide:
                        x = x + 1
                    return x
        """
        self.accepts(src)
        self.rejects(src.replace("else 4", "else 2"), "in A.forward", "this assert always fails")

    def test_what_is_inferred(self):
        """The slice doesn't need t <= n to run, so the message says it's inferred."""
        self.rejects(
            """
            def f(x: Float[Tensor, "b n"], t: int) -> Float[Tensor, "b t"]:
                y = x[:, :t] + torch.zeros(x.size(0), t)
                assert t > x.size(1)
                return y
            """,
            "this assert always fails, given that the function requires",
            "t <= n",
        )


class ModulesMadeHere(Checks):
    """A module that a function makes, and calls."""

    NET = """
        class Net(nn.Module):
            def __init__(self, a: int, b: int):
                super().__init__()
                self.proj = nn.Linear(a, b)

            def forward(self, x: Float[Tensor, "n a"]) -> Float[Tensor, "n b"]:
                return self.proj(x)

        def make(b: int) -> Net:
            assert b >= 0
            return Net(4, b).eval()
    """

    def body(self, *lines: str) -> str:
        body = "".join(f"    {s}\n" for s in lines)
        head = 'def f(x: Float[Tensor, "n 4"], k: int) -> Float[Tensor, "n 3"]:\n'
        return textwrap.dedent(self.NET) + "\n" + head + body

    def check(self, right: "tuple[str, ...]", *wrong: "tuple[str, str]") -> None:
        """These lines are right, and wrong with each of these changes."""
        with self.subTest(right):
            self.assertEqual(report(self.body(*right)).errors, [])
        for old, new in wrong:
            with self.subTest(right, new=new):
                self.assertIn(old, "\n".join(right))
                self.rejects(self.body(*[s.replace(old, new) for s in right]), "in f")

    def test_a_name(self):
        self.check(("net = Net(4, 3)", "return net(x)"), ("4, 3", "5, 3"), ("4, 3", "4, 2"))
        self.check(("net = make(3)", "return net(x)"), ("3", "2"))
        self.check(("return Net(4, 3)(x)",), ("4, 3", "5, 3"))
        self.check(("return make(3).to(x.device)(x)",), ("3", "2"))
        self.check(("net = nn.Linear(4, 3).to(x.device)", "return net(x)"), ("4, 3", "3, 4"))
        self.check(("a = Net(4, 3)", "b = a", "b.eval()", "return b(x)"), ("4, 3", "4, 2"))

    def test_names_that_change(self):
        self.check(
            ("d = 5", "a = Net(4, d)", "d = 3", "b = Net(5, d)", "return b(a(x))"),
            ("Net(5, d)", "Net(d, d)"),
        )
        self.check(
            ("net = Net(4, 5)", "x = net(x)", "net = Net(5, 3)", "return net(x)"),
            ("Net(5, 3)", "Net(4, 3)"),
        )

    def test_a_sequence(self):
        self.check(
            ("net = nn.Sequential(Net(4, 4), nn.ReLU(), make(3))", "return net(x)"),
            ("4, 4", "4, 7"),
            ("make(3)", "make(2)"),
        )

    def test_branches(self):
        self.check(
            ("if k > 2:", "    net = Net(4, 3)", "else:", "    net = nn.Linear(4, 3)")
            + ("return net(x)",),
            ("Net(4, 3)", "Net(4, 2)"),
            ("Linear(4, 3)", "Linear(4, 2)"),
        )
        self.check(
            (
                "net = Net(4, 3)",
                "if k > 2:",
                "    net = Net(5, 3)",
                "    x = x.new_zeros(len(x), 5)",
            )
            + ("return net(x)",),
            ("Net(5, 3)", "Net(6, 3)"),
            ("Net(4, 3)", "Net(6, 3)"),
        )
        self.check(
            ("if k > 2:", "    return Net(4, 3)(x)", "net = Net(4, 5)", "if k > 1:")
            + ("    return Net(5, 3)(net(x))", "return Net(4, 3)(x)"),
            ("Net(5, 3)", "Net(4, 3)"),
        )

    def test_loops(self):
        self.check(
            ("for i in range(k):", "    net = Net(4, 4)", "    x = net(x)", "return make(3)(x)"),
            ("4, 4", "4, 5"),
        )
        self.check(
            ("for i in range(2):", "    net = Net(4, 3)", "return net(x)"),
            ("Net(4, 3)", "Net(4, 2)"),
        )
        self.check(
            ("net = Net(4, 4)", "for i in range(k):", "    x = net(x)", "return make(3)(x)"),
            ("4, 4", "4, 5"),
        )
        for lines in [
            ("net = Net(4, 3)", "for i in range(k):", "    net = Net(4, 5)", "return net(x)"),
        ]:
            with self.subTest(lines):
                self.rejects(self.body(*lines), "in f")

    def test_what_cannot_be_said(self):
        for line, message in [
            ("return x if k > 2 else Net(4, 4)(x)", "a part of an expression that may not run"),
            ("return torch.relu(Net(4, 3))", "`Net(4, 3)` is a `Net`"),
            (
                "return nn.Sequential(*[Net(4, 4) for _ in range(k)])(x)",
                "must be given new modules",
            ),
        ]:
            with self.subTest(line):
                self.rejects(self.body(line), "in f", message)


class Lengths(Checks):
    def test_len(self):
        """len of an array is its first size, and of a shape its number of dims."""
        f = 'def f(x: Float[Tensor, "n 4"], k: int) -> Float[Tensor, "{}"]:\n    {}\n'
        for ret, body in [
            ("n 5", "return x.new_zeros(len(x), 5)"),
            ("n 5", "return torch.zeros(len(x + 1), 5)"),
            ("2 4", "return torch.zeros(len(x.shape), len(x.T))"),
            ("2", "s = x.shape\n    return torch.zeros(len(s))"),
            ("3", "xs = [x, x]\n    xs.append(x)\n    return torch.zeros(len(xs))"),
            ("n", "x = x + 1 if k > 2 else x\n    return torch.zeros(len(x))"),
        ]:
            with self.subTest(body):
                self.accepts(f.format(ret, body))
        for ret, body in [
            ("4 5", "return torch.zeros(len(x), 5)"),
            ("n", "return torch.zeros(len(x.shape))"),
            ("2", "return torch.zeros(len(x))"),
            ("k", "return torch.zeros(len(x.sum()))"),
        ]:
            with self.subTest(body):
                self.rejects(f.format(ret, body), "in f")


class ConfigsMadeHere(Checks):
    """A dataclass that a function makes, and the modules made from it."""

    HEAD = """
        import math
        from dataclasses import dataclass, field
        from typing import Optional, Union

        SIZE = 3

        @dataclass
        class Cfg:
            d: int
            heads: int = 1
            hidden: Optional[int] = None
            rank: Union[int, str] = "auto"
            scale: float = 1.5
            big: bool = False
            names: list = field(default_factory=list)

            def __post_init__(self):
                if self.hidden is None:
                    hidden = int(self.scale * self.d)
                    self.hidden = 2 * hidden if self.big else hidden
                if self.rank == "auto":
                    self.rank = math.ceil(self.d / 4)
                if self.hidden % 2 != 0:
                    self.hidden += 1
                assert self.d % self.heads == 0, "heads"

        @dataclass
        class Other:
            n: int = SIZE
            k: int = field(default=2, kw_only=True)

        @dataclass
        class Child(Other):
            m: int = 1

        class Layer(nn.Module):
            def __init__(self, k: int, i: int):
                super().__init__()
                assert k % 2 == 0
                assert i < 4

        class Net(nn.Module):
            def __init__(self, c: Cfg):
                super().__init__()
                self.layers = nn.ModuleList([Layer(c.d, i) for i in range(c.heads)])
                self.up = nn.Linear(c.d, c.hidden)
                self.down = nn.Linear(c.hidden, c.rank)

            def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n rank"]:
                return self.down(self.up(x))
    """

    def f(self, size: str, *lines: str) -> str:
        body = "".join(f"    {s}\n" for s in lines)
        head = f'def f(x: Float[Tensor, "n 8"], k: int, b: bool) -> Float[Tensor, "{size}"]:\n'
        return textwrap.dedent(self.HEAD) + "\n" + head + body

    def check(self, size: str, other: str, *lines: str) -> None:
        """These lines give an array of this size, and not of the other."""
        with self.subTest(lines):
            self.assertEqual(report(self.f(size, *lines)).errors, [])
            self.rejects(self.f(other, *lines), "in f")

    def test_fields(self):
        for made, field, size, other in [
            ("Cfg(8)", "hidden", 12, 8),
            ("Cfg(8, big=True)", "hidden", 24, 12),
            ("Cfg(d=10, scale=1.1)", "hidden", 12, 11),
            ("Cfg(8, 2, 5)", "hidden", 6, 5),
            ("Cfg(10)", "rank", 3, 2),
            ("Cfg(10, rank=7)", "rank", 7, 3),
            ("Cfg(4 * k, rank=3 * k)", "rank", "{3 * k}", "k"),
            ("Cfg(4 * k, k, 2)", "d", "{4 * k}", "k"),
        ]:
            self.check(size, other, f"c = {made}", f"return torch.zeros(c.{field})")

    def test_names_that_change(self):
        self.check(
            "n 3", "n 5", "d = 8", "c = Cfg(d, rank=3)", "d = 10", "net = Net(c)",
            "c = Cfg(d, rank=5)", "return net(x)",
        )  # fmt: skip
        self.check("3", "5", "c = Cfg(8, rank=3)", "e = c", "c = Cfg(8, rank=5)",
                   "return torch.zeros(e.rank)")  # fmt: skip

    def test_modules(self):
        self.check("n 2", "n 3", "return Net(Cfg(8))(x)")
        self.check("n 8", "n 2", "for i in range(k):", "    x = Net(Cfg(8, rank=8))(x)",
                   "return x")  # fmt: skip
        self.check("n 3", "n 4", "if b:", "    c = Cfg(8, rank=3)", "else:",
                   "    c = Cfg(8, 4, 30, 3)", "return Net(c)(x)")  # fmt: skip
        self.rejects(
            self.f("n 3", "c = Cfg(8, rank=3)", "if b:", "    c = Cfg(8, rank=4)",
                   "return Net(c)(x)"),
            "in f",
        )  # fmt: skip

    def test_asserts(self):
        self.rejects(self.f("0", "c = Cfg(8, 3)", "return x"), "assert self.d % self.heads == 0")
        # those of the layers in a list: of each, and of the first
        self.rejects(self.f("n 3", "return Net(Cfg(9, rank=3))(x)"), "in f", "always fails")
        self.check("n 3", "n 4", "return Net(Cfg(8, 0 + 4, rank=3))(x)")

    def test_errors(self):
        for line, message in [
            ("c = Cfg()", "`Cfg()` must be given `d`"),
            ("c = Cfg(8, e=3)", "`Cfg` has no field `e`"),
            ("c = Cfg(8, d=3)", "`d` is given twice"),
            ("c = Cfg(*[8])", "`*` and `**` aren't supported"),
            ("c = Cfg(None)", "`d` of `Cfg` can't be None"),
            ("c = Other(1, 2)", "`Other` takes at most 1 arguments"),
            ("c = Other()", "module-level values aren't supported"),
            ("SIZE = 2; c = Other()", "`SIZE`, which is a local variable here"),
            ("c = Child()", "it has a base class"),
            ("return x if b else Net(Cfg(8, rank=8))(x)", "may not run"),
            ("c = Cfg(8); c.rank = 3", "only assignments to a name"),
        ]:
            with self.subTest(line):
                self.rejects(self.f("n 8", line, "return x"), "in f", message)


class Building(unittest.TestCase):
    """What configs.py makes of a __post_init__, for constants."""

    def test_decided(self):
        for test, value in [
            ("1 is None", False), ("None is None", True), ("'a' == 'auto'", False),
            ("n == 'auto'", False), ("n != 'auto'", True), ("n == 3", None), ("n is None", None),
            ("3 < 4", True), ("-1 >= 0", False), ("not None", True), ("n < 3 and 1 > 2", False),
            ("n < 3 or 2 > 1", True), ("n < 3 and 2 > 1", None), ("0", False), ("None < 3", None),
        ]:  # fmt: skip
            with self.subTest(test):
                got = configs.decided(ast.parse(test, mode="eval").body)
                self.assertIs(got, value)


class Training(Checks):
    """Steps of training: optimizers, losses and random batches."""

    NET = """
        import math

        def step(x: Float[Tensor, "n 3"], y: Float[Tensor, "n 1"], k: int) -> float:
            net = nn.Sequential(nn.Linear(3, 8), nn.ReLU(), nn.Linear(8, 1))
            opt = torch.optim.{optimizer}
            loss = nn.MSELoss()(net(x), y)
            {line}
            opt.step()
            return loss.item()
    """

    def step(self, line="loss.backward()", optimizer="SGD(net.parameters(), lr=0.1)"):
        return self.NET.format(line=line, optimizer=optimizer)

    def test_steps(self):
        for optimizer in [
            "SGD(net.parameters(), lr=0.1, momentum=0.9)",
            "AdamW(list(net.parameters()), lr=3e-4 * k, betas=(0.9, 0.95))",
            "Adam([p for p in net.parameters() if p.requires_grad and p.dim() >= 2])",
            "AdamW([{'params': [p for p in net.parameters()], 'weight_decay': 0.0}], lr=0.1)",
        ]:
            with self.subTest(optimizer):
                self.accepts(self.step(optimizer=optimizer))
        for line in [
            "loss.backward(); opt.zero_grad(set_to_none=True)",
            "torch.nn.utils.clip_grad_norm_(net.parameters(), 1.0)",
            "s = torch.optim.lr_scheduler.StepLR(opt, step_size=30); s.step()",
            "s = torch.optim.lr_scheduler.StepLR(opt, 30); print(s.get_last_lr()[0])",
            "print(f'{opt.param_groups[0][\"lr\"]:.4f}')",
            "torch.save(net.state_dict(), 'net.pt')",
            "torch.save({'net': net.state_dict(), 'opt': opt.state_dict(), 'k': k}, 'net.pt')",
            "print(sum(p.numel() for p in net.parameters()) / 1e6)",
            "print(math.cos(math.pi * k / 3))",
        ]:
            with self.subTest(line):
                self.accepts(self.step(line))

    def test_wrong_steps(self):
        for optimizer, message in [
            ("SGD(net.parameters(), learning_rate=0.1)", "unexpected keyword argument"),
            ("SGD(net.parameters(), 0.1, 0, 0, 0, False, 1)", "`torch.optim.SGD`"),
            ("AdamW(net, lr=0.1)", "takes a module's parameters"),
            ("AdamW(x, lr=0.1)", "takes a module's parameters"),
            ("AdamW(lr=0.1)", "missing `params`"),
            ("Adam([p for p in net.parameters() if k.dim() > 1])", "in step"),
            ("Adam([2 * p for p in net.parameters()])", "in step"),
        ]:
            with self.subTest(optimizer):
                self.rejects(self.step(optimizer=optimizer), message)
        for line, message in [
            ("net(x).backward()", "Precondition not provable: prod(A) = n * 1 = 1"),
            ("net(x).item()", "Precondition not provable"),
            ("opt.zero_grads()", "`opt` is a `SGD`, which has no `zero_grads`"),
            ("s = torch.optim.lr_scheduler.StepLR(net, 30)", "takes an optimizer"),
            ("print(opt.param_groups[3]['lr'])", "in step"),
            ("torch.nn.utils.clip_grad_norm_(net.parameters())", "missing argument `max_norm`"),
            ("torch.save(net(x[0, :2]), 'x.pt')", "expected in_features = 3, got 2"),
        ]:
            with self.subTest(line):
                self.rejects(self.step(line), "in step", message)

    def test_losses(self):
        for loss, a, b in [
            ("nn.MSELoss()", "n 3", "n 3"), ("nn.CrossEntropyLoss()", "n 3", "n"),
            ("nn.CrossEntropyLoss(label_smoothing=0.1)", "n 3", "n"),
            ("nn.BCEWithLogitsLoss()", "n 3", "n 3"), ("F.cross_entropy", "n 3 4", "n 4"),
        ]:  # fmt: skip
            for right in [True, False]:
                with self.subTest(loss, right=right):
                    of = "Float" if "BCE" in loss else "Int"
                    self.check(f"""
                        def f(x: Float[Tensor, "{a}"], y: {of}[Tensor, "{b}"]) -> Float[Tensor, ""]:
                            return {loss}(x, y{"" if right else "[1:]"})
                    """, right)  # fmt: skip

    def check(self, source, right):
        if right:
            self.accepts(source)
        else:
            self.rejects(source, "in f")

    def test_random_batches(self):
        f = """
            def f(data: Int[Tensor, "n"], k: int, b: int) -> Int[Tensor, "b k"]:
                ix = {ix}
                {line}
                return torch.stack([data[{at}] for i in {over}])
        """
        right = dict(ix="torch.randint(len(data) - k, (b,))", line="", at="i : i + k", over="ix")
        for change in [
            {}, {"at": "i + 1 : i + 1 + k"}, {"over": "ix.tolist()"},
            {"ix": "torch.randint(high=len(data) - k, size=(b,))"},
            {"ix": "torch.randint(0, data.size(0) - k, [b])"},
        ]:  # fmt: skip
            with self.subTest(change):
                self.accepts(f.format(**{**right, **change}), {"f": ["k < n", "k >= 0", "b >= 1"]})
        for change in [
            {"at": "i + 2 : i + 2 + k"}, {"at": "i : i + k + 1"}, {"at": "i - 1 : i - 1 + k"},
            {"ix": "torch.randint(len(data), (b,))"}, {"line": "ix += 5"}, {"over": "ix + 1"},
            {"line": "iy = ix; iy.add_(5)"}, {"line": "k = 2 * k"},
            {"line": "ix = ix if k > 3 else torch.randint(len(data), (b,))"},
        ]:  # fmt: skip
            with self.subTest(change):
                self.rejects(f.format(**{**right, **change}), "in f")

    def test_used_after_a_loop(self):
        f = """
            def f(x: Float[Tensor, "n 3"], k: int) -> Float[Tensor, "3 n"]:
                {before}
                for i in range({count}):
                    y = x.T * i
                    z = y.sum()
                {after}
                return y

            def g(x: Float[Tensor, "n 3"]) -> Float[Tensor, "3 n"]:
                return f(x, {k})
        """
        right = dict(before="", count="k", after="", k=1)
        self.accepts(f.format(**right), {"f": ["k >= 1"]})
        for change in [{"count": "3", "k": 0}, {"count": "2, k", "before": "assert k > 2", "k": 3}]:
            with self.subTest(change):
                self.accepts(f.format(**{**right, **change}))
        needs = "the loop must run, for `y` to be known after it"
        for change, message in [
            ({"k": 0}, "k = 0 >= 1"), ({"count": "0"}, needs), ({"before": "assert k == 0"}, needs),
            ({"after": "y = y.T"}, "expected 3, got n"),
        ]:  # fmt: skip
            with self.subTest(change):
                self.rejects(f.format(**{**right, **change}), message)
        # nothing is needed of a loop whose last value isn't used
        self.accepts(f.format(**{**right, "after": "y = x.T", "k": 0}))

    def test_floats_in_loops(self):
        self.accepts("""
            def f(x: Float[Tensor, "n"], k: int) -> float:
                total, best, m = 0.0, float("inf"), 0
                for i in range(k):
                    total += x.sum().item()
                    best = min(best, x.sum().item())
                    best = max(3, best)
                    m = max(m, i)
                return total + best

            def g(x: Float[Tensor, "n"], k: int) -> Float[Tensor, "{min(k,3)}"]:
                return torch.zeros(min(k, 3))
        """, {"g": ["k >= 0"]})  # fmt: skip

    def test_strings(self):
        self.accepts("""
            def f(x: Float[Tensor, "n"], split: str = "train") -> Float[Tensor, "n"]:
                if split == "train":
                    print(f"{split}: {x.sum()}")
                return x if split != "val" else 2 * x

            def g(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                return f(x, "val") + f(x)
        """)
        self.rejects(
            """
            def f(x: Float[Tensor, "n"], split: str) -> Float[Tensor, "n"]:
                return x if split == "train" else x[:1]
            """,
            "in f",
        )

    def test_never_none(self):
        f = """
            def f(x: Float[Tensor, "n"], k: Optional[int] = None) -> Optional[Float[Tensor, "n"]]:
                if k is None:
                    return None
                return {value}

            def g(x: Float[Tensor, "n"], k: Optional[int] = None) -> Optional[Float[Tensor, "n"]]:
                y = f(x, k)
                return y

            def h(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                return {call} * 2
        """
        self.accepts(f.format(value="x * k", call="f(x, 3)"))
        for value, call, message in [
            ("x * k", "f(x)", "`f(x)` is None"),
            ("x * k", "g(x, 3)", "given None"),
            ("None", "f(x, 3)", "`f(x, 3)` is None"),
        ]:
            with self.subTest(value, call=call):
                self.rejects(f.format(value=value, call=call), message)


class Kinds(Checks):
    """What kind of thing a name holds, and uses that can't work (see kinds.py)."""

    START = """
        import math
        from torch.utils.data import DataLoader, TensorDataset

        class Net(nn.Module):
            def __init__(self, d: int, out: int = 3):
                super().__init__()
                self.fc = nn.Linear(d, out)

            def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b out"]:
                return self.fc(x)

        net, fc = Net(8), nn.Linear(8, 3)
        x = torch.randn(4, 8)
        opt = torch.optim.SGD(net.parameters(), lr=0.1)
        data = TensorDataset(x, x)
        n = x.sum().item()
    """

    def after(self, code: str) -> Report:
        start = textwrap.dedent(self.START)
        return report(start + textwrap.dedent(code).strip("\n") + "\n")

    def test_misuses(self):
        for code, message in [
            ("fc.view(5, 10)", "`fc` is a `Linear`, which has no `view` (arrays have one)"),
            ("net.shape", "`net` is a `Net`, which has no `shape`"),
            ("net.fc.shape", "`net.fc` is a `Linear`, which has no `shape`"),
            ("x.parameters()", "`x` is an array, which has no `parameters`"),
            ("n.sum()", "`n` is a number, which has no `sum`"),
            ("opt.backward()", "`opt` is a `SGD`, which has no `backward`"),
            ("'abc'.view(3)", "is a string, which has no `view`"),
            ("[x, x].mean()", "is a list, which has no `mean`"),
            ("(x, x).mean()", "is a tuple, which has no `mean`"),
            ("range.view(3)", "`range` is a class, which has no `view`"),
            ("len.shape", "`len` is a function, which has no `shape`"),
            ("torch.view(x, 32)", "has no `torch.view` (arrays have one)"),
            ("from torch.nn import Dens", "has no `torch.nn.Dens`"),
            ("math.foo(3)", "has no `math.foo`"),
            ("x(3)", "`x` is an array, so it can't be called"),
            ("n(3)", "`n` is a number, so it can't be called"),
            ("nn(3)", "`nn` is a Python module, so it can't be called"),
            ("x.shape(0)", "`x.shape` is a shape, so it can't be called"),
            ("opt(x)", "`opt` is a `SGD`, so it can't be called"),
            ("range[3]", "`range` is a class, so it can't be indexed"),
            ("fc[0]", "`fc` is a `Linear`, so it can't be indexed"),
            ("n[0]", "`n` is a number, so it can't be indexed"),
            ("x[fc]", "`fc` is a `Linear`, so it can't be an index"),
            ("'abc'[:, 1]", "is a string, so it has only one index"),
            ("x + fc", "`fc` is a `Linear`, so `+` can't be used on it"),
            ("x += torch", "`torch` is a Python module, so `+=` can't be used on it"),
            ("x * x.sum", "`x.sum` is a function, so `*` can't be used on it"),
            ("x * None", "`None` is None, so `*` can't be used on it"),
            ("for a in n:\n    pass", "`n` is a number, so it can't be looped over"),
            ("[a for a in fc]", "`fc` is a `Linear`, so it can't be looped over"),
            ("len(net)", "`net` is a `Net`, which has no length"),
            ("range(net)", "`range` takes ints, and `net`"),
            ("enumerate(3)", "`3` is a number, which can't be looped over"),
            ("F.relu(net)", "`F.relu` takes an array here, and `net` is a `Net`"),
            ("F.relu([x, x])", "`F.relu` takes an array here, and `[x, x]` is a list"),
            ("net(fc)", "`forward` takes an array for `x`, and `fc` is a `Linear`"),
            ("fc(range)", "`fc` takes an array here, and `range` is a class"),
            ("torch.randn(net)", "`torch.randn` takes an int here, and `net` is a `Net`"),
            ("nn.Linear(3, nn)", "`nn.Linear` takes an int here, and `nn` is a Python module"),
            ("Net()", "`Net()`: missing argument `d`"),
            ("Net(8, 3, 4)", "`Net(8, 3, 4)`: too many positional arguments"),
            ("Net(8, outs=3)", "unexpected keyword argument `outs`"),
            ("net(x, x)", "`net(x, x)`: too many positional arguments"),
            ("a, b = None", "is None, so it can't be unpacked"),
            ("a, b = (x, x, x)", "2 names for a tuple of 3"),
        ]:
            with self.subTest(code):
                r = self.after(code)
                self.assertEqual(len(r.errors), 1, r.errors)
                self.assertIn(message, r.errors[0])
                self.assertFalse([m for m in r.notes if "not checked" in m])

    def test_kinds_that_change(self):
        """A kind is known only where it's certain."""
        for code in [
            "y = fc if n > 3 else x\ny.view(32)",
            "y = None\nif n > 3:\n    y = x\nif y is not None:\n    y.view(32)",
            "y = None\nfor i in range(3):\n    if y:\n        y.view(32)\n    y = x",
            "y = 0\nfor i in range(3):\n    y = y + x\ny.view(32)",
            "y = None\nfor i in range(9):\n    y = x\n    if i > 3:\n        break\ny.view(32)",
            "y = 1\nwhile n > 3:\n    if n > 5:\n        y = x\n        continue\ny.view(32)",
            "y = 1\ntry:\n    y = x\nfinally:\n    y.view(32)",
            "import pytest\nwith pytest.raises(TypeError):\n    x(3)",
            "if hasattr(torch, 'view'):\n    torch.view(x)",
            "x.extra = 3\nx.extra",
            "setattr(net, 'shape', 3)\nnet.shape",
            "out = x.topk(2, dim=1)\nout.indices.view(8)",
            "for a, b in DataLoader(data, 2):\n    a.view(-1)",
            "def f(y):\n    if isinstance(y, nn.Module):\n        return y(x)\n    return y.view(32)\nf(x)",
            "def f(y, how):\n    if how == 'net':\n        return y(x)\n    return y.view(32)\nf(x, 'x')",
            "def f(y=None):\n    global m\n    m = y\nm = None\nf(x)\nm.view(32)",
            "def f(*args, **kwargs):\n    return args\nf(1, 2, a=3)",
            "layers = nn.ModuleDict({'a': fc})\nlayers.a(x)\nlayers['a'](x)",
            "[a for a in nn.Sequential(fc, fc)]\nlen(nn.Sequential(fc))",
            "y = nn.LayerNorm(x.shape)(x)\ny.view(32)",
            "x = [x, x]\nx = torch.stack(x)\nx.view(64)",
        ]:
            with self.subTest(code):
                self.assertEqual(self.after(code).errors, [])

    def test_calls(self):
        """A function is gone through for each call."""
        train = (
            "def train(m, y, how='a'):\n    if how == 'b':\n        y = m\n    return m(y).sum()"
        )
        for call, message in [
            ("train(net, x)", None),
            ("train(x, net)", "in train: `m` is an array, so it can't be called"),
            ("train(net, x, 'b')", "`forward` takes an array for `x`, and `y` is a `Net`"),
            ("train(net, x).parameters()", "is an array, which has no `parameters`"),
        ]:
            with self.subTest(call):
                r = self.after(train + "\n" + call)
                self.assertEqual(len(r.errors), 0 if message is None else 1, r.errors)
                if message is not None:
                    self.assertIn(message, r.errors[0])
        # one that returns nothing
        r = self.after("def show(y):\n    print(y.shape)\nz = show(x)\nz.view(32)")
        self.assertIn("`z` is None, which has no `view`", r.errors[0])
        # what isn't an error for every subclass isn't one
        r = self.after("""
            class Base(nn.Module):
                def run(self, x):
                    return self.step(x).view(3)

                def step(self, x):
                    pass
        """)
        self.assertEqual(r.errors, [])


class SameMasks(Checks):
    """x[mask] and y[mask] have as many rows, while the mask is the same (see masks.py)."""

    F = """
        def flip(a: Bool[Tensor, "k"]) -> None:
            a[0] = ~a[0]

        def flips(a: Bool[Tensor, "k"]) -> None:
            flip(a)

        def look(a: Bool[Tensor, "k"]) -> Int[Tensor, ""]:
            return a.sum()

        def f(x: Float[Tensor, "n d"], y: Float[Tensor, "n d"], i: Int[Tensor, "n"],
              m: Bool[Tensor, "n"], k: Bool[Tensor, "n"]) -> Float[Tensor, ""]:
            {}
            return s
    """

    def body(self, code: str) -> str:
        return textwrap.dedent(self.F).replace("{}", "\n    ".join(code.split("; ")))

    def passes(self, source: str) -> None:
        self.assertEqual(report(source).errors, [])  # whatever it requires

    # each of these was run in PyTorch, with random sizes and masks
    def test_right(self):
        for code in [
            "s = (x[m] - y[m]).sum()", "a = x[m]; s = (a - y[m]).sum()",
            "s = (x[i != 0] - y[i != 0]).sum()", "s = (x[~m] - y[~m]).sum()",
            "s = (x.T[:, m] - y.T[..., m]).sum()", "s = (x[m, :] - y[m]).sum()",
            "s = (y[m, None] - x[m, None]).sum()", "s = x[m, i[m] % 1].sum()",
            "y = y.clone(); y[m] = x[m]; y[m] = x[m] * 2; y[~m] = 0.0; y[m] = x[0]; s = y.sum()",
            "y = y.clone(); y[y > 0] = y[y > 0] * 2; s = y.sum()",
            "a = x[m]; y = y.clone(); y[0] = 0; s = (a - y[m]).sum()",
            "a = x[m]; look(m); s = (a - y[m]).sum()",
            "a = x[m]\n    if x.sum() > 0:\n        a = a - y[m]\n    s = a.sum()",
            "s = x.sum()\n    for j in range(3):\n        m = m & (x[:, 0] > j)\n"
            "        s = s + (x[m] - y[m]).sum()",
        ]:  # fmt: skip
            with self.subTest(code):
                self.passes(self.body(code))

    def test_changed(self):
        for change in [
            "m = ~m", "m[0] = True", "m &= k", "m.logical_not_()", "flip(m)", "flips(m)",
            "v = m.view(-1); v[0] = True", "m, a = k, a * 2", "torch.logical_not(k, out=m)",
            "if x.sum() > 0:\n        m[0] = True", "for j in range(3):\n        m = y[:, 0] > j",
        ]:  # fmt: skip
            with self.subTest(change):
                self.rejects(self.body(f"a = x[m]; {change}; s = (a - y[m]).sum()"), "in f")
        for code in [
            "s = (x[m] - y[k]).sum()", "s = (x[m] - y[~m]).sum() + x[~m].sum() + y[m].sum()",
            "a = y[x[:, 0] > 0]; x[0] = 1.0; s = (a - y[x[:, 0] > 0]).sum()",
            "s = (x[torch.rand(x.shape[0]) > 0.5] - y[torch.rand(x.shape[0]) > 0.5]).sum()",
            "a = x[m]; s = a.sum()\n    for j in range(3):\n        s = s + (a - y[m]).sum()\n"
            "        m[j] = ~m[j]",
            "y[m] = x; s = y.sum()", "y[m] = x[k]; s = y.sum()",
        ]:  # fmt: skip
            with self.subTest(code):
                self.rejects(self.body(code), "in f")

    def test_dtypes_in_loops(self):
        """A mask or positions that a loop assigns are still that, if each one is."""
        f = "s = x.sum()\n    for j in range(3):\n        s = s + x[i % 1].sum()\n        {}"
        self.passes(self.body(f.format("i = i + 1")))
        self.passes(self.body(f.format("i += 1")))
        self.rejects(self.body(f.format("i = i / 2")), "known to hold ints")
        self.rejects(self.body(f.format("i, k = k, i")), "known to hold ints")

    def test_values_and_indices(self):
        f = """
            def f(x: Float[Tensor, "n 5"]) -> Float[Tensor, "{}"]:
                best = x.topk(2)
                return {}
        """
        self.accepts(f.format("n", "x.max(dim=1).values"))
        self.accepts(f.format("n 5", "x[x.max(dim=1).indices % 1]"))
        self.accepts(f.format("n 2", "best.values + x.gather(1, best.indices)"))
        self.rejects(f.format("n", "x.max(dim=0).values"), "expected n, got 5")

    def test_norm(self):
        f = """
            def f(x: Float[Tensor, "n d 5"]) -> Float[Tensor, "{}"]:
                return {}
        """
        for shape, value in [
            ("n d", "x.norm(dim=-1)"), ("n d", "x.norm(2, -1)"), ("", "x.norm()"), ("", "x.norm(1)"),
            ("n d 1", "torch.norm(x, 2, -1, True)"), ("n", "x.norm(dim=(1, 2))"),
            ("n 1 1", "x.norm(2, (1, 2), keepdim=True)"), ("n d", "torch.linalg.norm(x, dim=-1)"),
            ("n", "torch.linalg.vector_norm(x, dim=(1, 2), ord=1)"), ("", "torch.linalg.norm(x)"),
        ]:  # fmt: skip
            with self.subTest(value):
                self.accepts(f.format(shape, value))
                self.rejects(f.format("5 " + shape, value), "return value")


class ArrayDtypes(Checks):
    """What an array's elements are, and what PyTorch refuses (see elements.py)."""

    START = """
        net, emb = nn.Linear(8, 3), nn.Embedding(9, 8)
        x = torch.randn(4, 8)
        y = torch.randint(0, 3, (4,))
        mask = x > 0
        ids = torch.arange(4)
        d = x.double()
    """

    def after(self, code: str) -> Report:
        return report(textwrap.dedent(self.START) + "\n".join(code.split("; ")) + "\n")

    # each of these was run in PyTorch
    def test_refused(self):
        for code, message in [
            ("y.mean()", "`mean` takes an array of floats, and `y` is an array of int64"),
            ("(net(x).argmax(1) == y).mean()", "is an array of bools"),
            ("F.softmax(y, dim=0)", "`softmax` takes an array of floats"),
            ("nn.GELU()(ids)", "a `GELU` takes an array of floats"),
            ("torch.relu(mask)", "`relu` takes an array of ints or floats"),
            ("ids.std()", "`std` takes an array of floats"),
            ("torch.linalg.norm(ids)", "`norm` takes an array of floats"),
            ("net(ids[None].expand(8, 4).T)", "a `Linear` takes floats"),
            ("net(d)", "the weights of a `Linear` are float32, and `d` is an array of float64"),
            ("nn.Sequential(net, nn.ReLU())(d)", "the weights of a `Linear` are float32"),
            ("emb(x)", "an `Embedding` takes int64, and `x` is an array of float32"),
            ("v, i = x.topk(2); emb(v)", "an `Embedding` takes int64"),
            ("x @ d.T", "`@` takes arrays of one dtype: `x` is an array of float32"),
            ("torch.matmul(x, d.T)", "`matmul` takes arrays of one dtype"),
            ("torch.einsum('ij,kj->ik', x, d)", "`einsum` takes arrays of one dtype"),
            ("1 - mask", "`-` doesn't take bools"),
            ("-mask", "`-` doesn't take bools"),
            ("~x", "`~` takes bools or ints"),
            ("mask & x", "`&` takes bools or ints, and `x` is an array of float32"),
            ("x[y / 2]", "an index has ints or bools"),
            ("y /= 2", "`/=` can't change `y`, an array of int64, to one of float32"),
            ("y += 0.5", "`+=` can't change `y`"),
            ("x.gather(1, x[:, :1])", "`gather` takes int64 for `index`"),
            ("x.masked_fill(mask.long(), 0)", "`masked_fill` takes bools for `mask`"),
            ("torch.where(mask.int(), x, 0.0)", "`where` takes bools for `condition`"),
            ("F.one_hot(y.int(), 3)", "`one_hot` takes int64 for `input`"),
            ("F.cross_entropy(net(x), y.int())", "`cross_entropy` takes int64 for `target`"),
            ("nn.CrossEntropyLoss()(net(x), y.int())", "takes int64 for `target`"),
            ("nn.BCEWithLogitsLoss()(x, mask.long())", "takes floats for `target`"),
            ("F.mse_loss(ids, y)", "`mse_loss` takes floats"),
            ("y.sum().backward()", "only floats have gradients"),
            ("torch.zeros_like(ids).mean()", "is an array of int64"),
            ("torch.tensor([1, 2]).mean()", "is an array of int64"),
            ("torch.stack([y for _ in range(3)]).mean()", "is an array of int64"),
            ("x.max(dim=1).indices.mean()", "is an array of int64"),
            ("x.to(torch.long).mean()", "is an array of int64"),
            ("ids.to(y).mean()", "is an array of int64"),
        ]:
            with self.subTest(code):
                r = self.after(code)
                self.assertEqual(len(r.errors), 1, r.errors)
                self.assertIn(message, r.errors[0])

    def test_right(self):
        for code in [
            "y.float().mean()", "emb(y // 2)", "x[mask]", "mask & (x > 1)", "(~mask).sum()",
            "net(d.float())", "net(d.to(x))", "F.softmax(y, dim=0, dtype=torch.float32)",
            "torch.mean(ids, dtype=torch.float32)", "torch.arange(0, 10, 2.5).mean()",
            "(ids * 0.5).mean()", "(ids / 2).mean()", "x += ids[0]", "F.mse_loss(x[:, 0], y)",
            "torch.where(mask, x, 0.0).mean()", "v, i = x.max(1); emb(i); v.mean()",
            "torch.cat([ids, x[:, 0]]).mean()", "torch.eye(4)[y].mean()", "torch.sigmoid(ids).mean()",
            "net = net.double(); net(d)", "with torch.autocast('cpu'):\n    x @ d.T",
            "ids = ids if x.sum() > 0 else x[:, 0]; ids.mean()",
            "ids = ids.to(torch.float if x.sum() > 0 else torch.long); ids.mean()",
            "F.cross_entropy(net(x), F.one_hot(y, 3).float())",
            "nn.CrossEntropyLoss()(net(x), net(x).softmax(-1))",
            "F.cross_entropy(net(x), net(x).softmax(-1), reduction='none').view(4)",
        ]:  # fmt: skip
            with self.subTest(code):
                self.assertEqual(self.after(code).errors, [])
        r = report(
            "torch.set_default_dtype(torch.float64)\nnn.Linear(3, 4)(torch.ones(3).double())"
        )
        self.assertEqual(r.errors, [])

    def test_annotations(self):
        f = """
            def f(x: {a}[Tensor, "n"]) -> Float[Tensor, ""]:
                return x.mean()

            def g(x: Float[Tensor, "n"], i: Int[Tensor, "n"]) -> Float[Tensor, ""]:
                return f({x})
        """
        self.accepts(f.format(a="Float", x="x"))
        self.rejects(f.format(a="Int", x="i"), "in f: `mean` takes an array of floats")
        self.rejects(f.format(a="Float", x="i"), "`f` takes an array of floats for `x`")

    def test_probabilities(self):
        """cross_entropy with a target of floats, which has the input's shape."""
        f = """
            def f(x: Float[Tensor, "n c"], y: Float[Tensor, "{y}"]) -> Float[Tensor, "{out}"]:
                assert x.shape[1] >= 1
                return F.cross_entropy(x, y{more})
        """
        self.accepts(f.format(y="n c", out="", more=""), {})
        self.accepts(f.format(y="n c", out="n", more=", reduction='none'"), {})
        self.rejects(f.format(y="n", out="", more=""), "with a target of floats")


class ConditionsOfArrays(Checks):
    def test_asserts(self):
        f = """
            def f(x: Int[Tensor, "b t"], n: int) -> Int[Tensor, "b t"]:
                assert {test}
                return x
        """
        self.accepts(f.format(test="(x <= n).all()"))
        for test in ["x.max() < n", "x.min().item() >= 0 and n > 3"]:
            with self.subTest(test):
                self.accepts(f.format(test=test), {"f": ["b >= 1", "t >= 1"]})
        for test in ["x <= n", "x", "n > 3 and x > 2", "x % 2 == 0"]:
            with self.subTest(test):
                self.rejects(f.format(test=test), "a condition must be a single value")


class ModuleInit(Checks):
    def test_super(self):
        net = """
            class Net(nn.Module):
                def __init__(self, d: int):
                    {first}
                    self.layer = nn.Linear(d, d)

                def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                    return self.layer(x)
        """
        self.accepts(net.format(first="super().__init__()"), {"Net.__init__": ["d >= 0"]})
        self.rejects(net.format(first="self.d = d"), "only be assigned after `super().__init__()`")


class TopLevel(Checks):
    """Code at the top level of a file."""

    HEAD = """
        class Net(nn.Module):
            def __init__(self, d: int, out: int):
                super().__init__()
                self.layer = nn.Linear(d, out)

            def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n out"]:
                assert x.size(0) > 0
                return self.layer(x)
    """
    INIT = {"Net.__init__": ["d >= 0", "out >= 0"]}

    def report(self, code):
        return report(textwrap.dedent(self.HEAD) + textwrap.dedent(code))

    def runs(self, code, skipped=None):
        """Whether code checks, but for the lines that a note says are skipped."""
        r = self.report(code)
        self.assertEqual(r.errors, [])
        self.assertTrue(r.top_level)
        notes = [n for n in r.notes if "not checked" in n]
        self.assertEqual(len(notes), 0 if skipped is None else 1, notes)
        for text in skipped or []:
            self.assertIn(text, notes[0])

    def fails(self, code, *messages):
        r = self.report(code)
        self.assertEqual(len(r.errors), 1, r.errors)
        for m in ["in the top level", *messages]:
            self.assertIn(m, r.errors[0])

    def test_scripts(self):
        self.runs("""
            net = Net(8, 3)
            opt = torch.optim.SGD(net.parameters(), lr=0.1)
            for step in range(100):
                x = torch.randn(4, 8)
                loss = F.cross_entropy(net(x), torch.randint(0, 3, (4,)))
                opt.zero_grad(); loss.backward(); opt.step()
            if __name__ == "__main__":
                assert net(torch.randn(2, 8)).shape == (2, 3)
        """)
        for wrong in [
            "net(torch.randn(4, 9))", "net(torch.randn(8))", "y = net(torch.randn(4, 8)).view(5, 3)",
            "if __name__ == '__main__':\n    print(net(torch.randn(4, 9)))",
            "for i in range(3):\n    x = torch.randn(4, 8 + i)\n    x = net(x)",
            "with torch.no_grad():\n    x = net(torch.randn(4, 9))",
        ]:  # fmt: skip
            with self.subTest(wrong):
                self.fails("net = Net(8, 3)\n" + wrong)

    def test_what_is_skipped(self):
        reason = "no stub for `unknown.thing`"
        self.runs(
            "import unknown\nx = unknown.thing()\ny = x + 1\nz = 2 * y\nk = 3",
            [reason, "lines 20-22"],
        )
        # an error in the rest is one all the same
        for before in ["x = unknown.thing()", "for a in unknown.thing():\n    b = a", "while True:\n    break",
                       "try:\n    a = 1\nexcept ValueError:\n    a = 2"]:  # fmt: skip
            with self.subTest(before):
                self.fails(f"import unknown\n{before}\nn = Net(8, 3)(torch.randn(4, 9))", "got 9")
        # what only the core finds that it can't follow
        self.runs("xs = [a for a in range(3)]\nk = 3", ["only an array can be in a list"])
        self.runs("import sys\nn = 12\nif n % 5:\n    sys.exit()\nx = torch.zeros(n).view(5, -1)")
        # within a loop, and an `if`
        self.fails(
            """
            import unknown
            net = Net(8, 3)
            total = 0.0
            for i in range(3):
                total += unknown.thing()
                if i > 1:
                    unknown.log(total)
                    net(torch.randn(i, 9))
            """,
            "got 9",
        )

    def test_what_is_not_known_then(self):
        for code in [
            # a new value, or what may have changed
            "net = Net(8, 3)\nnet = unknown.thing(net)\nnet(torch.randn(4, 9))",
            "net = Net(8, 3)\nunknown.thing(net)\nnet(torch.randn(4, 9))",
            "net = Net(8, 3)\nnet.layer = nn.Linear(9, 3)\nnet(torch.randn(4, 9))",
            "net = Net(8, 3)\nm = net\nm.layer = nn.Linear(9, 3)\nnet(torch.randn(4, 9))",
            "n = 8\nif unknown.thing():\n    n = unknown.thing()\nNet(8, 3)(torch.randn(4, n))",
            "n = 8\nexec('n = 9')\nNet(9, 3)(torch.randn(4, n))",
            "n = 8\nfor i in range(3):\n    n = unknown.thing()\nNet(9, 3)(torch.randn(4, n))",
            # how often the loop runs isn't known
            "x = torch.zeros(1, 3)\nfor i in range(3):\n    if unknown.thing():\n        break\n"
            "    x = torch.cat([x, x[:1]])\nx.view(2, 3)",
        ]:
            with self.subTest(code):
                self.runs("import unknown\n" + code, ["not checked"])

    def test_several_errors(self):
        r = self.report("""
            net = Net(8, 3)
            x = net(torch.randn(4, 9))
            y = x + 1
            z = net(torch.randn(4, 8))
            z = z.view(5, 3)
            assert net.layer.in_features == 9
            w = z + later
        """)
        lines = [e.split("snippet.py:")[1].split(" in the top level")[0] for e in r.errors]
        self.assertEqual(len(r.errors), 4, lines)

    def test_mistakes(self):
        for code, message in [
            ("net = Net(8)", "missing argument `out`"),
            ("net = Net(8, 3, 4)", "too many positional arguments"),
            ("net = Net(8, 3)\nopt = torch.optim.SGD(net.parameters(), rate=1)", "`rate`"),
            ("x = y + 1\ny = 2", "`y` isn't defined before this"),
            ("import unknown\nx = unknown.thing(z)", "`z` isn't defined before this"),
            ("total += 1", "`total` isn't defined before this"),
            ("print(max(a for a in range(3)))\nprint(a)", "`a` isn't defined before this"),
        ]:
            with self.subTest(code):
                self.fails(code, message)

    def test_defined(self):
        for code in [
            "xs = [a for a in range(3)]", "f = lambda a: a + later\nlater = 2", "print(__file__)",
            "for i in range(3):\n    k = i\nprint(k)", "import os.path\nos.getcwd()",
            "from math import *\nx = floor(3.5)", "import unknown as u\nu.thing()",
            "with open('x') as f:\n    f.read()", "try:\n    import a\nexcept E as e:\n    print(e)",
            "global q\nq = 1", "a, (b, c) = 1, (2, 3)\nprint(a, b, c)", "(n := 3)\nprint(n)",
            "x = a.b if (a := Net) else 1", "x: Later = 1\nLater = int", "x = -9223372036854775808", "x = 12575618088224702339", "VALUES = 1, 2\nx = torch.tensor(VALUES)",
        ]:  # fmt: skip
            with self.subTest(code):
                self.assertEqual(self.report(code).errors, [])

    def test_constants(self):
        f = """
            {constant}

            def f(x: Float[Tensor, "n 8"]) -> Float[Tensor, "n 4"]:
                {line}
                return x[:, :width]
        """
        for constant in ["width = 4", "d = 8\nwidth = d // 2", "width: int = 2 + 2"]:
            with self.subTest(constant):
                self.accepts(f.format(constant=constant.replace("\n", "\n" + " " * 12), line=""))
        for constant, line in [
            ("width = 5", ""), ("width = 4; width = 5", ""), ("width = 4", "width = 5"),
            ("if f:\n                width = 4", ""), ("width = 4; exec('width = 5')", ""),
            ("width = 4\n            def g():\n                global width\n                width = 5", ""),
        ]:  # fmt: skip
            with self.subTest(constant, line=line):
                self.rejects(f.format(constant=constant, line=line), "in f")

    def test_counted_parameters(self):
        """How many parameters a module has isn't known, and not 0."""
        count = "net = Net(8, 3)\nn = sum(p.numel() for p in net.parameters())\n"
        self.fails(count + "if n > 5:\n    net(torch.randn(4, 9))", "expected d = 8, got 9")
        self.fails(count + "torch.zeros(n).view(0, 2)", "view")

    def test_reused_names(self):
        """A name that each iteration assigns first, and nothing reads later."""
        f = """
            def f(x: Float[Tensor, "n 3"], k: int) -> Float[Tensor, "n 3"]:
                y = x.sum(0)
                for i in range(k):
                    {body}
                {after}
                return x
        """
        for body, after in [
            ("y = x.T", ""), ("y = x.T; z = y @ x", ""), ("y = x.T", "y = x"),
            ("for j in range(2): y = x.T", "y = x"),
        ]:  # fmt: skip
            with self.subTest(body, after=after):
                self.accepts(f.format(body=body, after=after))
        for body, after in [
            ("y = x.T", "z = y"), ("z = y; y = x.T", ""), ("y = y @ x.T", ""),
            ("for j in range(2): y = x.T", "y = y + 1"),
        ]:  # fmt: skip
            with self.subTest(body, after=after):
                self.rejects(f.format(body=body, after=after), "in f")

    ARGS = """
            import argparse
            parser = argparse.ArgumentParser()
            parser.add_argument("-w", "--d-in", type=int, default=8)
            parser.add_argument("--out", default="3", type=int)
            parser.add_argument("--resume", default=None)
            parser.add_argument("--big", action="store_true")
            args = parser.parse_args()
            net = Net(args.d_in, args.out)
    """

    def test_arguments(self):
        def code(line, head=self.ARGS):
            return head.rstrip() + "\n" + "".join(f"            {x}\n" for x in line.split("\n"))

        for line in [
            "net(torch.randn(4, 8)).view(4, 3)",
            "print(args)\nnet(torch.randn(4, args.d_in))",
            "if args.resume is not None:\n    print(torch.load(args.resume))\nnet(torch.randn(4, 8))",
            "try:\n    print(args.other)\nexcept AttributeError:\n    pass",
        ]:
            with self.subTest(line):
                r = self.report(code(line))
                self.assertEqual(r.errors, [])
                self.assertIn("checked with the default of each argument", str(r.notes))
        for line, message in [
            ("net(torch.randn(4, 9))", "expected d = 8, got 9"),
            ("if args.big:\n    net(torch.randn(4, 9))", "expected d = 8, got 9"),
            ("if not args.big:\n    net(torch.randn(4, 9))", "expected d = 8, got 9"),
            ("if args.resume:\n    net(torch.randn(4, 9))", "expected d = 8, got 9"),
            ("if args.resume is None:\n    net(torch.randn(4, 9))", "expected d = 8, got 9"),
            ("print(args.outt)", "`args` has no argument `outt`"),
        ]:
            with self.subTest(line):
                self.fails(code(line), message)
        # what the default is, or which arguments there are, isn't known here
        for old, new in [
            ("args = parser.parse_args()", "args = parser.parse_args(['--d-in', '9'])"),
            ("net = Net", "args.d_in = 9; net = Net"),
            ("net = Net", "setattr(args, 'd_in', 9); net = Net"),
            ("args = parser", "parser.set_defaults(d_in=9 if net else 9); args = parser"),
            ("args = parser", "change(parser); args = parser"),
            ("args = parser", "parser.add_argument(*names); args = parser"),
        ]:
            with self.subTest(new):
                r = self.report(code("net(torch.randn(4, 9))", self.ARGS.replace(old, new)))
                self.assertFalse([e for e in r.errors if "expected d" in e], r.errors)
                self.assertFalse([e for e in r.errors if "no argument" in e], r.errors)

    def test_main(self):
        f = """
            def main({params}):
                x = torch.randn(4, {size})
                net = Net(8, 3)
                net(x)

            if __name__ == "__main__":
                {call}
        """
        for params, call in [
            ("", "main()"),
            ("k=8", "main()"),
            ("k", "main(8)"),
            ("k", "main(k=8)"),
        ]:
            with self.subTest(params, call=call):
                size = "k" if params else "8"
                self.runs(f.format(params=params, size=size, call=call))
                self.fails(f.format(params=params, size=size + " + 1", call=call), "expected d = 8")
        # its own names aren't the file's
        self.fails(
            """
            def main():
                net = Net(9, 3)
                net(torch.randn(4, 8))

            net = Net(8, 3)
            net(torch.randn(4, 8))
            main()
        """,
            "expected d = 9, got 8",
        )

    LOADER = """
            from torch.utils.data import DataLoader, Subset, TensorDataset, random_split
            net = Net(8, 3)
            data = TensorDataset(torch.randn(100, 8), torch.randint(0, 3, (100,)))
    """

    def test_loaders(self):
        def code(lines):
            return (
                self.LOADER.rstrip()
                + "\n"
                + "".join(f"            {x}\n" for x in lines.split("\n"))
            )

        for lines in [
            "for x, y in DataLoader(data, batch_size=7):\n    loss = F.cross_entropy(net(x), y)",
            "for x, y in DataLoader(data, batch_size=10):\n    net(x).view(10, 3)",
            "for x, y in DataLoader(data):\n    net(x).view(1, 3)",
            "for x, y in DataLoader(data, 7, drop_last=True):\n    net(x).view(7, 3)",
            "for i, (x, y) in enumerate(DataLoader(data, 7)):\n    net(x).view(x.size(0), 3)",
            "for batch in DataLoader(data, 7):\n    x, y = batch\n    F.cross_entropy(net(x), y)",
            "for batch in DataLoader(data, 7):\n    F.cross_entropy(net(batch[0]), batch[1])",
            "x, y = next(iter(DataLoader(data, 10)))\nassert x.shape == (10, 8)",
            "a, b = random_split(data, [90, 10])\nassert len(a) == 90\nassert len(data) == 100",
            "a, b = random_split(data, [0.9, 0.1])\nfor x, y in DataLoader(a, 5):\n    net(x)",
            "for x, y in DataLoader(Subset(data, [1, 2]), 5):\n    net(x)",
            "assert len(DataLoader(data, 7)) == 15\nassert len(DataLoader(data, 7, drop_last=True)) == 14",
            "x = torch.randn(9, 8)\nfor row in DataLoader(x, 5):\n    net(row)",
            # the dataset keeps the array that it was given
            "a = torch.randn(9, 8)\nd = TensorDataset(a)\na = a.T\nfor (x,) in DataLoader(d, 5):\n    net(x)",
        ]:  # fmt: skip
            with self.subTest(lines):
                self.runs(code(lines))
        for lines, message in [
            ("for x, y in DataLoader(data, 7):\n    net(x).view(7, 3)", "view"),
            ("for x, y in DataLoader(data, 7):\n    net(x).view(x.size(0), 4)", "view"),
            ("for y, x in DataLoader(data, 7):\n    net(x)", "`x` is one of int64"),
            ("for x, in DataLoader(data, 7):\n    net(x)", "each batch has 2 arrays, and 1"),
            ("x, y = next(iter(DataLoader(data, 7)))\nnet(x.T)", "Net.forward"),
            ("d = TensorDataset(torch.randn(9, 8), torch.randn(8))", "n = 9 = m = 8"),
            ("a, b = random_split(data, [90, 11])", "sum_of_lengths = 101"),
            ("a, b, c = random_split(data, [90, 10])", "gives 2 parts here, not 3"),
            ("loader = DataLoader(data, batch_size=0)", "batch_size = 0 >= 1"),
            ("loader = DataLoader(data, batchsize=4)", "unexpected keyword argument `batchsize`"),
        ]:  # fmt: skip
            with self.subTest(lines):
                self.fails(code(lines), message)
        # what these give isn't known
        for line in [
            "DataLoader(data, 7, collate_fn=f)", "DataLoader(images, 7)", "data",
            "DataLoader(data, batch_size=None)",
        ]:  # fmt: skip
            with self.subTest(line):
                r = self.report(code(f"for x, y in {line}:\n    net(x.T)"))
                self.assertFalse([e for e in r.errors if "Net.forward" in e], r.errors)

    BLOCKS = """
            from torch.utils.data import DataLoader, Dataset

            class Blocks(Dataset):
                def __init__(self, data: Int[Tensor, "n"], size: int):
                    self.data = data
                    self.size = size

                def __len__(self):
                    return len(self.data) - self.size

                def __getitem__(self, i: int) -> Tuple[Int[Tensor, "size"], Int[Tensor, "size"]]:
                    x = self.data[i : i + self.size]
                    return x, self.data[i + 1 : i + 1 + self.size]

            class Rows(Dataset):
                def __init__(self, x: Float[Tensor, "n d"], y: Int[Tensor, "n"]):
                    self.x = x.float()
                    self.y = y

                def __len__(self) -> int:
                    return len(self.y)

                def __getitem__(self, i: int) -> Tuple[Float[Tensor, "d"], int]:
                    return self.x[i], i

            class Files(Dataset):
                def __init__(self, path, train=True):
                    self.files = open(path).readlines()

                def __len__(self) -> int:
                    return len(self.files)

                def __getitem__(self, i: int) -> Float[Tensor, "8"]:
                    return torch.load(self.files[i])

            net = Net(8, 3)
            blocks = Blocks(torch.arange(100), 8)
            rows = Rows(torch.randn(100, 8), torch.arange(100))
    """

    def test_datasets(self):
        def code(lines, old="", new=""):
            head = self.BLOCKS.rstrip()
            self.assertIn(old, head)
            return head.replace(old, new) + "".join(f"\n            {x}" for x in lines.split("\n"))

        for lines in [
            "assert len(blocks) == 92\nassert len(rows) == 100",
            "for x, y in DataLoader(blocks, 7):\n    assert x.shape == (x.size(0), 8)",
            "for x, y in DataLoader(rows, 10):\n    F.cross_entropy(net(x).view(10, 3), y)",
            "x, y = rows[3]\nnet(x.unsqueeze(0))",
            "for x in DataLoader(Files('names'), 7):\n    net(x)",
            "files = Files('names', train=False)\nfor x in DataLoader(files, 7):\n    net(x)",
            "print(len(DataLoader(rows, 7)))",
        ]:
            with self.subTest(lines):
                r = self.report(code(lines))
                self.assertEqual(r.errors, [])
                self.assertFalse([n for n in r.notes if "the top level" in n and "line" in n], r)
        loop = "for x, y in DataLoader({}, 7):\n    pass"
        for lines, old, new, message in [
            ("assert len(blocks) == 93", "", "", "this assert always fails"),
            ("for x, y in DataLoader(rows, 7):\n    net(x).view(7, 3)", "", "", "view"),
            ("for x, y in DataLoader(rows, 7):\n    net(x.T)", "", "", "Net.forward"),
            ("for x in DataLoader(Files('a'), 7):\n    net(x.T)", "", "", "Net.forward"),
            ("x, y = rows[3]\nnet(x.view(2, 5))", "", "", "view"),
            ("r = Rows(torch.randn(9, 8), torch.arange(8))", "", "", "expected x_n = 9, got 8"),
            # the last window has no next token
            (loop.format("blocks"), "- self.size", "- self.size + 1", "blocks[i] for each i in"),
            (loop.format("blocks"), "- self.size", "", "blocks[i] for each i in"),
        ]:
            with self.subTest(lines, new=new):
                self.fails(code(lines, old, new), message)
        for old, new, message in [
            ("return self.x[i], i", "return self.x, i", "in Rows.__getitem__"),
            ("return self.x[i], i", "return self.x[i], j", "`j` isn't defined"),
            ("return self.x[i], i", "return self.x[i + 1], i", "may be out of range"),
            ("x = self.data[i : i", "x = self.data[x : i", "`x` isn't defined"),
        ]:
            with self.subTest(new):
                r = self.report(code("", old, new))
                self.assertEqual(len(r.errors), 1, r.errors)
                self.assertIn(message, r.errors[0])

    def test_whole_argmax(self):
        self.accepts("""
            def f(x: Float[Tensor, "2 3"]) -> Tuple[Int[Tensor, ""], Int[Tensor, "2"]]:
                return x.argmax(), torch.argmax(x, 1)
        """)

    def test_after_a_loop(self):
        """What the last iteration leaves is known after a loop that runs."""
        f = """
            from torch.utils.data import DataLoader, TensorDataset

            net = Net(8, 3)
            data = TensorDataset(torch.randn(100, 8), torch.randint(0, 3, (100,)))
            loader = DataLoader(data, batch_size=30)

            def shape(x: Float[Tensor, "a b"], b: int) -> int:
                return 0

            {code}
        """

        def code(*lines):
            return f.format(code=("\n" + " " * 12).join(lines))

        batches = "for x, y in loader:"
        for lines, right, wrong in [
            ([batches, "    z = net(x)"], "shape(z, 3)", "shape(z, 4)"),
            ([batches, "    z = net(x)"], "net(x)", "net(z)"),
            (["for i, (x, y) in enumerate(loader):", "    pass"], "print(x[: i + 1])", "print(x[5, i, 0])"),
            (["for i in range(4):", "    z = torch.ones(2, i)"], "shape(z, 3)", "shape(z, 4)"),
            (["for i in range(1, 4):", "    pass"], "shape(torch.ones(2, i), 3)", "net(i)"),
            (["for i in range(3):", f"    {batches}", "        z = net(x)"], "shape(z, 3)", "net(z)"),
            (["z = 0", batches, "    z = net(x)"], "shape(z, 3)", "net(z)"),
            (["z = torch.ones(5)", batches, "    z = net(x)"], "shape(z, 3)", "net(z)"),
            (["z = None", batches, "    z = net(x)"], "shape(z, 3)", "net(z)"),
            (["z = torch.ones(5)", "for i in range(0):", "    z = 2"], "z.view(5)", "z.view(2)"),
            ([batches, "    z = net(x)", "    if len(x) < 9:", "        break"], "shape(z, 3)", "net(z)"),
            ([batches, "    if len(x) < 9:", "        z = x", "        break", "    z = 2 * x"], "net(z)", "shape(z, 3)"),
            (["for i in range(9):", "    z = torch.ones(2, i)", "    if len(data) > i:", "        break"], "z.view(i, 2)", "shape(z, 8)"),
            (["a = [torch.ones(2, 3) for _ in range(4)]", "for z in a:", "    pass"], "shape(z, 3)", "net(z)"),
            # x in the second loop is another one
            (["for i in range(0):", "    x = 1", batches, "    pass"], "net(x)", "shape(x, 3)"),
            (["for x in range(0):", "    pass"], "print(torch.stack([torch.ones(2) * x for x in range(3)]))", "net(torch.ones(2))"),
        ]:  # fmt: skip
            with self.subTest(lines):
                self.runs(code(*lines, right))
                self.fails(code(*lines, wrong))
        self.fails(
            code("for i in range(0):", "    z = 1", "print(z)"), "the loop never runs, so `z`"
        )
        inner = ["for i in range(3):", "    for j in range(i, i):", "        z = 1", "    print(j)"]
        self.fails(code(*inner), "the loop never runs, so `j`")
        # it's assumed to run if that isn't known
        part = "n = int(0.9 * len(data))"
        self.runs(code(part, "for i in range(n):", "    z = torch.ones(2, 3)", "shape(z, 3)"))
        # it was thought to be None in each iteration
        for test in ("z is not None", "z is None"):
            lines = ["z = None", batches, f"    if {test}:", "        net(z)", "    z = x"]
            self.runs(code(*lines), ["`z` is None before the loop"])

    def test_branches_that_differ(self):
        """An `if` may give a name two shapes, if what reads it takes both."""
        code = """
            x = torch.randn(4)
            for i in range(3):
                y = torch.ones(3)
                if x.sum() > i:
                    y = torch.ones(3, 1)
            {}
        """
        self.runs(code.format("print(x)"))
        self.runs(code.format("y.view(3)"))
        self.fails(code.format("(y + torch.ones(3)).view(3)"), "different shapes")

    def test_batches_by_hand(self):
        """Loops over range(0, n, batch_size), and x[i : i + batch_size] in them."""
        code = """
            from tqdm import tqdm, trange

            net = Net(8, 3)
            x, y = torch.randn(12, 8), torch.randint(0, 3, (12,))
            size = 4
            for i in range({}):
                xb, yb = x[i : i + size], y[i : i + size]
                {}
        """
        loss = "F.cross_entropy(net(xb), yb)"
        for over in ["0, 12, size", "0, len(x), 5", "8, -1, -4", "0, x.shape[0], size"]:
            self.runs(code.format(over, loss))
        self.runs(code.format("0, 12, size", "xb.view(4, 8)"))
        self.fails(code.format("0, 12, 5", "xb.view(5, 8)"), "not provable")
        self.fails(code.format("0, 14, size", "xb.view(4, 8)"), "not provable")
        self.fails(code.format("0, 12, size", "net(xb.T)"), "expected d = 8, got 4")
        self.fails(
            code.format("0, 12, size", "F.cross_entropy(net(xb), y[i : i + 3])"), "expected n = 4"
        )
        self.fails(code.format("0, 12, 0", loss), "a range can't have a step of 0")
        for over in [
            "for i in tqdm(range(0, 12, 4)):", "for i in trange(0, 12, 4):",
            "for i in tqdm(range(9), desc='x'):", "for k, i in enumerate(range(0, 12, 4)):",
            "for k, i in tqdm(enumerate(range(12))):", "for i in range(11, -1, -1):",
        ]:  # fmt: skip
            with self.subTest(over):
                body = f"""
                    from tqdm import tqdm, trange

                    x = torch.randn(12, 8)
                    {over}
                        y = x[i].view({{}})
                """
                self.runs(body.format(8))
                self.fails(body.format(9), "prod(A) = 8 = prod(B) = 9")

    def test_joined_batches(self):
        """What's made of each batch, joined, though the last batch may be smaller."""
        code = """
            from torch.utils.data import DataLoader, TensorDataset

            net = Net(8, 3)
            x = torch.randn(10, 8)
            outs = []
            {}
        """
        by_hand = "for i in range(0, 10, 4):\n                outs.append(net(x[i : i + 4]))"
        loader = "DataLoader(TensorDataset(x), batch_size=4)"
        loaded = f"for (xb,) in {loader}:\n                outs.append(net(xb))"
        for loop in [by_hand, loaded]:
            for after, right, wrong in [
                ("torch.cat(outs).view({})", "10, 3", "12, 3"),
                ("torch.cat(outs, dim=0).view({})", "10, 3", "3, 4, 3"),
                ("outs = torch.cat(outs); outs.argmax(1).view({})", "10", "12"),
                ("torch.cat(outs)[{}].view(3)", "9", "10"),
            ]:
                lines = "\n            ".join([loop, *after.split("; ")])
                with self.subTest(lines):
                    self.runs(code.format(lines.format(right)))
                    self.fails(code.format(lines.format(wrong)))
            # one that has a row for each batch
            each = loop.replace("))", ").mean(0, keepdim=True))")
            self.runs(code.format(each + "\n            torch.cat(outs).view(3, 3)"))
            self.fails(code.format(each + "\n            torch.cat(outs).view(10, 3)"))
        # with a `break` or an `if`, how many rows isn't known
        some = by_hand + "\n                if i > 5: break\n            y = torch.cat(outs)"
        self.runs(code.format(some + "\n            y.view(-1, 3); y.argmax(1)"))
        self.fails(code.format(some + "\n            y.view(10, 3)"), "not provable")
        # rows that a mask chooses, and a name that's used again
        masked = by_hand.replace("net(x[i : i + 4])", "x[i : i + 4][x[i : i + 4, 0] > 0]")
        again = "\n            torch.cat(outs).view(-1, 8)\n            outs = []\n            "
        self.runs(code.format(masked + again + by_hand + "\n            torch.cat(outs)[9]"))
        nothing = by_hand.replace("outs.append(net(x[i : i + 4]))", "net(x[i : i + 4])")
        self.fails(
            code.format(nothing + "\n            torch.cat(outs)"),
            "`torch.cat` needs an array, and nothing is added to `outs`",
        )
        both = "ys, zs = [], [x]; ys, zs = torch.cat(ys), torch.cat(zs)"
        self.fails(code.format("\n            ".join(both.split("; "))), "nothing is added to `ys`")
        self.runs(code.format("ys, zs = [], []\n            " + loaded.replace("outs", "ys")))
        # what else is done with a list needs arrays of one shape
        self.fails(code.format(by_hand + "\n            torch.stack(outs)"), "same shape")

    def test_batches_in_functions(self):
        """They're checked for any batch size."""
        code = """
            class Model(nn.Module):
                def __init__(self, d: int, c: int):
                    super().__init__()
                    self.lin = nn.Linear(d, c)

                def predict(self, x: Float[Tensor, "n d"], size: int) -> Float[Tensor, "{}"]:
                    outs = []
                    for i in range(0, len(x), size):
                        outs.append(self.lin(x[i : i + {}]))
                    return torch.cat(outs)

            model = Model(8, 3)
            model.predict(torch.randn(10, 8), {}).view(10, 3)
        """
        self.runs(code.format("n c", "size", 4))
        self.fails(code.format("n c", "size", 0))
        for wrong in [code.format("c n", "size", 4), code.format("n c", "size + 1", 4)]:
            self.assertIn("in Model.predict", self.report(wrong).errors[0])

    def test_values(self):
        """The largest value in an array of ints, where it's an index or a label."""
        code = """
            from torch.utils.data import DataLoader, TensorDataset

            emb = nn.Embedding(50, 3)
            x = torch.randint(0, 60, (4, 6))
            fits = torch.randint(0, 50, (4, 6))
            data = torch.randint(60, (100,))
            {}
        """
        for line in [
            "emb(fits)", "emb(x % 50)", "emb(x.clamp(max=49))", "emb(x[x < 50])", "emb(x - 10)",
            "emb(torch.arange(100)[:50])", "emb(torch.arange(50))", "x[x > 49] = 0; emb(x)",
            "y = x.view(-1); y.clamp_(max=49); emb(x)", "x -= 10; emb(x)", "x = fits; emb(x)",
            "assert x.max() < 50; emb(x)", "F.one_hot(x, 60)",
            "F.cross_entropy(torch.randn(100, 60), data)",
            "F.cross_entropy(torch.randn(100, 50), data, ignore_index=59)",
        ]:  # fmt: skip
            with self.subTest(line):
                self.runs(code.format("\n            ".join(line.split("; "))))
        for line in [
            "emb(x)", "emb(x.view(-1))", "emb(x[0])", "emb(x[:, :2].T.cpu())", "emb(fits + 1)",
            "emb(torch.arange(51))", "y = x.to('cpu').long(); emb(y)", "emb(torch.randperm(51))",
            "emb(torch.stack([x[0], x[1]]))", "emb(x[torch.randperm(4)])",
            "emb(torch.stack([data[i : i + 5] for i in range(3)]))",
            "a, b = x.cpu(), x.cpu(); emb(b)", "F.embedding(x, torch.randn(50, 3))",
            "F.one_hot(x, 59)", "F.cross_entropy(torch.randn(100, 59), data)",
            "nn.CrossEntropyLoss()(torch.randn(100, 59), data)",
            "F.nll_loss(torch.randn(100, 59), data)",
        ]:  # fmt: skip
            with self.subTest(line):
                self.fails(
                    code.format("\n            ".join(line.split("; "))), "this call can fail"
                )
        loader = "for (b,) in DataLoader(TensorDataset({}), batch_size=10): emb(b)"
        self.runs(code.format(loader.format("fits")))
        self.fails(code.format(loader.format("data")), "input.max() = 59 < num_embeddings = 50")

    def test_values_in_functions(self):
        """What a function needs of the values it's given, its callers check."""
        code = """
            class LM(nn.Module):
                def __init__(self, vocab: int, block: int):
                    super().__init__()
                    self.tok = nn.Embedding(vocab, 8)
                    self.pos = nn.Embedding(block, 8)

                def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "b t 8"]:
                    return self.tok(idx) + self.pos(torch.arange(idx.size(1)))

            class Outer(nn.Module):
                def __init__(self, n: int):
                    super().__init__()
                    self.lm = LM(2 * n, 16)

                def forward(self, idx: Int[Tensor, "b t"]) -> Float[Tensor, "t 8"]:
                    return self.lm(idx[:1])[0]

            lm = LM(50, 16)
            outer = Outer(25)
            {}
        """
        for line in [
            "lm(torch.randint(0, 50, (4, 16)))", "outer(torch.randint(0, 50, (4, 16)))",
            # not known, so nothing's said
            "lm(torch.randint(0, 99, (4, 16)) // 2)", "outer(torch.arange(100).view(10, 10))",
        ]:  # fmt: skip
            with self.subTest(line):
                self.runs(code.format(line))
        for line, why in [
            ("lm(torch.randint(0, 51, (4, 16)))", "needs idx.max() = 50 < vocab = 50"),
            ("outer(torch.randint(0, 51, (4, 16)))", "needs idx[...].max() = 50 < 2 * n = 50"),
            ("lm(torch.randint(0, 50, (4, 17)))", "asserts t - 1 = 16 < block = 16"),
            ("lm(torch.arange(60).view(10, 6))", "needs idx.max() = 59 < vocab = 50"),
        ]:
            with self.subTest(line):
                self.fails(code.format(line), why)
        # each of several mistakes is found, though a call that fails is left out
        wrong = ["lm(torch.ones(3))", "outer(torch.randint(51, (4, 9)))"]
        r = self.report(code.format("\n            ".join(wrong)))
        self.assertEqual(len(r.errors), 2, r.errors)

    def test_followed_calls(self):
        """Functions without annotations are checked where they're called."""
        f = """
            from torch.utils.data import DataLoader, TensorDataset

            {define}

            net = Net(8, 3)
            {call}
            print("done")
        """

        def code(define, call):
            pad = "\n" + " " * 12
            return f.format(define=define.replace("\n", pad), call=call.replace("\n", pad))

        step = "def step(net, x, y=None, *, k=1):\n    z = net(x)\n    return z.view(-1, 3 * k)"
        both = "def both(x):\n    y = x.T\n    return x, y"
        fit = (
            "def fit(net: nn.Module, loader: DataLoader, epochs: int = 2) -> None:\n"
            "    for _ in range(epochs):\n"
            "        for x, y in loader:\n"
            "            loss = F.cross_entropy(net(x), y)"
        )
        data = "data = TensorDataset(torch.randn(9, {}), torch.randint(0, 3, (9,)))\n"
        for define, call in [
            (step, "assert step(net, torch.randn(4, 8)).shape == (4, 3)"),
            (step, "z = torch.randn(5)\nstep(net, torch.randn(4, 8), k=2)\nz.view(5, 1)"),
            (step, "print(step(net, torch.randn(4, 8)).sum() / 2)"),
            (step, "for i in range(3):\n    step(net, x=torch.randn(4, 8))"),
            (both, "a, b = both(torch.randn(4, 8))\nnet(a)\nassert b.shape == (8, 4)"),
            (both, "torch.matmul(*both(torch.randn(4, 8)))"),
            (both, "a, b = both(torch.randn(4, 8))\nc, d = both(b)\nnet(a @ c @ d)"),
            (step + "\ndef two(m, x):\n    return step(m, x) @ x", "two(net, torch.randn(3, 8))"),
            (fit, data.format(8) + "fit(net, DataLoader(data, 4))"),
            ("def f(x):\n    return net(x)", "f(torch.randn(4, 8))"),
        ]:
            with self.subTest(define, call=call):
                self.runs(code(define, call))
        for define, call, where, message in [
            (step, "step(net, torch.randn(4, 9))", "step", "expected d = 8, got 9"),
            (step, "step(net, torch.randn(4, 8), k=5)", "step", "view"),
            (step, "step(net, torch.randn(4, 8)).view(5, 3)", "the top level", "view"),
            (step, "step(net, torch.randn(4, 8))\nstep(net, torch.randn(4, 9))", "step", "got 9"),
            (both, "a, b = both(torch.randn(4, 8))\nnet(b)", "the top level", "got 4"),
            ("def f(x):\n    return x", "f(net, 3)", "the top level", "too many positional"),
            (fit, data.format(7) + "fit(net, DataLoader(data, 4))", "fit", "got 7"),
            ("def f(x):\n    return net(y)", "f(torch.randn(4, 8))", "f", "`y` isn't defined"),
            ("def f(x):\n    z = z + x", "f(torch.randn(4, 8))", "f", "`z` isn't defined"),
        ]:
            with self.subTest(define, call=call):
                r = self.report(code(define, call))
                self.assertEqual(len(r.errors), 1, r.errors)
                self.assertIn(f"in {where}", r.errors[0])
                self.assertIn(message, r.errors[0])
                self.assertNotIn("@@", str(r.errors + r.notes))
        # these aren't followed, and what they give isn't known
        for define, call, message in [
            ("def f(x):\n    for i in range(3):\n        return i", "f(net)", "from inside a loop"),
            ("def f(x):\n    yield x", "f(net)", "it's a generator"),
            ("def f(x):\n    return f(x)", "f(net)", "it calls itself"),
            ("def f(*x):\n    return x", "f(net)", "`*` or `**` arguments"),
            ("def f(m: nn.Module, x):\n    m(x)", "net(torch.ones(1, 8))", "doesn't call it"),
        ]:
            with self.subTest(define):
                self.runs(code(define, call), [message] if "f(" in call else None)
        # one that returns early, and tests of what a call gives
        pick = (
            "def pick(x, how='mean', y=None):\n"
            "    if how == 'mean' and y is None:\n"
            "        return x.mean(dim=0)\n"
            "    elif how in ('sum', 'max'):\n"
            "        return x.sum(dim=1)\n"
            "    if y is not None:\n"
            "        with torch.no_grad():\n"
            "            return x @ y\n"
            "    raise ValueError(how)"
        )
        two = "def two(x, y=None):\n    if y is None:\n        return x, None\n    return x, x @ y"
        clip = "def clip(x):\n    if x.max() > 1:\n        return x / x.max()\n    return {}"
        late = "def late(x, go=False):\n    if not go:\n        return\n    x.view(99)"
        for define, right, wrong, where in [
            (pick, "pick(x).view(8)", "pick(x).view(4)", "the top level"),
            (pick, "pick(x, 'sum').view(4)", "pick(x, how='max').view(8)", "the top level"),
            (pick, "pick(x, y=x.T).view(4, 4)", "pick(x, y=x)", "pick"),
            (pick, "pick(x, y=x.T, how='')", "pick(x, 'min')", "pick"),
            (two, "a, b = two(x)\nnet(a)", "a, b = two(x)\na.view(5)", "the top level"),
            (two, "net(two(x)[0])", "two(x)[0].view(5)", "the top level"),
            (two, "a, b = two(x, x.T)\nb.view(4, 4)", "a, b = two(x, x)", "two"),
            (clip.format("x"), "net(clip(x))", "clip(x).view(5)", "the top level"),
            (clip.format("x"), "net(clip(x))", "clip(x.sum(dim=0)).view(4)", "the top level"),
            (late, "late(x)", "late(x, True)", "late"),
        ]:
            with self.subTest(define, right=right):
                self.runs(code(define, "x = torch.randn(4, 8)\n" + right + "\nprint(3)"))
                r = self.report(code(define, "x = torch.randn(4, 8)\n" + wrong))
                self.assertEqual(len(r.errors), 1, r.errors)
                self.assertIn(f"in {where}", r.errors[0])
        # a name that the file defines after the call
        r = self.report("""
            def f(x):
                if x.sum() > 0:
                    return z
                return x

            f(torch.ones(3))
            z = torch.ones(4)
        """)
        self.assertEqual(len(r.errors), 1, r.errors)
        self.assertIn("in f: `z` isn't defined before this", r.errors[0])
        # main's own names aren't the file's
        r = self.report("""
            def show(x):
                print(x.view(n, 2))

            def main():
                n = 2
                show(torch.randn(4))

            main()
        """)
        self.assertEqual(len(r.errors), 1, r.errors)
        self.assertIn("in show: `n` isn't defined before this: only `main` has it", r.errors[0])
