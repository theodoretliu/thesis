"""The PyTorch calls in calls.txt: each checks, and with another shape it doesn't."""

import unittest
from pathlib import Path

from tests.test_checks import report

ARRAYS = {
    "x": 'Float[Tensor, "4 6 8"]',
    "y": 'Float[Tensor, "4 6 8"]',
    "im": 'Float[Tensor, "2 3 16 16"]',
    "v": 'Float[Tensor, "10"]',
    "i": 'Int[Tensor, "4 6"]',
    "j": 'Int[Tensor, "10"]',
    "m": 'Bool[Tensor, "4 6"]',
    "m3": 'Bool[Tensor, "4 6 8"]',
}


def calls() -> "list[tuple[str, str]]":
    lines = (Path(__file__).parent / "calls.txt").read_text().splitlines()
    pairs = [x.split(":: ", 1) for x in lines if x and not x.startswith("#")]
    return [(shape.strip(), call) for shape, call in pairs]


def source(functions: "dict[str, tuple[str, str]]") -> str:
    params = ", ".join(f"{n}: {a}" for n, a in ARRAYS.items())
    return "import math\n" + "\n".join(
        f'def {name}({params}) -> Float[Tensor, "{shape}"]:\n    return {call}\n'
        for name, (shape, call) in functions.items()
    )


class Calls(unittest.TestCase):
    def test_known(self):
        r = report(source({f"f{k}": c for k, c in enumerate(calls())}))
        self.assertEqual(r.errors, [])
        self.assertEqual(len(r.passed), len(calls()))

    def test_other_shapes(self):
        """With a dim more, and with one that's larger."""
        wrong = {}
        for k, (shape, call) in enumerate(calls()):
            wrong[f"more{k}"] = (f"{shape} 7".strip(), call)
            if shape:
                *first, last = shape.split()
                wrong[f"larger{k}"] = (" ".join([*first, str(int(last) + 1)]), call)
        r = report(source(wrong))
        self.assertEqual({n: wrong[n] for n in r.passed}, {})


class Names(unittest.TestCase):
    """Other names for the same thing (aliases.py)."""

    def test_own_method(self):
        """A method of the file's own that has such a name is itself."""
        r = report("""
            class Net(nn.Module):
                def concat(self, x: Float[Tensor, "b n"], k: int) -> Float[Tensor, "b n"]:
                    return x + k

                def forward(self, x: Float[Tensor, "b n"]) -> Float[Tensor, "b n"]:
                    return self.concat(x, 2)
        """)
        self.assertEqual(r.errors, [])

    def test_norm_dims(self):
        for call, right in [
            ("x.norm(dim=(1, 2))", False),
            ("x.norm(dim=(1, 2, 3))", False),
            ("torch.norm(x, dim=(1, 2, 3))", False),
            ('x.norm("fro", dim=(1, 2, 3))', False),
            ("torch.linalg.norm(x, dim=(1, 2, 3))", False),
            ("x.norm(2, dim=(1, 2, 3))", True),
            ("x.norm(p=2, dim=(1, 2, 3))", True),
            ("torch.linalg.vector_norm(x, dim=(1, 2, 3))", True),
        ]:
            r = report(f"""
                def f(x: Float[Tensor, "2 3 4 5"]) -> Float[Tensor, "2"]:
                    return {call}
            """)
            with self.subTest(call):
                self.assertEqual(r.errors == [], right)

    def test_named_as_written(self):
        r = report("""
            def f(x: Float[Tensor, "b n d"]) -> Float[Tensor, "b d*n"]:
                return x.swapaxes(1, 2).view(x.shape[0], -1)
        """)
        self.assertIn("x.swapaxes(1, 2)", "\n".join(r.errors))

    def test_named_sizes(self):
        r = report("""
            def shifted(x: Float[Tensor, "b n d"]) -> Float[Tensor, "b n d"]:
                return F.pad(x, (0, 0, 1, -1))

            def heads(x: Float[Tensor, "b n d"], h: int) -> Float[Tensor, "b h n d//h"]:
                assert x.shape[2] % h == 0
                return x.view(x.shape[:-1] + (h, -1)).transpose(1, 2)

            def split(x: Float[Tensor, "b n d"], h: int) -> Float[Tensor, "b h n d//h"]:
                assert x.shape[2] % h == 0
                return x.unflatten(-1, (h, -1)).transpose(1, 2)

            def depthwise(
                x: Float[Tensor, "b c l"], w: Float[Tensor, "c 1 3"]
            ) -> Float[Tensor, "b c l"]:
                return F.conv1d(x, w, padding=1, groups=x.shape[1])

            def reflected(x: Float[Tensor, "b c h w"]) -> Float[Tensor, "b c h+2 w+2"]:
                assert x.shape[2] > 1 and x.shape[3] > 1
                return F.pad(x, (1, 1, 1, 1), mode="reflect")
        """)
        self.assertEqual(r.errors, [])
        self.assertEqual(len(r.passed), 5)
