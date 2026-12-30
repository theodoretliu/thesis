import ast
import textwrap
import unittest

from shapecheck.cli import DEFAULT_STUBS
from shapecheck.signatures import FrontendError
from shapecheck.translate import Stubs, load_stub_module, load_stubs, translate

STUBS = load_stubs([DEFAULT_STUBS])


def program(src, stubs=STUBS):
    # what isn't supported is only an error in a file with shapes: see plain.py
    prog, t = translate(textwrap.dedent(src) + "\nimport jaxtyping\n", stubs)
    return prog, [e.message for e in t.errors]


def only_function(src):
    prog, errors = program(src)
    assert not errors, errors
    [f] = prog["functions"]
    return f


def stub_sig(src):
    stubs = Stubs()
    load_stub_module(stubs, "m", ast.parse(textwrap.dedent(src)))
    [callee] = stubs.functions.values()
    return [ov.sig for ov in callee.overloads]


def body(src):
    """The body's statements without their At wrappers."""
    return [s[3] for s in only_function(src)["body"]]


class Signatures(unittest.TestCase):
    def test_jaxtyping_signature(self):
        f = only_function(
            """
            def f(
                x: Float[Tensor, "*b n"], k: int, p: float, flag: Literal[True]
            ) -> Float[Tensor, "*b m"]:
                return x
            """
        )
        self.assertEqual(
            f["sig"],
            {
                "params": [
                    ["x", ["Array", [["Spread", "b"], ["Id", "n"]]]],
                    ["k", ["Int"]],
                    ["p", ["Array", []]],
                    ["flag", ["Literal", 1]],
                ],
                "ret": ["Array", [["Spread", "b"], ["Id", "m"]]],
                "requires": [],
                "exists": ["m"],  # only the return type names m
                "ensures": [],
            },
        )

    def test_parameter_names_apart_from_dims(self):
        f = only_function(
            """
            def f(n: Float[Tensor, "n"], d: Float[Tensor, "d"]) -> Float[Tensor, "d"]:
                return n
            """
        )
        self.assertEqual([p[0] for p in f["sig"]["params"]], ["n'", "d'"])
        self.assertEqual(f["body"][0][3], ["Return", ["Var", "n'"]])

    def test_int_parameters_are_their_dims(self):
        # a dim named after an int parameter is its value, not existential
        f = only_function(
            """
            def f(x: Float[Tensor, "n"], n: int, d: int) -> Float[Tensor, "n d"]:
                return x
            """
        )
        self.assertEqual([p[0] for p in f["sig"]["params"]], ["x", "n", "d"])
        self.assertEqual(f["sig"]["exists"], [])

    def test_tuple_return_type(self):
        f = only_function(
            """
            def f(x: Float[Tensor, "n"]) -> tuple[Float[Tensor, "n"], Float[Tensor, "m"]]:
                return x, x
            """
        )
        self.assertEqual(
            f["sig"]["ret"],
            ["Tuple", [["Array", [["Id", "n"]]], ["Array", [["Id", "m"]]]]],
        )
        self.assertEqual(f["sig"]["exists"], ["m"])
        self.assertEqual(f["body"][0][3], ["Return", ["Tuple", [["Var", "x"], ["Var", "x"]]]])

    def test_forward_reference_and_unshaped_array(self):
        f = only_function(
            """
            def f(x: "Float[Tensor, 'n']", y: torch.Tensor) -> Float[Tensor, "n"]:
                return x
            """
        )
        self.assertEqual(f["sig"]["params"][1], ["y", ["Array", [["Spread", "_1"]]]])

    def test_signature_errors(self):
        for src, msg in [
            ('def f(x, y: Int[Tensor, "n"]) -> int: return x', "parameter x needs an annotation"),
            ("def f(x: int, **kw) -> int: return x", r"\*\*kwargs"),
            ("def f(*xs: int) -> int: return 0", r"\*args is only supported in stubs"),
            ("def f(x: bytes) -> int: return 0", "unsupported annotation `bytes`"),
            ("def f(x: int) -> Tensor: return 0", "needs a shape"),
            (
                'def f(x: Float[Tensor, "n"]) -> Float[Tensor, "#m"]: return x',
                "needs `m` to be bound by a parameter",
            ),
            ("def f(x: tuple[int, float]) -> int: return 0", "tuple can only be of ints"),
            ("def f(x: tuple[int, int] = (1,)) -> int: return 0", "must be a tuple of 2 ints"),
            ("def f(x: int) -> tuple[int, ...]: return 0", "only fixed-length tuples"),
        ]:
            with self.subTest(src):
                _, errors = program(src)
                self.assertRegex(" ".join(errors), msg)

    def test_stub_asserts(self):
        [sig] = stub_sig(
            """
            def unique(x: Shaped[Tensor, "n"], k: int) -> Shaped[Tensor, "m"]:
                assert k <= n
                assert m <= n and m >= 1
            """
        )
        self.assertEqual(sig["exists"], ["m"])
        self.assertEqual(sig["requires"], [["Le", ["Id", "k"], ["Id", "n"]]])
        self.assertEqual(
            sig["ensures"],
            [["Le", ["Id", "m"], ["Id", "n"]], ["Le", ["Int", 1], ["Id", "m"]]],
        )

    def test_stub_conventions(self):
        [sig] = stub_sig(
            """
            def f(x: Shaped[Tensor, "*A"], dim: int, *shape: Shape["*B"]) -> Dim["rank(A)+dim"]: ...
            """
        )
        self.assertEqual(sig["params"][2], ["shape", ["ShapeType", [["Spread", "B"]]]])
        self.assertEqual(sig["ret"], ["IntExpr", ["Add", ["Rank", "A"], ["Id", "dim"]]])
        [size] = stub_sig('def size(x: Shaped[Tensor, "*A"], dim: int) -> Dim["A[dim]"]: ...')
        self.assertEqual(size["ret"], ["IntExpr", ["Index", "A", "dim"]])

    def test_stub_body_must_be_asserts(self):
        with self.assertRaisesRegex(FrontendError, "only contain asserts"):
            stub_sig("def f(x: int) -> int:\n    return x\n")

    def test_stub_modules(self):
        self.assertIn("torch.nn.functional", STUBS.modules)
        self.assertIn("torch.nn.functional.linear", STUBS.functions)
        self.assertEqual(STUBS.methods["sum"], ["torch.Tensor.sum"])
        self.assertEqual(STUBS.properties["mT"], ["torch.Tensor.mT"])


class Bodies(unittest.TestCase):
    def test_statements(self):
        f = only_function(
            """
            def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                '''docstrings are skipped, and asserts are assumed'''
                assert x.ndim == 1
                y = x
                z: Float[Tensor, "n"] = y
                return z
            """
        )
        assertion = "assert x.ndim == 1"
        self.assertEqual(
            f["body"],
            [
                # x.ndim is evaluated into a local no Python name can clash with
                [
                    "At",
                    4,
                    assertion,
                    ["Let", "(x.ndim)", ["Call", "torch.Tensor.ndim", [["Var", "x"]]]],
                ],
                ["At", 4, assertion, ["Assume", ["Eq", ["Id", "(x.ndim)"], ["Int", 1]]]],
                ["At", 5, "y = x", ["Let", "y", ["Var", "x"]]],
                [
                    "At",
                    6,
                    'z: Float[Tensor, "n"] = y',
                    ["LetAnnot", "z", ["Array", [["Id", "n"]]], ["Var", "y"]],
                ],
                ["At", 7, "return z", ["Return", ["Var", "z"]]],
            ],
        )

    def test_operators_and_literals(self):
        [ret] = body(
            """
            def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                return -x @ x * 2.5 + (-1)
            """
        )
        self.assertEqual(
            ret,
            [
                "Return",
                [
                    "Call",
                    "operator.add",
                    [
                        [
                            "Call",
                            "operator.mul",
                            [
                                [
                                    "Call",
                                    "operator.matmul",
                                    [["Call", "operator.neg", [["Var", "x"]]], ["Var", "x"]],
                                ],
                                ["Scalar"],
                            ],
                        ],
                        ["Lit", -1],
                    ],
                ],
            ],
        )

    def test_names_resolve_through_imports(self):
        [a, b, c] = body(
            """
            import torch
            import torch.nn.functional as F
            from torch.nn.functional import relu as r

            def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                a = torch.relu(x)
                b = F.relu(a)
                return r(b)
            """
        )
        self.assertEqual(a[2][1], "torch.relu")
        self.assertEqual(b[2][1], "torch.nn.functional.relu")
        self.assertEqual(c[1][1], "torch.nn.functional.relu")

    def test_methods_properties_and_keywords(self):
        [s] = body(
            """
            def f(x: Float[Tensor, "a b"]) -> Float[Tensor, "a 1"]:
                return x.T.sum(keepdim=True, dim=0)
            """
        )
        # overloads 2 and 3 take these keywords (the checker then picks 3 by
        # keepdim's Literal type); keepdim=True is Lit 1
        self.assertEqual(
            s,
            [
                "Return",
                [
                    "Call",
                    "torch.Tensor.sum (overloads 2, 3)",
                    [["Call", "torch.Tensor.T", [["Var", "x"]]], ["Lit", 0], ["Lit", 1]],
                ],
            ],
        )

    def test_defaults_are_filled_in(self):
        prog, errors = program(
            """
            def f(x: Float[Tensor, "a b"]) -> Float[Tensor, "a"]:
                return x.sum(1)
            """
        )
        self.assertEqual(errors, [])
        self.assertEqual(
            prog["functions"][0]["body"][0][3][1],
            ["Call", "torch.Tensor.sum (overload 2)", [["Var", "x"], ["Lit", 1], ["Lit", 0]]],
        )
        self.assertEqual([e["name"] for e in prog["env"]], ["torch.Tensor.sum (overload 2)"])

    def test_shapes_from_ints(self):
        a, b, c = body(
            """
            import torch
            def f(x: Float[Tensor, "a b"], n: int) -> Float[Tensor, "n"]:
                y = torch.zeros(n, 2)
                z = x.reshape((2, n))
                return torch.reshape(x, (n,))
            """
        )
        self.assertEqual(a[2][2], [["Shape", [["Var", "n"], ["Lit", 2]]]])
        self.assertEqual(b[2][2][1], ["Shape", [["Lit", 2], ["Var", "n"]]])
        self.assertEqual(c[1][2][1], ["Shape", [["Var", "n"]]])

    def test_tuples_and_unpacking(self):
        prog, errors = program(
            """
            def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                p, q = g(x)
                return q

            def g(x: Float[Tensor, "n"]) -> tuple[Float[Tensor, "n"], Float[Tensor, "n"]]:
                return x, x
            """
        )
        self.assertEqual(errors, [])
        self.assertEqual(
            prog["functions"][0]["body"][0][3],
            ["Unpack", ["p", "q"], ["Call", "g", [["Var", "x"]]]],
        )

    def test_bitwise_operators(self):
        [a] = body(
            """
            def f(x: Bool[Tensor, "n"], y: Bool[Tensor, "n"]) -> Bool[Tensor, "n"]:
                return ~x & y | x ^ y
            """
        )
        self.assertEqual(a[1][0], "Call")
        self.assertEqual(a[1][1], "operator.or_")
        and_ = a[1][2][0]
        self.assertEqual(and_[1], "operator.and_")
        self.assertEqual(and_[2][0][1], "operator.invert")

    def test_user_calls_bind_keywords(self):
        prog, errors = program(
            """
            def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                return g(x, scale=2.0)

            def g(x: Float[Tensor, "*a"], k: int = 3, scale: float = 1.0) -> Float[Tensor, "*a"]:
                return x
            """
        )
        self.assertEqual(errors, [])
        self.assertEqual(
            prog["functions"][0]["body"][0][3][1],
            ["Call", "g", [["Var", "x"], ["Lit", 3], ["Scalar"]]],
        )

    def test_errors(self):
        for src, msg in [
            ("while x: pass", "`while` isn't supported yet"),
            ("for i in x: pass", "`for` is only supported over a range, over an nn.ModuleList"),
            ("x.y += 1", "must be assigned once in `__init__`"),
            ("a = b = x", "only assignments to a name"),
            ("a, b.c = x, x", "only assignments to a name"),
            ("x < 1", "an expression statement isn't supported"),
            ("x.frob_()", "no stub for the method `.frob_`"),
            ("return", "must return a value"),
            ("return y", "`y` isn't a local variable"),
            ("return x[(0, 1), ]", r"only slices, ints, lists of ints, None and ..."),
            ("return [d for d in x.shape if d > 1]", "one `for` and no `if`"),
            ("return [i for i, d in enumerate(x.shape, 1)]", "`enumerate` with a start"),
            ("return x.frob()", "no stub for the method `.frob`"),
            ("return x.sum", "`.sum` is a method; call it"),
            ("return torch.frob(x)", "no stub for `torch.frob`"),
            ("return frob(x)", "unknown function `frob`"),
            ("return x.softmax(axes=0)", "unexpected keyword argument `axes`"),
            ("return x.sum(0, 1, 2, 3)", "too many positional arguments"),
            ("return torch.softmax(x)", "missing argument `dim`"),
            ("return torch.reshape(x, 3)", "`shape` takes a tuple of ints"),
            ("return lambda: x", "unsupported expression"),
        ]:
            with self.subTest(src):
                _, errors = program(
                    "import torch\n"
                    'def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:\n'
                    f"    {src}\n"
                )
                self.assertRegex(" ".join(errors), msg)

    def test_other_functions_still_translate(self):
        prog, errors = program(
            """
            def bad(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                while True:
                    pass

            def unannotated(x):
                return x

            def good(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                return bad(x)
            """
        )
        self.assertEqual(len(errors), 1)
        # bad's signature is still usable; its body isn't checked
        self.assertEqual(
            [(f["name"], f["body"] is None) for f in prog["functions"]],
            [("bad", True), ("good", False)],
        )


MODULE = """
import torch
import torch.nn as nn
from jaxtyping import Float, Int
from torch import Tensor


class Block(nn.Module):
    def __init__(self, d_model: int, h: int, dropout: float = 0.1, max_len: int = 64):
        super().__init__()
        self.d_k = d_model // h
        self.w = nn.Linear(d_model, 4 * d_model, bias=False)
        self.norm = nn.LayerNorm(d_model)
        self.dropout = nn.Dropout(p=dropout)

    def forward(self, x: Float[Tensor, "b n d_model"]) -> Float[Tensor, "b n d_model"]:
        return self.norm(x)

    def widen(self, x: Float[Tensor, "b d_model"]) -> Float[Tensor, "b 4*d_model"]:
        return self.w(self.dropout(x))

    def heads(self, x: Float[Tensor, "b d_model"]) -> Float[Tensor, "b d_model"]:
        k = self.d_k
        return self(x)


class Outer(nn.Module):
    def __init__(self, d: int):
        super().__init__()
        self.block = Block(2 * d, 4)

    def forward(self, x: Float[Tensor, "b 2*d"]) -> Float[Tensor, "b 8*d"]:
        return self.block.widen(x)
"""


def functions(src):
    prog, errors = program(src)
    return {f["name"]: f for f in prog["functions"]}, errors


def returned(f):
    """The term a one-statement body returns."""
    return [s[3] for s in f["body"] if s[0] == "At"][-1][1]


class Modules(unittest.TestCase):
    def test_method_signature(self):
        fs, errors = functions(MODULE)
        self.assertEqual(errors, [])
        sig = fs["Block.forward"]["sig"]
        # the instance dims come first; self isn't a parameter
        self.assertEqual(
            sig["params"],
            [
                ["d_model", ["Int"]],
                ["h", ["Int"]],
                ["max_len", ["Int"]],
                ["x", ["Array", [["Id", "b"], ["Id", "n"], ["Id", "d_model"]]]],
            ],
        )
        self.assertEqual(sig["exists"], [])  # d_model is the instance's
        self.assertEqual(
            sig["instances"],
            [
                {
                    "init": "Block.__init__",
                    "ints": [["d_model", "d_model"], ["h", "h"], ["max_len", "max_len"]],
                }
            ],
        )

    def test_init(self):
        fs, _ = functions(MODULE)
        init = fs["Block.__init__"]
        self.assertEqual(init["sig"]["ret"], ["Tuple", []])
        self.assertNotIn("instances", init["sig"])
        stmts = [s[3] if s[0] == "At" else s for s in init["body"]]
        # super().__init__() is skipped, and falling off the end returns None
        self.assertEqual(stmts[0][:2], ["Let", "self.d_k"])
        self.assertEqual(
            stmts[1],
            [
                "Let",
                "self.w",
                [
                    "Call",
                    "torch.nn.Linear.__init__",
                    [
                        ["Var", "d_model"],
                        ["Call", "operator.mul", [["Lit", 4], ["Var", "d_model"]]],
                        ["Lit", 0],
                    ],
                ],
            ],
        )
        self.assertEqual(stmts[-1], ["Return", ["Tuple", []]])

    def test_attribute_calls(self):
        fs, _ = functions(MODULE)
        # self.norm = nn.LayerNorm(d_model), so self.norm(x) is its forward
        self.assertEqual(
            returned(fs["Block.forward"]),
            ["Call", "torch.nn.LayerNorm.forward", [["Var", "d_model"], ["Var", "x"]]],
        )
        widen = returned(fs["Block.widen"])
        self.assertEqual(widen[1], "torch.nn.Linear.forward")
        self.assertEqual(widen[2][0], ["Var", "d_model"])
        self.assertEqual(widen[2][2][1], "torch.nn.Dropout.forward")

    def test_self_calls(self):
        fs, _ = functions(MODULE)
        ints = [["Var", "d_model"], ["Var", "h"], ["Var", "max_len"]]
        self.assertEqual(
            returned(fs["Block.heads"]), ["Call", "Block.forward", ints + [["Var", "x"]]]
        )

    def test_int_attributes(self):
        fs, _ = functions(MODULE)
        [let, _] = [s[3] for s in fs["Block.heads"]["body"]]
        # self.d_k is d_model // h again, from the method's instance dims
        self.assertEqual(let[2][1], "operator.floordiv")
        self.assertEqual(let[2][2], [["Var", "d_model"], ["Var", "h"]])

    def test_nested_modules(self):
        fs, _ = functions(MODULE)
        # self.block = Block(2 * d, 4): its dims are terms over Outer's d
        call = returned(fs["Outer.forward"])
        self.assertEqual(call[1], "Block.widen")
        two_d, four, max_len, x = call[2]
        self.assertEqual(two_d[2], [["Lit", 2], ["Var", "d"]])
        self.assertEqual((four, max_len, x), (["Lit", 4], ["Lit", 64], ["Var", "x"]))

    def test_stub_invariant_in_env(self):
        prog, _ = program(MODULE)
        env = {e["name"]: e["overloads"] for e in prog["env"]}
        [lin] = env["torch.nn.Linear.forward"]
        self.assertEqual(lin["instances"][0]["init"], "torch.nn.Linear.__init__")
        # forward's callers assume the constructor's requires
        [init] = env["torch.nn.Linear.__init__"]
        self.assertEqual(init["requires"][0], ["Le", ["Int", 0], ["Id", "in_features"]])

    def test_locals_named_like_instance_dims(self):
        fs, errors = functions(
            MODULE
            + """
class C(nn.Module):
    def __init__(self, d: int):
        super().__init__()
        self.w = nn.Linear(d, d)

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
        d = x
        return self.w(d)
"""
        )
        self.assertEqual(errors, [])
        let, ret = [s[3] for s in fs["C.forward"]["body"]]
        self.assertEqual(let, ["Let", "d'", ["Var", "x"]])
        self.assertEqual(ret[1][2], [["Var", "d"], ["Var", "d"], ["Var", "d'"]])

    def test_errors(self):
        for body, msg in [
            ("self.v = x\n        return x", "`self.v` must be assigned in `__init__` too"),
            ("return self.nope(x)", "`C` has no method `nope`"),
            ("return self.missing", "no attribute `missing` assigned in __init__"),
            ("return self", "`self` can only be used for its attributes and methods"),
            ("return torch.relu(self.w)", "`self.w` is a module; only calls to it are supported"),
            ("return self.forward", "`self.forward` is a method; call it"),
            ("return self.twice(x)", "`self.twice` must be assigned once"),
            ("return self.k(x)", "`self.k` isn't a module"),
            ("m = nn.Linear(d, d)\n        return x", "`d` isn't a local variable"),
            ("return torch.relu(nn.Linear(3, 3))", "must be given a name, or called"),
        ]:
            with self.subTest(body):
                _, errors = program(
                    f"""
import torch
import torch.nn as nn

class C(nn.Module):
    def __init__(self, d: int):
        super().__init__()
        self.w = nn.Linear(d, d)
        self.k = d + 1
        self.twice = nn.Linear(d, d)
        self.twice = nn.Linear(d, d)
        e = 2 * d
        self.local = nn.Linear(d, e)

    def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
        {body}
"""
                )
                self.assertRegex(" ".join(errors), msg)

    def test_init_errors(self):
        for body, msg in [
            ("self.w.bias = d", "only supported when `torch.nn.Linear` declares it"),
            ("self.a = self.b\n        self.b = self.a", "`self.b` is defined in terms of itself"),
        ]:
            with self.subTest(body):
                _, errors = program(
                    f"""
import torch.nn as nn

class C(nn.Module):
    def __init__(self, d: int):
        super().__init__()
        self.w = nn.Linear(d, d)
        {body}
"""
                )
                self.assertRegex(" ".join(errors), msg)

    def test_signature_errors(self):
        _, errors = program(
            """
import torch.nn as nn

class C(nn.Module):
    def __init__(self, n: int):
        super().__init__()

    def forward(self, x: Float[Tensor, "n"], n: int) -> Float[Tensor, "n"]:
        return x

    @staticmethod
    def helper(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
        return x
"""
        )
        self.assertRegex(errors[0], "the decorator `@staticmethod` isn't supported")
        self.assertRegex(errors[1], "parameter n has the name of one of the instance's dims")

    def test_other_classes_are_skipped(self):
        prog, t = translate("class C:\n    def f(self, x: int) -> int:\n        return x\n", STUBS)
        self.assertEqual(prog["functions"], [])
        self.assertIn("only classes that subclass nn.Module are checked", t.notes[0].message)

    def test_stub_module_classes(self):
        stubs = Stubs()
        load_stub_module(
            stubs,
            "nn",
            ast.parse(
                textwrap.dedent(
                    """
                    class Linear(Module):
                        def __init__(self, i: int, o: int, bias: bool = True) -> None:
                            assert i >= 0
                        def forward(self, x: Float[Tensor, "*B i"]) -> Float[Tensor, "*B o"]: ...
                    """
                )
            ),
        )
        self.assertEqual(stubs.classes["nn.Linear"].ints, ["i", "o"])  # not the bool
        [fwd] = stubs.functions["nn.Linear.forward"].overloads
        self.assertEqual([p[0] for p in fwd.sig["params"]], ["i", "o", "x"])
        self.assertEqual([p.name for p in fwd.params], ["x"])  # what callers pass
        [init] = stubs.functions["nn.Linear.__init__"].overloads
        self.assertEqual(init.sig["requires"], [["Le", ["Int", 0], ["Id", "i"]]])
        self.assertEqual(init.sig["ret"], ["Tuple", []])
        self.assertNotIn("forward", stubs.methods)  # only called on instances


OPTIONAL = """
import torch
import torch.nn as nn
from typing import Optional, Union
from jaxtyping import Bool, Float
from torch import Tensor


def attend(
    x: Float[Tensor, "*b q m"],
    mask: Optional[Bool[Tensor, "*#b #q m"]] = None,
    dropout: Optional[nn.Dropout] = None,
) -> Float[Tensor, "*b q m"]:
    if mask is not None:
        x = x.masked_fill(mask, -1e9)
    p = x.softmax(dim=-1)
    if dropout is None:
        return p
    return dropout(p)


def caller(x: Float[Tensor, "b q m"], m: Bool[Tensor, "b 1 m"]) -> Float[Tensor, "b q m"]:
    y = attend(x)
    z = attend(y, m)
    return attend(z, mask=None)


class Block(nn.Module):
    def __init__(self, d: int):
        super().__init__()
        self.dropout = nn.Dropout(0.1)
        self.w = nn.Linear(d, d)

    def forward(
        self, x: Float[Tensor, "b q q"], mask: Union[Bool[Tensor, "b q q"], None] = None
    ) -> Float[Tensor, "b q q"]:
        # passing an Optional on, and a module argument
        return attend(x, mask, dropout=self.dropout)
"""


def body_of(f):
    return [s[3] for s in f["body"]]


CONFIG = """
from dataclasses import dataclass

import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


class Inner(nn.Module):
    def __init__(self, cfg: "Cfg"):
        super().__init__()
        assert cfg.d % cfg.h == 0
        self.w = nn.Linear(cfg.d, 2 * cfg.d, bias=cfg.bias)
        self.p = nn.Dropout(cfg.p)
        self.cfg = cfg

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b 2*d"]:
        return self.p(self.w(x))

    def zeros(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b n"]:
        return torch.zeros(x.size(0), self.cfg.n)


class Outer(nn.Module):
    def __init__(self, cfg: Cfg, k: int):
        super().__init__()
        self.inner = Inner(cfg)

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b 2*d"]:
        return self.inner(x)


@dataclass
class Cfg:
    n: int = 4
    d: int = 8
    h: int = 2
    p: float = 0.1
    bias: bool = True
    name: str = "x"
"""


class Configs(unittest.TestCase):
    def test_init_signature(self):
        fs, errors = functions(CONFIG)
        self.assertEqual(errors, [])
        # a config is passed as its int and bool fields, named by field, in
        # order; floats don't affect shapes, and other fields aren't passed
        self.assertEqual(
            fs["Inner.__init__"]["sig"]["params"],
            [["n", ["Int"]], ["d", ["Int"]], ["h", ["Int"]], ["bias", ["Int"]]],
        )
        # config.d % config.h == 0 is about the instance dims, so it's part
        # of the class invariant
        self.assertEqual(
            fs["Inner.__init__"]["sig"]["ensures"],
            [["Eq", ["Mul", ["Id", "h"], ["Div", ["Id", "d"], ["Id", "h"]]], ["Id", "d"]]],
        )

    def test_method_signature(self):
        fs, _ = functions(CONFIG)
        # the int fields are the instance dims; the flag isn't one
        sig = fs["Inner.forward"]["sig"]
        self.assertEqual([p[0] for p in sig["params"]], ["n", "d", "h", "x"])
        self.assertEqual(sig["exists"], [])  # 2*d is the instance's
        self.assertEqual(
            sig["instances"],
            [{"init": "Inner.__init__", "ints": [["n", "n"], ["d", "d"], ["h", "h"]]}],
        )
        # in parameter order: the config's fields, then k
        params = fs["Outer.forward"]["sig"]["params"]
        self.assertEqual([p[0] for p in params], ["n", "d", "h", "k", "x"])

    def test_fields(self):
        fs, _ = functions(CONFIG)
        stmts = [s[3] for s in fs["Inner.__init__"]["body"] if s[0] == "At"]
        [linear] = [s for s in stmts if s[:2] == ["Let", "self.w"]]
        self.assertEqual(
            linear[2],
            [
                "Call",
                "torch.nn.Linear.__init__",
                [
                    ["Var", "d"],
                    ["Call", "operator.mul", [["Lit", 2], ["Var", "d"]]],
                    ["Var", "bias"],
                ],
            ],
        )
        [dropout] = [s for s in stmts if s[:2] == ["Let", "self.p"]]
        self.assertEqual(
            dropout[2], ["Call", "torch.nn.Dropout.__init__", [["Scalar"], ["Lit", 0]]]
        )

    def test_stored_config(self):
        # self.cfg = cfg, so self.cfg.n is the instance dim n
        fs, _ = functions(CONFIG)
        zeros = returned(fs["Inner.zeros"])
        self.assertEqual(zeros[2][0][1][1], ["Var", "n"])

    def test_attributes_from_fields(self):
        # an int attribute copied from a field, read in a method, as
        # nanoGPT's self.n_head = config.n_head is
        src = CONFIG.replace(
            "self.cfg = cfg", "self.cfg = cfg\n        self.dd = 2 * cfg.d"
        ).replace(
            "    def zeros(self",
            '    def wide(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b 2*d"]:\n'
            "        return torch.zeros(x.size(0), self.dd)\n\n    def zeros(self",
        )
        fs, errors = functions(src)
        self.assertEqual(errors, [])
        shape = returned(fs["Inner.wide"])[2][0][1]
        self.assertEqual(shape[1], ["Call", "operator.mul", [["Lit", 2], ["Var", "d"]]])

    def test_passed_on(self):
        fs, _ = functions(CONFIG)
        [let] = [s[3] for s in fs["Outer.__init__"]["body"] if s[0] == "At"]
        self.assertEqual(
            let[2],
            [
                "Call",
                "Inner.__init__",
                [["Var", "n"], ["Var", "d"], ["Var", "h"], ["Var", "bias"]],
            ],
        )
        # Inner(cfg) in __init__ gives self.inner's dims in terms of Outer's
        self.assertEqual(
            returned(fs["Outer.forward"]),
            ["Call", "Inner.forward", [["Var", "n"], ["Var", "d"], ["Var", "h"], ["Var", "x"]]],
        )

    def test_locals_named_like_fields(self):
        fs, errors = functions(
            CONFIG.replace("self.cfg = cfg", "self.cfg = cfg\n        d = 2 * cfg.d")
        )
        self.assertEqual(errors, [])
        stmts = [s[3] for s in fs["Inner.__init__"]["body"] if s[0] == "At"]
        self.assertIn(["Let", "d'", ["Call", "operator.mul", [["Lit", 2], ["Var", "d"]]]], stmts)

    def test_errors(self):
        for code, msg in [
            ("return self.q", "`Cfg.bias` is a flag, not an instance dim"),
            ("return self.cfg", "`self.cfg` is a config: only its fields can be used"),
            ("return Cfg()", "a config can only be given a name, or passed on"),
            ("return self.cfg.name", "only the int, bool and float fields of a config"),
            ("return self.cfg.nope", "`Cfg` has no field `nope`"),
        ]:
            with self.subTest(code):
                _, errors = program(
                    CONFIG.replace("self.cfg = cfg", "self.cfg = cfg\n        self.q = cfg.bias")
                    + f"""
class C(nn.Module):
    def __init__(self, cfg: Cfg):
        super().__init__()
        self.cfg = cfg
        self.q = cfg.bias

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
        {code}
"""
                )
                self.assertRegex(" ".join(errors), msg)

    def test_signature_errors(self):
        for params, msg in [
            ("cfg: Cfg, d: int", "a `Cfg`, whose field `d` is a parameter already"),
            ("cfg: Optional[Cfg] = None", "is a config, so it can't be Optional"),
            ("d: int, cfg: Cfg", "a `Cfg`, whose field `d` is a parameter already"),
        ]:
            with self.subTest(params):
                _, errors = program(
                    CONFIG
                    + f"""
def f({params}) -> int:
    return 0
"""
                )
                self.assertRegex(" ".join(errors), msg)

    def test_config_arguments(self):
        _, errors = program(
            CONFIG
            + """
class C(nn.Module):
    def __init__(self, cfg: Cfg, k: int):
        super().__init__()
        self.inner = Inner(k)
"""
        )
        self.assertRegex(" ".join(errors), "`cfg` takes a `Cfg`")


class Optionals(unittest.TestCase):
    def test_a_variant_per_choice_of_nones(self):
        fs, errors = functions(OPTIONAL)
        self.assertEqual(errors, [])
        self.assertEqual(
            [n for n in fs if n.startswith("attend")],
            [
                "attend",
                "attend[mask=None]",
                "attend[dropout=None]",
                "attend[mask=None,dropout=None]",
            ],
        )
        # a None parameter isn't in the signature, and Dropout has no dims
        self.assertEqual([p[0] for p in fs["attend"]["sig"]["params"]], ["x", "mask"])
        self.assertEqual([p[0] for p in fs["attend[mask=None]"]["sig"]["params"]], ["x"])
        self.assertEqual(
            fs["attend"]["sig"]["params"][1][1],
            ["Array", [["Broadcast", "b"], ["BroadcastDim", "q"], ["Id", "m"]]],
        )

    def test_ifs_on_none_are_decided(self):
        fs, _ = functions(OPTIONAL)
        full = body_of(fs["attend"])
        self.assertEqual(full[0][:2], ["Let", "x"])  # the masked_fill branch
        self.assertEqual(full[-1][1][1], "torch.nn.Dropout.forward")
        # no mask, no dropout: neither branch, and the early return
        self.assertEqual(
            body_of(fs["attend[mask=None,dropout=None]"]),
            [
                ["Let", "p", ["Call", "torch.Tensor.softmax", [["Var", "x"], ["Lit", -1]]]],
                ["Return", ["Var", "p"]],
            ],
        )

    def test_calls_select_a_variant(self):
        fs, _ = functions(OPTIONAL)
        y, z, ret = body_of(fs["caller"])
        self.assertEqual(y[2], ["Call", "attend[mask=None,dropout=None]", [["Var", "x"]]])
        # m is also a dim, so the parameter is m'
        self.assertEqual(z[2], ["Call", "attend[dropout=None]", [["Var", "y"], ["Var", "m'"]]])
        self.assertEqual(ret[1][1], "attend[mask=None,dropout=None]")

    def test_optionals_are_passed_on(self):
        fs, _ = functions(OPTIONAL)
        # Union[T, None] is Optional[T]; the module argument has no dims
        self.assertEqual(
            returned(fs["Block.forward"]),
            ["Call", "attend", [["Var", "x"], ["Var", "mask"]]],
        )
        self.assertEqual(
            returned(fs["Block.forward[mask=None]"]), ["Call", "attend[mask=None]", [["Var", "x"]]]
        )

    def test_pep_604(self):
        fs, errors = functions(
            """
            def f(x: Float[Tensor, "n"], y: Float[Tensor, "n"] | None = None) -> Float[Tensor, "n"]:
                return x if y is None else x + y
            """
        )
        self.assertEqual(errors, [])
        self.assertEqual(returned(fs["f[y=None]"]), ["Var", "x"])
        self.assertEqual(returned(fs["f"])[1], "operator.add")

    def test_none_locals(self):
        fs, errors = functions(
            """
            def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:
                y = None
                if y is None and not (x is None):
                    y = x
                return y
            """
        )
        self.assertEqual(errors, [])
        self.assertEqual(body_of(fs["f"]), [["Let", "y", ["Var", "x"]], ["Return", ["Var", "y"]]])

    def test_module_parameters(self):
        fs, errors = functions(
            """
            import torch.nn as nn

            def f(lin: nn.Linear, x: Float[Tensor, "b i"]) -> Float[Tensor, "b o"]:
                return lin(x)
            """
        )
        self.assertEqual(errors, [])
        sig = fs["f"]["sig"]
        # an instance is its dims, and satisfies its constructor's requires
        self.assertEqual(
            [p[0] for p in sig["params"]], ["lin.in_features", "lin.out_features", "x"]
        )
        self.assertEqual(
            sig["instances"],
            [
                {
                    "init": "torch.nn.Linear.__init__",
                    "ints": [
                        ["in_features", "lin.in_features"],
                        ["out_features", "lin.out_features"],
                    ],
                }
            ],
        )
        self.assertEqual(
            returned(fs["f"]),
            [
                "Call",
                "torch.nn.Linear.forward",
                [["Var", "lin.in_features"], ["Var", "lin.out_features"], ["Var", "x"]],
            ],
        )

    def test_errors(self):
        for src, msg in [
            ("return mask", "`mask` is None here"),
            ("return g(x, None)", "`y` can't be None"),
            ("return attend(x, dropout=x)", "`dropout` takes a `torch.nn.Dropout` module"),
            ("return x if z is None else x", "`z` isn't a local variable"),
        ]:
            with self.subTest(src):
                _, errors = program(
                    OPTIONAL
                    + "\n"
                    + "def g(x: Float[Tensor, 'n'], y: Float[Tensor, 'n']) -> Float[Tensor, 'n']:\n"
                    + "    return x\n"
                    + "def f(\n"
                    + "    x: Float[Tensor, 'n'], mask: Optional[Float[Tensor, 'n']] = None\n"
                    + ") -> Float[Tensor, 'n']:\n"
                    + f"    {src}\n"
                )
                self.assertRegex(" ".join(errors), msg)

    def test_errors_are_reported_once(self):
        _, errors = program(
            """
            def f(
                x: Float[Tensor, "n"], a: Optional[int] = None, b: Optional[int] = None
            ) -> Float[Tensor, "n"]:
                return x[(0, 1),]
            """
        )
        self.assertEqual(len(errors), 1)

    def test_signature_errors(self):
        five = ", ".join(f"a{i}: Optional[int] = None" for i in range(5))
        for src, msg in [
            (
                f'def f(x: Float[Tensor, "n"], {five}) -> int: return 0',
                "at most 4 parameters can be Optional",
            ),
            (
                "class C(nn.Module):\n"
                "    def __init__(self, d: Optional[Tensor] = None):\n"
                "        super().__init__()",
                "only `Optional\[int\]` and `Optional\[float\]` are supported",
            ),
            (
                "def f(x: nn.Dropout = 3) -> int: return 0",
                "is a module; its default can only be None",
            ),
        ]:
            with self.subTest(src):
                _, errors = program("import torch.nn as nn\nfrom typing import Optional\n" + src)
                self.assertRegex(" ".join(errors), msg)


FLAGS = """
import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor
from torch.nn import functional as F


class Norm(nn.Module):
    def __init__(self, d: int, bias: bool):
        super().__init__()
        self.weight = nn.Parameter(torch.ones(d))
        self.bias = nn.Parameter(torch.zeros(d)) if bias else None

    def forward(self, x: Float[Tensor, "*b d"]) -> Float[Tensor, "*b d"]:
        return F.layer_norm(x, self.weight.shape, self.weight, self.bias, 1e-5)

    def shifted(self, x: Float[Tensor, "*b d"]) -> Float[Tensor, "*b d"]:
        if self.bias is None:
            return x
        return x + self.bias


class Masked(nn.Module):
    def __init__(self, n: int, d: int, shift: bool):
        super().__init__()
        self.fast = hasattr(F, "scaled_dot_product_attention")
        self.use_shift = shift
        self.norm = Norm(d, shift)
        if not self.fast:
            print("slow", n)
            assert n >= 1
            self.register_buffer("mask", torch.ones(n, n))
            if self.use_shift:
                self.register_buffer("shift", torch.zeros(n))

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
        return self.norm(x)
"""


def stmts(f):
    """A body's statements, without At wrappers, including the return that
    falling off the end of __init__ adds."""
    return [s[3] if s[0] == "At" else s for s in f["body"]]


class Flags(unittest.TestCase):
    def test_a_case_per_value(self):
        fs, errors = functions(FLAGS)
        self.assertEqual(errors, [])
        self.assertEqual(
            [n for n in fs if n.startswith("Norm")],
            [
                "Norm.__init__",
                "Norm.__init__[bias=True]",
                "Norm.__init__[bias=False]",
                "Norm.forward",
                "Norm.forward[bias=True]",
                "Norm.forward[bias=False]",
                "Norm.shifted",
                "Norm.shifted[bias=True]",
                "Norm.shifted[bias=False]",
            ],
        )
        # callers see the function's signature, which has no body; the cases
        # share it, and their group names it
        head = fs["Norm.forward"]
        self.assertIsNone(head["body"])
        self.assertNotIn("group", head)
        for name in ("Norm.forward[bias=True]", "Norm.forward[bias=False]"):
            self.assertEqual(fs[name]["group"], "Norm.forward")
            self.assertEqual(fs[name]["sig"], head["sig"])
        # the flag is a parameter of __init__, as an int
        self.assertEqual([p[0] for p in fs["Norm.__init__"]["sig"]["params"]], ["d", "bias"])

    def test_attributes_that_are_none(self):
        fs, _ = functions(FLAGS)
        self.assertEqual(
            stmts(fs["Norm.__init__[bias=False]"])[1], ["Let", "self.bias", ["Tuple", []]]
        )
        self.assertEqual(stmts(fs["Norm.__init__[bias=True]"])[1][2][1], "torch.nn.Parameter")
        # None selects layer_norm's variant, and isn't passed
        with_bias = returned(fs["Norm.forward[bias=True]"])
        without = returned(fs["Norm.forward[bias=False]"])
        self.assertEqual(with_bias[1], "torch.nn.functional.layer_norm")
        self.assertEqual(without[1], "torch.nn.functional.layer_norm[bias=None]")
        self.assertEqual(len(with_bias[2]), 5)
        self.assertEqual(len(without[2]), 4)
        # x.shape where a shape is expected
        [splat] = with_bias[2][1][1]
        self.assertEqual(splat[0], "Splat")
        self.assertEqual(splat[1][1], "torch.Tensor.shape")
        # self.bias is None is decided in each case
        self.assertEqual(stmts(fs["Norm.shifted[bias=False]"]), [["Return", ["Var", "x"]]])
        self.assertEqual(returned(fs["Norm.shifted[bias=True]"])[1], "operator.add")

    def test_flag_attributes(self):
        fs, errors = functions(FLAGS)
        self.assertEqual(errors, [])
        # use_shift is the flag shift, and it's only tested without the fast
        # path, so only that case splits on it
        self.assertEqual(
            [n for n in fs if n.startswith("Masked.__init__")],
            [
                "Masked.__init__",
                "Masked.__init__[self.fast=True]",
                "Masked.__init__[self.fast=False,shift=True]",
                "Masked.__init__[self.fast=False,shift=False]",
            ],
        )
        fast = stmts(fs["Masked.__init__[self.fast=True]"])
        # setting a flag isn't a statement of the IR
        self.assertEqual([s[1] for s in fast[:-1]], ["self.norm"])
        slow = stmts(fs["Masked.__init__[self.fast=False,shift=True]"])
        self.assertEqual(
            [s[1] if s[0] == "Let" else s[0] for s in slow],
            ["self.norm", "(print)", "Assume", "self.mask", "self.shift", "Return"],
        )
        self.assertEqual(slow[1][2], ["Tuple", [["Var", "n"]]])  # the string isn't printed
        # the forward doesn't test a flag
        self.assertNotIn("group", fs["Masked.forward"])
        self.assertIsNotNone(fs["Masked.forward"]["body"])

    def test_ensures_are_common_to_the_cases(self):
        fs, _ = functions(FLAGS)
        # the assert is only reached without the fast path, so callers don't
        # know it, but that case proves it
        stated = {n: f["sig"]["ensures"] for n, f in fs.items() if n.startswith("Masked.__init__")}
        self.assertEqual(stated["Masked.__init__"], [])
        self.assertIn([["Le", ["Int", 1], ["Id", "n"]]], stated.values())

    def test_errors(self):
        for src, msg in [
            ("bias = False", "`__init__` can't reassign `bias`: it's a flag"),
            ("if self.w is self.w:\n            pass", "unsupported expression"),
            ("if self.inner.on:\n            pass", "`self.inner.on` is a flag of another module"),
            ("if self.twice:\n            pass", "`self.twice` must be assigned once"),
            (
                "if a and b and c and d2 and bias:\n            pass",
                "at most 4 flags can be tested",
            ),
            ("print(*self.w)", r"`print\(\*args\)` isn't supported"),
        ]:
            with self.subTest(src):
                _, errors = program(
                    "import torch\nimport torch.nn as nn\n"
                    "class Inner(nn.Module):\n"
                    "    def __init__(self, on: bool):\n"
                    "        super().__init__()\n"
                    "        self.on = on\n"
                    "class C(nn.Module):\n"
                    "    def __init__(\n"
                    "        self, d: int, a: bool, b: bool, c: bool, d2: bool, bias: bool\n"
                    "    ):\n"
                    "        super().__init__()\n"
                    "        self.w = torch.ones(d)\n"
                    "        self.inner = Inner(bias)\n"
                    "        self.twice = bias\n"
                    "        self.twice = a\n"
                    f"        {src}\n"
                )
                self.assertRegex(" ".join(errors), msg)

    def test_errors_are_reported_once(self):
        _, errors = program(
            """
            import torch.nn as nn

            class C(nn.Module):
                def __init__(self, a: bool, b: bool):
                    super().__init__()
                    if a or b:
                        y = frob()
            """
        )
        # reached in three of the four cases
        self.assertEqual(len(errors), 1)


ATTENTION = """
import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor
from torch.nn import functional as F


class Attn(nn.Module):
    def __init__(self, d: int, max_len: int, bias: bool):
        super().__init__()
        self.qkv = nn.Linear(d, 3 * d)
        self.p = 0.1
        self.fast = hasattr(F, "scaled_dot_product_attention")
        if not self.fast:
            self.register_buffer("mask", torch.tril(torch.ones(max_len, max_len)))
        if bias:
            self.b = nn.Parameter(torch.zeros(d))
        else:
            self.b = None

    def forward(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
        T, C = x.size()
        q, k, v = self.qkv(x).split(C, dim=1)
        if self.fast:
            y = F.scaled_dot_product_attention(
                q, k, v, dropout_p=self.p if self.training else 0, is_causal=True
            )
        else:
            att = (q @ k.transpose(0, 1)).masked_fill(self.mask[:T, :T] == 0, float("-inf"))
            y = F.dropout(F.softmax(att, dim=-1), 0.1, self.training) @ v
        return y

    def shifted(self, x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
        if self.b is not None:
            return x + self.b
        return x
"""


class BranchAttributes(unittest.TestCase):
    """nanoGPT milestone 3: attributes assigned in a branch, self.training,
    x.size(), split and float(...)."""

    def test_cases(self):
        fs, errors = functions(ATTENTION)
        self.assertEqual(errors, [])
        # a flag attribute, and nn.Module's training, which both paths use
        self.assertEqual(
            [n for n in fs if n.startswith("Attn.forward")],
            [
                "Attn.forward",
                "Attn.forward[self.fast=True,self.training=True]",
                "Attn.forward[self.fast=True,self.training=False]",
                "Attn.forward[self.fast=False,self.training=True]",
                "Attn.forward[self.fast=False,self.training=False]",
            ],
        )
        # the attribute assigned in both branches is decided in each case
        self.assertEqual(
            [n for n in fs if n.startswith("Attn.shifted")],
            ["Attn.shifted", "Attn.shifted[bias=True]", "Attn.shifted[bias=False]"],
        )
        self.assertEqual(stmts(fs["Attn.shifted[bias=False]"]), [["Return", ["Var", "x"]]])

    def test_buffer_is_read_in_its_case(self):
        fs, _ = functions(ATTENTION)
        slow = stmts(fs["Attn.forward[self.fast=False,self.training=True]"])
        text = repr(slow)
        # the buffer's value, evaluated again from the instance dims
        self.assertIn("torch.tril", text)
        self.assertIn('["Slice", ["Call", "torch.tril"', text.replace("'", '"'))
        # float("-inf") is a float, and self.training is its case's value
        self.assertIn("['Scalar']", text)
        dropout = next(
            t
            for t in iterate(slow)
            if isinstance(t, list) and t[:2] == ["Call", "torch.nn.functional.dropout"]
        )
        self.assertEqual(dropout[2][1:], [["Scalar"], ["Lit", 1], ["Lit", 0]])
        fast = stmts(fs["Attn.forward[self.fast=True,self.training=False]"])
        sdpa = next(
            t
            for t in iterate(fast)
            if isinstance(t, list)
            and t[:1] == ["Call"]
            and t[1].startswith("torch.nn.functional.scaled_dot_product_attention")
        )
        self.assertEqual(
            sdpa[1], "torch.nn.functional.scaled_dot_product_attention[attn_mask=None]"
        )
        self.assertEqual(sdpa[2][3:], [["Lit", 0], ["Lit", 1]])  # dropout_p, is_causal

    def test_size_and_split_unpack(self):
        fs, _ = functions(ATTENTION)
        size, split = stmts(fs["Attn.forward[self.fast=True,self.training=True]"])[:2]
        self.assertEqual(size[0], "Unpack")
        self.assertEqual(size[1], ["T", "C"])
        self.assertTrue(size[2][1].startswith("torch.Tensor.size"))
        self.assertEqual(split[1], ["q", "k", "v"])
        self.assertEqual(split[2][1], "torch.Tensor.split")
        self.assertEqual(split[2][2][1:], [["Var", "C"], ["Lit", 1]])

    def test_errors(self):
        for src, msg in [
            (
                "return self.mask",
                "`self.mask` isn't assigned in this case: `C.__init__` assigns it under "
                "`if not self.fast:`",
            ),
            ("return self.twice", "`self.twice` is assigned more than once in this case"),
            ("return x * float(self.n)", r"only `float` of a constant is supported"),
            (
                "return x if self.inner.training else x",
                "`self.inner.training` is a flag of another",
            ),
        ]:
            with self.subTest(src):
                _, errors = program(
                    "import torch\nimport torch.nn as nn\n"
                    "from torch.nn import functional as F\n"
                    "class Inner(nn.Module):\n"
                    "    def __init__(self):\n"
                    "        super().__init__()\n"
                    "class C(nn.Module):\n"
                    "    def __init__(self, n: int, a: bool):\n"
                    "        super().__init__()\n"
                    "        self.n = n\n"
                    "        self.inner = Inner()\n"
                    "        self.fast = hasattr(F, 'scaled_dot_product_attention')\n"
                    "        if not self.fast:\n"
                    "            self.mask = torch.ones(n)\n"
                    "        self.twice = torch.ones(n)\n"
                    "        if a:\n"
                    "            self.twice = torch.zeros(n)\n"
                    "    def f(self, x: Float[Tensor, 'n']) -> Float[Tensor, 'n']:\n"
                    f"        {src}\n"
                )
                self.assertRegex(" ".join(errors), msg)


class StubOptionals(unittest.TestCase):
    def test_variants(self):
        stubs = Stubs()
        load_stub_module(
            stubs,
            "m",
            ast.parse(
                textwrap.dedent(
                    """
                    def f(
                        x: Float[Tensor, "n"], w: Optional[Float[Tensor, "n"]] = None
                    ) -> Float[Tensor, "n"]: ...
                    """
                )
            ),
        )
        [ov] = stubs.functions["m.f"].overloads
        self.assertEqual([p[0] for p in ov.sig["params"]], ["x", "w"])
        self.assertEqual(
            {k: [p[0] for p in v["params"]] for k, v in ov.variants.items()},
            {frozenset({"w"}): ["x"]},
        )

    def test_calls(self):
        prog, errors = program(
            """
            import torch
            from torch.nn import functional as F

            def f(x: Float[Tensor, "b n"], w: Float[Tensor, "n"]) -> Float[Tensor, "b n"]:
                y = F.layer_norm(x, (x.size(1),), bias=w)
                return F.layer_norm(y, w.shape)
            """
        )
        self.assertEqual(errors, [])
        y, ret = [s[3] for s in prog["functions"][0]["body"]]
        self.assertEqual(y[2][1], "torch.nn.functional.layer_norm[weight=None]")
        self.assertEqual(ret[1][1], "torch.nn.functional.layer_norm[weight=None,bias=None]")
        self.assertEqual(len(ret[1][2]), 3)  # input, normalized_shape and eps
        env = {e["name"] for e in prog["env"]}
        self.assertIn("torch.nn.functional.layer_norm[weight=None,bias=None]", env)


class Shapes(unittest.TestCase):
    def test_shape_arguments(self):
        prog, errors = program(
            """
            import torch

            def f(x: Float[Tensor, "b n"]) -> Float[Tensor, "b n"]:
                return x + torch.zeros(x.shape) + x.reshape(x.shape)
            """
        )
        self.assertEqual(errors, [])
        calls = [
            t
            for t in iterate(prog["functions"][0]["body"])
            if isinstance(t, list) and t[:1] == ["Call"]
        ]
        shape = ["Shape", [["Call", "torch.Tensor.shape", [["Var", "x"]]]]]
        self.assertIn(["Call", "torch.zeros", [shape]], calls)
        self.assertIn(["Call", "torch.Tensor.reshape", [["Var", "x"], shape]], calls)


def iterate(t):
    yield t
    if isinstance(t, list):
        for x in t:
            yield from iterate(x)


class Asserts(unittest.TestCase):
    def test_divisibility(self):
        [assume, ret] = body(
            """
            def f(x: Float[Tensor, "n"], a: int, b: int) -> Float[Tensor, "n"]:
                assert a % b == 0
                return x
            """
        )
        # b * (a // b) == a
        self.assertEqual(
            assume,
            [
                "Assume",
                ["Eq", ["Mul", ["Id", "b"], ["Div", ["Id", "a"], ["Id", "b"]]], ["Id", "a"]],
            ],
        )

    def test_comparisons(self):
        stmts = body(
            """
            def f(x: Float[Tensor, "n"], a: int, b: int) -> Float[Tensor, "n"]:
                assert 0 < a <= b + 1 and a != b and a > -b
                return x
            """
        )
        # != isn't a constraint, but it's a condition the checker can assume
        self.assertEqual(
            [s[1] for s in stmts[:-1]],
            [
                ["Lt", ["Int", 0], ["Id", "a"]],
                ["Le", ["Id", "a"], ["Add", ["Id", "b"], ["Int", 1]]],
                ["Lt", ["Sub", ["Int", 0], ["Id", "b"]], ["Id", "a"]],
                ["Not", ["Eq", ["Var", "a"], ["Var", "b"]]],
            ],
        )

    def test_dropped(self):
        for test in [
            "x is not None",
            "isinstance(x, Tensor)",
        ]:
            with self.subTest(test):
                self.assertEqual(
                    body(
                        f"""
                        def f(x: Float[Tensor, "n"], a: int) -> Float[Tensor, "n"]:
                            assert {test}
                            return x
                        """
                    ),
                    [["Return", ["Var", "x"]]],
                )

    def test_init_asserts_are_ensures(self):
        fs, errors = functions(
            """
            import torch.nn as nn

            class C(nn.Module):
                def __init__(self, d: int, h: int):
                    super().__init__()
                    assert d % h == 0 and d % (h - 1) == 0
                    assert d >= 2 * h
            """
        )
        self.assertEqual(errors, [])
        # facts about the instance dims, whose divisors can be inferred positive
        self.assertEqual(
            fs["C.__init__"]["sig"]["ensures"],
            [
                ["Eq", ["Mul", ["Id", "h"], ["Div", ["Id", "d"], ["Id", "h"]]], ["Id", "d"]],
                ["Le", ["Mul", ["Int", 2], ["Id", "h"]], ["Id", "d"]],
            ],
        )


STACK = """
import torch
import torch.nn as nn
from jaxtyping import Float
from torch import Tensor


class Layer(nn.Module):
    def __init__(self, d: int, e: int):
        super().__init__()
        self.w = nn.Linear(d, e)

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b e"]:
        return self.w(x)


class Stack(nn.Module):
    table: Float[Tensor, "n d"]

    def __init__(self, n: int, d: int):
        super().__init__()
        self.layers = nn.ModuleList([Layer(d, d) for _ in range(n)])
        self.embed = nn.Embedding(n, d)
        self.proj = nn.Linear(d, n)
        self.proj.weight = self.embed.weight
        t = torch.zeros(n, d)
        self.register_buffer("table", t)

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
        for layer in self.layers:
            y = layer(x)
            x = y
        return x + self.table[:1]
"""


class Attributes(unittest.TestCase):
    def test_stub_declarations(self):
        lin = STUBS.classes["torch.nn.Linear"]
        self.assertEqual(
            lin.attrs["weight"], ["Array", [["Id", "out_features"], ["Id", "in_features"]]]
        )

    def test_user_declarations(self):
        _, t = translate(textwrap.dedent(STACK), STUBS)
        self.assertEqual(t.errors, [])
        self.assertEqual(t.classes["Stack"].attrs["table"], ["Array", [["Id", "n"], ["Id", "d"]]])

    def test_assignments_check_the_declaration(self):
        prog, errors = program(STACK)
        self.assertEqual(errors, [])
        init = {f["name"]: f for f in prog["functions"]}["Stack.__init__"]
        stmts = [s[3] for s in init["body"] if s[0] == "At"]
        # self.proj.weight = self.embed.weight: Linear(d, n)'s setter, given
        # Embedding(n, d)'s getter
        tie = next(s for s in stmts if s[1] == "self.proj.weight")
        self.assertEqual(
            tie[2],
            [
                "Call",
                "torch.nn.Linear.weight (assigned)",
                [
                    ["Var", "d"],
                    ["Var", "n"],
                    ["Call", "torch.nn.Embedding.weight", [["Var", "n"], ["Var", "d"]]],
                ],
            ],
        )
        # register_buffer is an assignment too
        buf = next(s for s in stmts if s[1] == "self.table")
        self.assertEqual(
            buf[2], ["Call", "Stack.table (assigned)", [["Var", "n"], ["Var", "d"], ["Var", "t"]]]
        )
        env = {e["name"]: e["overloads"] for e in prog["env"]}
        [setter] = env["Stack.table (assigned)"]
        self.assertEqual(setter["params"][-1], ["(value)", ["Array", [["Id", "n"], ["Id", "d"]]]])
        self.assertEqual(setter["ret"], ["Tuple", []])
        self.assertEqual(setter["instances"][0]["init"], "Stack.__init__")

    def test_reads_give_the_declaration(self):
        fs, _ = functions(STACK)
        ret = returned(fs["Stack.forward"])
        table = ret[2][1][1]
        self.assertEqual(table, ["Call", "Stack.table", [["Var", "n"], ["Var", "d"]]])

    def test_errors(self):
        for decl, init, msg in [
            ('t: Float[Tensor, "n m"]', "pass", "can only name the instance's dims.*`m`"),
            (
                't: Float[Tensor, "n"] = None',
                "pass",
                "a class attribute's value must be a number or a bool",
            ),
            ("", "self.w.bias = d", "only supported when `torch.nn.Linear` declares it"),
            ("", "self.w.weight = torch.zeros(n, n)", r"torch.nn.Linear.weight \(assigned\)"),
            ("", "self.w.weight(n)", "`weight` isn't a module, so it can't be called"),
        ]:
            with self.subTest(init):
                _, errors = program(
                    f"""
import torch
import torch.nn as nn

class C(nn.Module):
    {decl}

    def __init__(self, n: int, d: int):
        super().__init__()
        self.w = nn.Linear(d, n)
        {init}

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b n"]:
        return self.w(x)
"""
                )
                if "assigned" in msg:
                    # a mismatch is the checker's to find, not the frontend's
                    self.assertEqual(errors, [])
                else:
                    self.assertRegex(" ".join(errors), msg)

    def test_stub_attributes_that_arent_declared(self):
        _, errors = program(
            """
            import torch.nn as nn

            class C(nn.Module):
                def __init__(self, d: int):
                    super().__init__()
                    self.w = nn.Linear(d, d)

                def forward(self, x: Float[Tensor, "d"]) -> Float[Tensor, "d"]:
                    return self.w.bias
            """
        )
        self.assertRegex(" ".join(errors), "no stub declares the attribute `torch.nn.Linear.bias`")


class Loops(unittest.TestCase):
    def test_module_list(self):
        fs, errors = functions(STACK)
        self.assertEqual(errors, [])
        stmts = [s[3] for s in fs["Stack.__init__"]["body"] if s[0] == "At"]
        # every layer is built by the same call, which is checked once, where
        # there is one. it's a statement, so that what it asserts is passed on
        call = ["Call", "Layer.__init__", [["Var", "d"], ["Var", "d"]]]
        some = ["Lt", ["Lit", 0], ["Var", "n"]]
        self.assertEqual(stmts[0], ["Cond", some, [["Let", "(module)", call]], [], []])
        self.assertEqual(stmts[1], ["Let", "self.layers", ["Tuple", []]])

    def test_loop(self):
        fs, _ = functions(STACK)
        loop = fs["Stack.forward"]["body"][0][3]
        self.assertEqual(loop[0], "Loop")
        # x is carried: the body must keep its shape. y isn't
        self.assertEqual(loop[1], [["x", "x"]])
        call = loop[2][0][3]
        self.assertEqual(
            call,
            ["Let", "y", ["Call", "Layer.forward", [["Var", "d"], ["Var", "d"], ["Var", "x"]]]],
        )

    def test_errors(self):
        loop = "for layer in self.layers:"
        for lines, msg in [
            ([loop, "    return x"], "`return` inside a loop"),
            ([loop, "    pass", "else:", "    pass", "return x"], "`for ... else`"),
            (
                ["for i in zip(x, x):", "    pass", "return x"],
                "only supported over a range",
            ),
            (["return self.layers(x)"], "`self.layers` isn't a module"),
            (["return torch.relu(self.layers)"], "`self.layers` is an nn.ModuleList"),
        ]:
            body = "\n        ".join(lines)
            with self.subTest(body):
                _, errors = program(
                    f"""
import torch
import torch.nn as nn

class L(nn.Module):
    def __init__(self, d: int):
        super().__init__()

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
        return x

class C(nn.Module):
    def __init__(self, n: int, d: int):
        super().__init__()
        self.layers = nn.ModuleList([L(d) for _ in range(n)])

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
        {body}
"""
                )
                self.assertRegex(" ".join(errors), msg)


class Slices(unittest.TestCase):
    def test_slices(self):
        [ret] = body(
            """
            def f(x: Float[Tensor, "n d"], k: int) -> Float[Tensor, "n d"]:
                return x[1:k, ::2]
            """
        )
        self.assertEqual(
            ret[1],
            ["Slice", ["Var", "x"], [[["Lit", 1], ["Var", "k"], None], [None, None, ["Lit", 2]]]],
        )

    def test_slice_assignment(self):
        stmts = body(
            """
            import torch

            def f(x: Float[Tensor, "n d"]) -> Float[Tensor, "n d"]:
                x[:, 0::2] = torch.sin(x[:, 0::2])
                return x
            """
        )
        let = stmts[0]
        self.assertEqual(let[1], "(x[:, 0::2])")
        # the slice is the target: the value must broadcast to it
        self.assertEqual(let[2][1], "operator.setitem")
        self.assertEqual(let[2][2][0][0], "Slice")

    def test_errors(self):
        for src, msg in [
            ("return x[(0, 1), :1]", "only slices, ints, lists of ints, None and ..."),
            ("y = x\n    y.T[:1] = x\n    return x", "only slices of local variables"),
        ]:
            with self.subTest(src):
                _, errors = program(
                    "import torch\n"
                    'def f(x: Float[Tensor, "n"]) -> Float[Tensor, "n"]:\n'
                    f"    {src}\n"
                )
                self.assertRegex(" ".join(errors), msg)


class Indexing(unittest.TestCase):
    def test_ints_and_lists(self):
        [ret] = body(
            """
            def f(x: Float[Tensor, "b n d"], k: int) -> Float[Tensor, "b 1"]:
                return x[:, [-1], k]
            """
        )
        self.assertEqual(
            ret[1],
            [
                "Slice",
                ["Var", "x"],
                [[None, None, None], ["List", [["Lit", -1]]], ["Index", ["Var", "k"]]],
            ],
        )


LM = """
import torch
import torch.nn as nn
from typing import Optional

class LM(nn.Module):
    def __init__(self, vocab: int, d: int):
        super().__init__()
        self.parts = nn.ModuleDict(
            dict(
                embed=nn.Embedding(vocab, d),
                layers=nn.ModuleList([nn.Linear(d, d) for _ in range(2)]),
            )
        )
        self.lit = nn.ModuleDict({"norm": nn.LayerNorm(d)})
        self.head = nn.Linear(d, vocab)
        self.parts.embed.weight = self.head.weight

    def forward(
        self, idx: Int[Tensor, "b t"], targets: Optional[Int[Tensor, "b t"]] = None
    ) -> tuple[Float[Tensor, "b #t vocab"], Optional[Float[Tensor, ""]]]:
        x = self.lit.norm(self.parts.embed(idx))
        for layer in self.parts.layers:
            x = layer(x)
        if targets is None:
            return self.head(x[:, [-1], :]), None
        logits = self.head(x)
        return logits, logits.sum()
"""


class ModuleDicts(unittest.TestCase):
    def test_entries_are_built(self):
        fs, errors = functions(LM)
        self.assertEqual(errors, [])
        stmts = [s[3] for s in fs["LM.__init__"]["body"] if s[0] == "At"]
        linear = ["torch.nn.Linear.__init__", [["Var", "d"], ["Var", "d"], ["Lit", 1]]]
        some = ["Lt", ["Lit", 0], ["Lit", 2]]
        self.assertEqual(stmts[0], ["Cond", some, [["Let", "(module)", ["Call", *linear]]], [], []])
        # each entry's constructor is checked, like an attribute's
        self.assertEqual(
            stmts[1],
            [
                "Let",
                "self.parts",
                [
                    "Tuple",
                    [
                        ["Call", "torch.nn.Embedding.__init__", [["Var", "vocab"], ["Var", "d"]]],
                        ["Tuple", []],  # those of a list, which are built before it
                    ],
                ],
            ],
        )
        self.assertEqual(
            stmts[2],
            [
                "Let",
                "self.lit",
                [
                    "Tuple",
                    [
                        [
                            "Call",
                            "torch.nn.LayerNorm.__init__",
                            [["Var", "d"], ["Scalar"], ["Lit", 1], ["Lit", 1]],
                        ]
                    ],
                ],
            ],
        )
        # weight tying through an entry
        self.assertEqual(
            stmts[4][2][:2],
            ["Call", "torch.nn.Embedding.weight (assigned)"],
        )

    def test_entries_are_modules(self):
        fs, _ = functions(LM)
        stmts = [s[3] for s in fs["LM.forward"]["body"] if s[0] == "At"]
        values = stmts.pop(0)  # what the embedding needs of the ids
        self.assertEqual(values[2][2][-1], ["Var", "idx.max()"])
        embed = [
            "Call",
            "torch.nn.Embedding.forward",
            [["Var", "vocab"], ["Var", "d"], ["Var", "idx"]],
        ]
        self.assertEqual(
            stmts[0], ["Let", "x", ["Call", "torch.nn.LayerNorm.forward", [["Var", "d"], embed]]]
        )
        loop = stmts[1]
        self.assertEqual(loop[2][0][3][2][1], "torch.nn.Linear.forward")

    def test_errors(self):
        for line, msg in [
            ("return self.parts(x)", "is an nn.ModuleDict, so it can't be called"),
            ("return torch.relu(self.parts)", "`self.parts` is an nn.ModuleDict; only its entries"),
            ("return self.parts.nope(x)", "`LM.parts` has no entry `nope`"),
            ("return self.bad(x)", "an nn.ModuleDict must be built as"),
        ]:
            with self.subTest(line):
                _, errors = program(
                    f"""
import torch
import torch.nn as nn

class LM(nn.Module):
    def __init__(self, d: int):
        super().__init__()
        self.parts = nn.ModuleDict(dict(lin=nn.Linear(d, d)))
        self.bad = nn.ModuleDict(dict(**{{}}))

    def forward(self, x: Float[Tensor, "b d"]) -> Float[Tensor, "b d"]:
        {line}
"""
                )
                self.assertRegex(" ".join(errors), msg)
        _, errors = program(
            """
import torch.nn as nn

class LM(nn.Module):
    def __init__(self, d: int):
        super().__init__()
        self.parts = nn.ModuleDict(dict(k=d))
"""
        )
        self.assertRegex(" ".join(errors), "an nn.ModuleDict's entries must be modules")


class OptionalReturns(unittest.TestCase):
    def test_return_types(self):
        fs, errors = functions(LM)
        self.assertEqual(errors, [])
        logits = ["Array", [["Id", "b"], ["BroadcastDim", "t"], ["Id", "vocab"]]]
        loss = ["Array", []]
        # with targets, the loss is never None
        self.assertEqual(fs["LM.forward"]["sig"]["ret"], ["Tuple", [logits, loss]])
        ret = ["Tuple", [logits, ["Optional", loss]]]
        self.assertEqual(fs["LM.forward[targets=None]"]["sig"]["ret"], ret)

    def test_none_where_optional(self):
        fs, _ = functions(LM)
        # without targets, the loss is None: the empty tuple
        self.assertEqual(returned(fs["LM.forward[targets=None]"])[1][1], ["Tuple", []])
        f = only_function(
            """
            from typing import Optional

            def f(x: Float[Tensor, "n"]) -> Optional[Float[Tensor, "n"]]:
                y = None
                return y
            """
        )
        self.assertEqual(returned(f), ["Tuple", []])

    def test_errors(self):
        for src, msg in [
            ("return x, None", "`None` isn't supported here"),
            ("y = None\n    return x, y", "`y` is None here"),
        ]:
            with self.subTest(src):
                _, errors = program(
                    'def f(x: Float[Tensor, "n"]) -> tuple[Float[Tensor, "n"], Float[Tensor, "n"]]'
                    ":\n"
                    f"    {src}\n"
                )
                self.assertRegex(" ".join(errors), msg)
        _, errors = program(
            "from typing import Optional\n"
            'def f(x: Float[Tensor, "n"]) -> Optional[Optional[Float[Tensor, "n"]]]:\n'
            "    return x\n"
        )
        self.assertRegex(" ".join(errors), "`Optional` of an `Optional`")


class Values(unittest.TestCase):
    def test_bound_not_passed(self):
        stmts = body(
            """
            import torch

            def f(idx: Int[Tensor, "b t"]) -> Float[Tensor, "t"]:
                device = idx.device
                return torch.arange(0, idx.size(1), dtype=torch.long, device=device)
            """
        )
        # device = idx.device has no IR, and arange gets only its ints
        [ret] = stmts
        self.assertEqual(ret[1][1], "torch.arange (overload 2)")
        self.assertEqual(len(ret[1][2]), 3)

    def test_stubs(self):
        with self.assertRaisesRegex(FrontendError, "can't be `Optional`"):
            load_stub_module(
                Stubs(),
                "m",
                ast.parse(
                    "class C(Module):\n"
                    '    w: Optional[Float[Tensor, "n"]]\n'
                    "    def __init__(self, n: int) -> None: ..."
                ),
            )
        self.assertEqual(STUBS.kinds["device"], "torch.device")
        self.assertEqual(STUBS.values["torch.long"], "torch.dtype")
        self.assertEqual(STUBS.value_attrs["device"], "torch.device")
        # not an Optional parameter, so not a variant of arange
        self.assertEqual(STUBS.functions["torch.arange"].overloads[1].variants, {})

    def test_errors(self):
        for src, msg in [
            ("d = x.device\n    return x + d", "`d` is a `torch.device`, which isn't a shape"),
            ("return x + torch.long", "`torch.long` is a `torch.dtype`"),
            ("return torch.zeros(3, dtype=x.device)", "`dtype` takes a `torch.dtype`"),
            ("return torch.zeros(3, device=x.T.device)", "`device` takes a `torch.device`"),
            ("return x.T.device", "`.device` is only supported on a local variable"),
        ]:
            with self.subTest(src):
                _, errors = program(
                    "import torch\n"
                    'def f(x: Float[Tensor, "3"]) -> Float[Tensor, "3"]:\n'
                    f"    {src}\n"
                )
                self.assertRegex(" ".join(errors), msg)


if __name__ == "__main__":
    unittest.main()
