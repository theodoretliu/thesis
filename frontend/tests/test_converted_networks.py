"""The dtypes of networks' weights after net.half() and others, and mistakes in a try
(docs/67-converted-networks.md). Each of these scripts was run in PyTorch."""

import textwrap
import unittest

from tests.test_checks import report

START = """
class Net(nn.Module):
    def __init__(self, d):
        super().__init__()
        self.a = nn.Linear(d, d)
        self.b = nn.Linear(d, d)

    def forward(self, x):
        return self.b(F.relu(self.a(x)))


class Wrap(nn.Module):
    def __init__(self, inner):
        super().__init__()
        self.inner = inner

    def forward(self, x):
        return self.inner(x)


def make():
    return Net(4)


def prepare(m, half=True):
    if half:
        m.half()
    return m


x = torch.randn(2, 4)
net = Net(4)
"""

# each of these is refused, and by a message with the words after the #
REFUSED = """
net.half(); net(x)  # float16, and `x` is an array of float32
net = Net(4).double(); net(x)  # float64
net = Net(4).to("cpu", torch.float64); net(x)  # float64
net.double().half(); net(x.double())  # float16
net.half().train(); net(x)  # float16
net.half(); net.float(); net(x.half())  # float32
prepare(net); net(x)  # float16
prepare(net, half=False); net(x.half())  # float32
a, b = make(), make(); b.half(); a(x.half())  # float32
other = net; other.half(); net(x)  # float16
seq = nn.Sequential(nn.Linear(4, 4), nn.ReLU()).half(); seq(x)  # float16
m = nn.Linear(4, 4, dtype=torch.float64); m(x)  # float64
net(nn.Embedding(5, 4).double()(torch.tensor([1, 2])))  # float32, and `x` is an array of float64
net.to(torch.long)  # can't be int64
nn.Linear(5, 4, dtype=torch.float32, device="cpu")(x)  # expected in_features = 5
"""

# and these all run
RUN = """
net.half(); net(x.half())
net.half(); net.float(); net(x)
net(x); net.half(); net(x.half())
prepare(net); net(x.half())
prepare(net, half=False); net(x)
prepare(net, half=x.sum() < 100); net(x.half())
a, b = make(), make(); b.half(); a(x); b(x.half())
w = Wrap(net); w.half(); net(x.half())
w = Wrap(net); net.double(); w(x.double())
seq = nn.Sequential(net, nn.ReLU()); seq.half(); net(x.half())
nets = [net]; nets[0].half(); net(x.half())
(lambda m: m.half())(net); net(x.half())
net.a.half(); net.b.half(); net(x.half())
net.to(x.double()); net(x.double())
net.to("cpu"); net(x)
nn.LayerNorm(4, dtype=torch.float32)(nn.Linear(4, 4, device="cpu", dtype=None)(x))
nn.Embedding(5, 4).double()(torch.tensor([1, 2])).double() @ x.double().T
"""

TRIES_REFUSED = """
try:
    for _ in range(2):
        net(x.half())
except KeyboardInterrupt:
    print("stopped")
---
try:
    net(x.half())
finally:
    print("done")
---
try:
    net(x.half())
except Exception as e:
    print(e)
    raise
"""

TRIES = """
try:
    net(x.half())
except RuntimeError:
    print("done")
---
try:
    y = x.half()
    open("/nonexistent/a")
except OSError:
    y = x
net(y)
---
try:
    net.half()
    open("/nonexistent/a")
except OSError:
    net.float()
net(x)
---
def give():
    try:
        open("/nonexistent/a")
        return x.half()
    except OSError:
        return x
net(give())
---
try:
    x.foo
except AttributeError:
    pass
"""


def errors(code: str) -> str:
    return "\n".join(report(START + textwrap.dedent(code)).errors)


class Converted(unittest.TestCase):
    def test_refused(self):
        for line in REFUSED.strip().splitlines():
            code, _, message = line.partition("  # ")
            with self.subTest(code):
                self.assertIn(message, errors(code))

    def test_run(self):
        for code in RUN.strip().splitlines():
            with self.subTest(code):
                self.assertEqual(errors(code), "")

    def test_a_loop(self):
        code = "for _ in range(2):\n    net(x)\n    net.half()"
        self.assertEqual(errors(code), "")  # the second time isn't known to run
        code = "for _ in range(2):\n    net.half()\n    net(x)"
        self.assertIn("float16", errors(code))

    def test_another_library_may_convert(self):
        code = "from apex import amp\namp.initialize(net, opt_level='O3')\nnet(x.half())"
        self.assertEqual(errors(code), "")

    def test_tries(self):
        for code in TRIES_REFUSED.split("---\n"):
            with self.subTest(code):
                self.assertIn("the weights of a `Linear` are float32", errors(code))
        for code in TRIES.split("---\n"):
            with self.subTest(code):
                self.assertEqual(errors(code), "")
