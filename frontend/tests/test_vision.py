"""torchvision's datasets and their transforms, which were each compared with the library
(docs/71-known-inputs.md)."""

import unittest

from tests.test_hints import report

SCRIPT = """
import torch
import torch.nn as nn
from torch.utils.data import DataLoader
from torchvision import datasets, transforms

tf = transforms.Compose([transforms.ToTensor()])
data = datasets.MNIST("data", train=False, transform=tf)
loader = DataLoader(data, batch_size=64)
for i, (images, labels) in enumerate(loader):
    images.view(-1, 784)
"""


class Vision(unittest.TestCase):
    def check(self, *changes: tuple[str, str], notes: bool = False) -> str:
        code = SCRIPT
        for old, new in changes:
            self.assertIn(old, code)
            code = code.replace(old, new)
        r = report(code)
        if not r.errors and not notes:
            self.assertFalse([n for n in r.notes if "not checked" in n])
        return "\n".join(r.notes if notes else r.errors)

    def test_items(self):
        body = "images.view(-1, 784)"
        self.assertEqual(self.check(), "")
        self.assertIn("view", self.check((body, "images.view(-1, 1000)")))
        cifar = ("datasets.MNIST", "datasets.CIFAR10")
        self.assertEqual(self.check(cifar, (body, "images.view(-1, 3 * 32 * 32)")), "")
        self.assertIn("expected", self.check((body, "nn.Conv2d(3, 8, 3)(images)")))
        self.assertEqual(
            self.check((body, "nn.CrossEntropyLoss()(images.sum((1, 2)), labels)")), ""
        )

    def test_transforms(self):
        for t, shape in [
            ("Resize(20)", "1, 20, 20"),
            ("Resize((20, 24))", "1, 20, 24"),
            ("Pad(2)", "1, 32, 32"),
            ("Pad(2), transforms.RandomCrop(28)", "1, 28, 28"),
            ("CenterCrop(20), transforms.RandomHorizontalFlip()", "1, 20, 20"),
            ("Grayscale(3)", "3, 28, 28"),
            ("RandomResizedCrop(20)", "1, 20, 20"),
        ]:
            added = ("[transforms.", f"[transforms.{t}, transforms.")
            with self.subTest(t):
                right = ("view(-1, 784)", f"view(images.size(0), {shape})")
                self.assertEqual(self.check(added, right), "")
                wrong = ("view(-1, 784)", f"view(images.size(0), 1, {shape[3:]}, 2)")
                self.assertIn("view", self.check(added, wrong))

    def test_normalize(self):
        for n, wrong in [(1, False), (3, True)]:
            numbers = "(" + "0.5, " * n + ")"
            added = ("ToTensor()", f"ToTensor(), transforms.Normalize({numbers}, {numbers})")
            with self.subTest(n):
                said = self.check(added)
                self.assertEqual(
                    "3 numbers for `mean`, and the images have 1 channel" in said, wrong
                )

    def test_what_isnt_known(self):
        for change in [
            ("transforms.ToTensor()", "transforms.ToTensor(), transforms.Lambda(f)"),
            ("transforms.ToTensor()", "transforms.CenterCrop(8)"),  # a loader can't stack them
            (", transform=tf", ""),
            ("datasets.MNIST(", "datasets.Omniglot("),
            ("batch_size=64", "**settings()"),
        ]:
            with self.subTest(change[1]):
                self.assertIn("not checked", self.check(change, notes=True))

    def test_options_in_a_dict(self):
        size = "if i == 0:\n        images.view(64, 784)"
        for made in (
            'opts = {"batch_size": 64, "shuffle": True}',
            'opts = {"batch_size": 64}\nif torch.cuda.is_available():\n'
            '    opts.update({"num_workers": 1})',
        ):
            with self.subTest(made):
                loader = (
                    "loader = DataLoader(data, batch_size=64)",
                    made + "\nloader = DataLoader(data, **opts)",
                )
                self.assertEqual(self.check(loader, ("images.view(-1, 784)", size)), "")
                wrong = ("images.view(-1, 784)", size.replace("64", "65"))
                self.assertIn("view", self.check(loader, wrong))
        made = (
            'opts = {"batch_size": 64}\nif torch.cuda.is_available():\n    opts["batch_size"] = 8'
        )
        loader = ("batch_size=64)", "**opts)")
        said = self.check(("loader =", made + "\nloader ="), loader, notes=True)
        self.assertIn("not checked", said)

    def test_only_the_last_batch_is_smaller(self):
        # 10,000 is 156 batches of 64, and 16
        for test, n, right in [
            ("i == 0", 64, True), ("i < 156", 64, True), ("i == 156", 16, True),
            ("i < 157", 64, False), ("i == 156", 64, False),
        ]:  # fmt: skip
            with self.subTest(test, n=n):
                body = ("images.view(-1, 784)", f"if {test}:\n        images.view({n}, 784)")
                self.assertEqual(self.check(body) == "", right)


if __name__ == "__main__":
    unittest.main()
