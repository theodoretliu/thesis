"""The seventh goal: check Swin Transformer (examples/goal/swin.py). See
docs/44-swin-goal.md.

test_goal is the spec: every annotated function and method in the file
checks.
test_progress is a ratchet over PASSING, so a function can't silently stop
checking."""

import unittest
from pathlib import Path

from tests.test_goal import passing, targets

GOAL = Path(__file__).resolve().parents[2] / "examples" / "goal" / "swin.py"

# the functions and methods that check so far
PASSING = {
    "DropPath.__init__",
    "DropPath.forward",
    "Mlp.__init__",
    "Mlp.forward",
    "window_partition",
    "window_reverse",
    "WindowAttention.__init__",
    "WindowAttention.forward",
    "SwinTransformerBlock.__init__",
    "SwinTransformerBlock.forward",
    "PatchMerging.__init__",
    "PatchMerging.forward",
    "BasicLayer.__init__",
    "BasicLayer.forward",
    "PatchEmbed.__init__",
    "PatchEmbed.forward",
    "SwinTransformer.__init__",
    "SwinTransformer.forward_features",
    "SwinTransformer.forward",
    "swin_tiny",
    "swin_small",
    "swin_base_384",
}


class SwinGoal(unittest.TestCase):
    def test_goal(self):
        self.assertEqual(len(targets(GOAL)), 22)
        self.assertLessEqual(PASSING, set(targets(GOAL)))
        now = passing(GOAL)
        self.assertFalse(PASSING - now, "these used to check and no longer do")
        self.assertFalse(now - PASSING, "these check now: add them to PASSING")
        missing = sorted(set(targets(GOAL)) - now)
        self.assertEqual(missing, [], f"{len(missing)} of {len(targets(GOAL))} don't check yet")


if __name__ == "__main__":
    unittest.main()
