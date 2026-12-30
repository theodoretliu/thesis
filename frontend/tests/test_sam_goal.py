"""The eighth goal: check Segment Anything's image encoder (examples/goal/sam.py). See
docs/48-sam-goal.md.

test_goal is the spec: every annotated function and method in the file
checks.
test_progress is a ratchet over PASSING, so a function can't silently stop
checking."""

import unittest
from pathlib import Path

from tests.test_goal import passing, targets

GOAL = Path(__file__).resolve().parents[2] / "examples" / "goal" / "sam.py"

# the functions and methods that check so far
PASSING = {
    "MLPBlock.__init__",
    "MLPBlock.forward",
    "LayerNorm2d.__init__",
    "LayerNorm2d.forward",
    "ImageEncoderViT.__init__",
    "ImageEncoderViT.forward",
    "Block.__init__",
    "Block.forward",
    "Attention.__init__",
    "Attention.forward",
    "window_partition",
    "window_unpartition",
    "get_rel_pos",
    "add_decomposed_rel_pos",
    "PatchEmbed.__init__",
    "PatchEmbed.forward",
    "sam_vit_h",
    "sam_vit_l",
    "sam_vit_b",
}


class SamGoal(unittest.TestCase):
    def test_goal(self):
        self.assertEqual(len(targets(GOAL)), 19)
        self.assertLessEqual(PASSING, set(targets(GOAL)))
        now = passing(GOAL)
        self.assertFalse(PASSING - now, "these used to check and no longer do")
        self.assertFalse(now - PASSING, "these check now: add them to PASSING")
        missing = sorted(set(targets(GOAL)) - now)
        self.assertEqual(missing, [], f"{len(missing)} of {len(targets(GOAL))} don't check yet")


if __name__ == "__main__":
    unittest.main()
