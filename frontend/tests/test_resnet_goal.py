"""The fifth goal: check ResNet (examples/goal/resnet.py). See
docs/34-resnet-goal.md.

test_goal is the spec: every annotated function and method in the file
checks. It's an expected failure until the last milestone meets it.
test_progress is a ratchet over PASSING, so a function can't silently stop
checking."""

import unittest
from pathlib import Path

from tests.test_goal import passing, targets

GOAL = Path(__file__).resolve().parents[2] / "examples" / "goal" / "resnet.py"

# the functions and methods that check so far
PASSING = {
    "conv3x3",
    "conv1x1",
    "ResNet.forward",
}


class ResNetGoal(unittest.TestCase):
    def test_targets(self):
        # 2 functions that make convolutions, __init__ and forward of the 2
        # blocks, ResNet's 4 methods, and 4 functions that make a ResNet
        self.assertEqual(len(targets(GOAL)), 14)
        self.assertLessEqual(PASSING, set(targets(GOAL)))

    def test_progress(self):
        now = passing(GOAL)
        self.assertFalse(PASSING - now, "these used to check and no longer do")
        self.assertFalse(now - PASSING, "these check now: add them to PASSING")

    @unittest.expectedFailure
    def test_goal(self):
        missing = sorted(set(targets(GOAL)) - passing(GOAL))
        self.assertEqual(missing, [], f"{len(missing)} of {len(targets(GOAL))} don't check yet")


if __name__ == "__main__":
    unittest.main()
