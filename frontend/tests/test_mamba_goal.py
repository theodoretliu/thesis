"""The fourth goal: check Mamba (examples/goal/mamba.py). See
docs/30-mamba-goal.md.

test_goal is the spec: every annotated function and method in the file
checks.
test_progress is a ratchet over PASSING, so a function can't silently stop
checking."""

import unittest
from pathlib import Path

from tests.test_goal import passing, targets

GOAL = Path(__file__).resolve().parents[2] / "examples" / "goal" / "mamba.py"

# the functions and methods that check so far
PASSING = {
    "RMSNorm.__init__",
    "RMSNorm.forward",
    "MambaBlock.__init__",
    "MambaBlock.selective_scan",
    "MambaBlock.ssm",
    "MambaBlock.forward",
    "ResidualBlock.__init__",
    "ResidualBlock.forward",
    "Mamba.__init__",
    "Mamba.forward",
    "generate",
}


class MambaGoal(unittest.TestCase):
    def test_targets(self):
        # __init__ and forward of RMSNorm, MambaBlock, ResidualBlock and
        # Mamba, MambaBlock's ssm and selective_scan, and generate
        self.assertEqual(len(targets(GOAL)), 11)
        self.assertLessEqual(PASSING, set(targets(GOAL)))

    def test_progress(self):
        now = passing(GOAL)
        self.assertFalse(PASSING - now, "these used to check and no longer do")
        self.assertFalse(now - PASSING, "these check now: add them to PASSING")

    def test_goal(self):
        missing = sorted(set(targets(GOAL)) - passing(GOAL))
        self.assertEqual(missing, [], f"{len(missing)} of {len(targets(GOAL))} don't check yet")


if __name__ == "__main__":
    unittest.main()
