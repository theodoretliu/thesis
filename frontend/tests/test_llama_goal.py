"""The third goal: check Llama 3 (examples/goal/llama.py). See
docs/23-llama-goal.md.

test_goal is the spec: every annotated function and method in the file
checks. It's an expected failure until the last milestone meets it.
test_progress is a ratchet over PASSING, so a function can't silently stop
checking."""

import unittest
from pathlib import Path

from tests.test_goal import passing, targets

GOAL = Path(__file__).resolve().parents[2] / "examples" / "goal" / "llama.py"

# the functions and methods that check so far
PASSING = {
    "RMSNorm.__init__",
    "RMSNorm._norm",
    "RMSNorm.forward",
    "precompute_freqs_cis",
    "reshape_for_broadcast",
    "apply_rotary_emb",
    "repeat_kv",
    "Attention.__init__",
    "Attention.forward",
    "FeedForward.__init__",
    "FeedForward.forward",
    "TransformerBlock.__init__",
    "TransformerBlock.forward",
    "Transformer.__init__",
    "Transformer.forward",
}


class LlamaGoal(unittest.TestCase):
    def test_targets(self):
        # RMSNorm's three methods, __init__ and forward of Attention,
        # FeedForward, TransformerBlock and Transformer, and six functions
        self.assertEqual(len(targets(GOAL)), 17)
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
