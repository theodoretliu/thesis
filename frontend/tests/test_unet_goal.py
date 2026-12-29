"""The sixth goal: check a diffusion U-Net and its autoencoder
(examples/goal/unet.py). See docs/41-unet-goal.md.

test_goal is the spec: every annotated function and method in the file
checks.
test_progress is a ratchet over PASSING, so a function can't silently stop
checking."""

import unittest
from pathlib import Path

from tests.test_goal import passing, targets

GOAL = Path(__file__).resolve().parents[2] / "examples" / "goal" / "unet.py"

# the functions and methods that check so far
PASSING = {
    "get_timestep_embedding",
    "nonlinearity",
    "Normalize",
    "Upsample.__init__",
    "Upsample.forward",
    "Downsample.__init__",
    "Downsample.forward",
    "ResnetBlock.__init__",
    "ResnetBlock.forward",
    "AttnBlock.__init__",
    "AttnBlock.forward",
    "Model.__init__",
    "Model.forward",
    "Model.get_last_layer",
    "Encoder.__init__",
    "Encoder.forward",
    "Decoder.__init__",
    "Decoder.forward",
    "ddpm_cifar10",
    "ddpm_lsun",
    "kl_f8_encoder",
    "kl_f8_decoder",
}


class UNetGoal(unittest.TestCase):
    def test_targets(self):
        # 3 functions, __init__ and forward of the 4 blocks and 3 networks,
        # Model.get_last_layer, and 4 functions that make a network
        self.assertEqual(len(targets(GOAL)), 22)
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
