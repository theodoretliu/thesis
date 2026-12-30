"""What's said when the checker's process stops without an answer."""

import tempfile
import unittest
from pathlib import Path

from shapecheck.cli import run_checker
from shapecheck.signatures import FrontendError


class CheckerStops(unittest.TestCase):
    def test_how(self):
        for script, message in [
            ("kill -TERM $$", "the checker was stopped by signal 15"),
            ("echo oops >&2; exit 3", "the checker failed with exit code 3: oops"),
        ]:
            with self.subTest(script), tempfile.TemporaryDirectory() as d:
                checker = Path(d) / "checker"
                checker.write_text(f"#!/bin/sh\ncat > /dev/null\n{script}\n")
                checker.chmod(0o755)
                with self.assertRaises(FrontendError) as raised:
                    run_checker({}, checker)
                self.assertIn(message, str(raised.exception))
