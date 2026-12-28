"""python -m tests.classes: the name of each class of tests, as unittest takes
it. scripts/test.sh runs them side by side."""

import unittest


def cases(suite):
    for t in suite:
        yield from cases(t) if isinstance(t, unittest.TestSuite) else [t]


if __name__ == "__main__":
    found = unittest.defaultTestLoader.discover("tests", top_level_dir=".")
    print(*sorted({t.id().rpartition(".")[0] for t in cases(found)}))
