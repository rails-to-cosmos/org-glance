"""Check the Make test entry point without installing packages."""

from pathlib import Path
import subprocess
import unittest

ROOT = Path(__file__).resolve().parents[1]


def eask_steps(target):
    plan = subprocess.check_output(["make", "-n", target], cwd=ROOT, text=True)
    return [line for line in plan.splitlines() if line.startswith("eask ")]


class MakeTest(unittest.TestCase):
    def test_initializes_once_before_suite(self):
        init = [
            "eask install-deps",
            "eask recompile",
            "eask package ./dist",
            "eask install",
            "eask test activate",
        ]
        self.assertEqual(eask_steps("init"), init)
        self.assertEqual(eask_steps("test"), init + ["eask run command test"])


if __name__ == "__main__":
    unittest.main()
