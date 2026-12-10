"""Dependency identity regressions for the serial termination sweep."""

import os
from pathlib import Path
import shutil
import tempfile
import unittest
from unittest.mock import patch

import check_termination_tools as sweep


class DependencyIdentityTest(unittest.TestCase):
    def test_solver_content_changes_nattpp_identity(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            z3 = root / "z3"
            z3.write_text("#!/bin/sh\nexit 0\n")
            z3.chmod(0o755)
            with patch.dict(os.environ, PATH=f"{root}:{os.environ['PATH']}"):
                before = sweep.dependency_identity("nattpp", root / "natt++")
                z3.write_text("#!/bin/sh\nexit 1\n")
                after = sweep.dependency_identity("nattpp", root / "natt++")
            self.assertNotEqual(before, after)

    def test_linked_library_content_changes_ttt2_identity(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            binary = root / "ttt2"
            shutil.copyfile("/bin/true", binary)
            library = root / "libdemo.so"
            library.write_text("first version")
            ldd = root / "ldd"
            ldd.write_text('#!/bin/sh\nprintf "libdemo.so => %s (0x1234)\\n" "$TEST_LIB_PATH"\n')
            ldd.chmod(0o755)
            with patch.dict(os.environ, PATH=f"{root}:{os.environ['PATH']}", TEST_LIB_PATH=str(library)):
                before = sweep.dependency_identity("ttt2", binary)
                library.write_text("second version")
                after = sweep.dependency_identity("ttt2", binary)
            self.assertNotEqual(before, after)


if __name__ == "__main__":
    unittest.main()
