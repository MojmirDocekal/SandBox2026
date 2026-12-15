import os
import tempfile
import unittest
from unittest.mock import patch

import remove_old_files


class SemesterRetentionTests(unittest.TestCase):
    def test_retention_and_directory_boundary(self):
        now = 2_000_000_000
        with tempfile.TemporaryDirectory() as root:
            persistent = os.path.join(root, "teaching", "semester-persistent")
            files = {
                "teaching/regular.txt": 31,
                "teaching/semester-persistent/keep.txt": 179,
                "teaching/semester-persistent/at-boundary.txt": 180,
                "teaching/semester-persistent/nested/expired.txt": 181,
                "teaching/semester-persistent-other/ordinary.txt": 31,
            }
            for name, age in files.items():
                path = os.path.join(root, name)
                os.makedirs(os.path.dirname(path), exist_ok=True)
                with open(path, "w") as f:
                    f.write("test")
                os.utime(path, (now - age * 86400, now - age * 86400))

            with patch.object(remove_old_files, "SEMESTER_PERSISTENT_DIR", persistent), \
                    patch.object(remove_old_files.time, "time", return_value=now):
                remove_old_files.remove_old_files(root, [], recursive=True)

            for name in files:
                self.assertEqual(
                    os.path.exists(os.path.join(root, name)),
                    name.endswith(("keep.txt", "at-boundary.txt")),
                    name,
                )

    def test_git_age_is_used_for_persistent_files(self):
        now = 2_000_000_000
        with tempfile.TemporaryDirectory() as root:
            persistent = os.path.join(root, "semester-persistent")
            os.makedirs(persistent)
            path = os.path.join(persistent, "expired.txt")
            with open(path, "w") as f:
                f.write("test")

            with patch.object(remove_old_files, "SEMESTER_PERSISTENT_DIR", persistent), \
                    patch.object(remove_old_files.time, "time", return_value=now), \
                    patch.object(remove_old_files, "git_last_commit_timestamp",
                                 return_value=now - 181 * 86400):
                remove_old_files.remove_old_files(root, [], recursive=True, age_source="git")

            self.assertFalse(os.path.exists(path))


if __name__ == "__main__":
    unittest.main()
