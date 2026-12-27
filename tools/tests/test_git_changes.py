"""The changes a runner sees since its chosen base."""
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'lib'))
import git_changes  # noqa: E402


class Changes(unittest.TestCase):
    def test_a_rename_reaches_both_paths_and_a_dirty_run_sees_new_files(self):
        root = Path(self.enterContext(tempfile.TemporaryDirectory()))

        def git(*args):
            subprocess.run(['git', '-c', 'user.name=t', '-c', 'user.email=t@t',
                            '-c', 'commit.gpgsign=false', *args], cwd=root, check=True)

        git('init', '-q', '-b', 'topic')
        (root / 'old.rs').write_text('fn test() {}\n')
        git('add', '.')
        git('commit', '-qm', 'base')
        git('update-ref', 'refs/remotes/origin/beta', 'HEAD')
        (root / 'Cargo.lock').touch()
        git('add', '.')
        git('commit', '-qm', 'new trunk')
        git('branch', 'trunk')
        git('mv', 'old.rs', 'new name.rs')
        (root / 'extra file.rs').touch()
        paths = ['extra file.rs', 'new name.rs', 'old.rs']
        self.assertEqual(git_changes.changed(root), ['Cargo.lock', *paths])
        self.assertEqual(git_changes.changed(root, 'trunk'), paths)
