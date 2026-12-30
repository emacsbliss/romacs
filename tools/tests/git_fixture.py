"""A test's own Git repository, apart from any its caller's environment names, as in a hook."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'lib'))
from git_changes import REDIRECTORS  # noqa: E402

IDENTITY = ('-c', 'user.name=t', '-c', 'user.email=t@example.org', '-c', 'commit.gpgsign=false')


def clear_redirectors(test):
    """Drop from TEST's environment, and so from its children's, what would send Git to another repository."""
    patch = mock.patch.dict(os.environ)
    patch.start()
    test.addCleanup(patch.stop)
    for name in REDIRECTORS:
        os.environ.pop(name, None)


def git(root, *args):
    return subprocess.run(['git', *IDENTITY, *args], cwd=root, check=True, stdout=subprocess.PIPE, text=True).stdout


def check_outer_repository(test, *cases):
    """Run CASES, the names of tests, as TEST's caller would from a hook of another repository
    with a file staged, and check that its index and references stay as they were."""
    clear_redirectors(test)
    with tempfile.TemporaryDirectory() as made:
        outer = Path(made)
        git(outer, 'init', '-q')
        (outer / 'staged').write_text('mine\n')
        git(outer, 'add', 'staged')
        index = outer / '.git/index'
        before = index.read_bytes()
        env = {**os.environ, 'GIT_DIR': str(outer / '.git'), 'GIT_WORK_TREE': made, 'GIT_INDEX_FILE': str(index)}
        done = subprocess.run([sys.executable, '-B', '-m', 'unittest', *cases], cwd=Path(__file__).parent, env=env,
                              capture_output=True, text=True)
        test.assertEqual(before, index.read_bytes())
        test.assertEqual('', git(outer, 'for-each-ref'))
        test.assertEqual(0, done.returncode, done.stderr)
