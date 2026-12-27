"""tools/lib/stage_usage.py: cgroup v2 path, counter and safe read helpers."""
from pathlib import Path
import sys
import tempfile
import unittest

LIB = Path(__file__).resolve().parents[1] / 'lib'
sys.path.insert(0, str(LIB))
import stage_usage


class StageUsage(unittest.TestCase):
    def test_cgroup_path_resolves_v2_entry_and_ignores_v1_lines(self):
        root = Path('/fake/cgroup')
        self.assertEqual(
            stage_usage.cgroup_path('1:name=systemd:/old\n0::/user.slice/job.scope\n', root),
            root / 'user.slice/job.scope')
        self.assertEqual(stage_usage.cgroup_path('0::/\n', root), root)
        self.assertIsNone(stage_usage.cgroup_path('1:cpu:/only-v1\n', root))
        self.assertIsNone(stage_usage.cgroup_path('', root))

    def test_counter_reads_exact_key_and_rejects_malformed_or_missing_values(self):
        text = 'usage_usec 4200\nusage_usec_extra 999\noom_kill bad\n'
        self.assertEqual(stage_usage.counter(text, 'usage_usec'), 4200)
        self.assertIsNone(stage_usage.counter(text, 'oom_kill'))
        self.assertIsNone(stage_usage.counter(text, 'missing'))

    def test_read_and_attempt_never_raise_on_missing_files_or_errors(self):
        root = Path(self.enterContext(tempfile.TemporaryDirectory()))
        present = root / 'memory.peak'
        present.write_text('12345\n')
        self.assertEqual(stage_usage.read(present), '12345\n')
        self.assertEqual(stage_usage.read(root / 'absent'), '')
        self.assertEqual(stage_usage.attempt(int, '42'), 42)
        self.assertIsNone(stage_usage.attempt(int, 'max'))


if __name__ == '__main__':
    unittest.main()
