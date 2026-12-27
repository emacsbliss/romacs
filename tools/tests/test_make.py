"""Make must pass through caller options, including explicit empty values."""
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys
import unittest

ROOT = Path(__file__).resolve().parents[2]


class MakeEnvironment(unittest.TestCase):
    def test_make_preserves_test_options_for_gate_and_check(self):
        inherited = dict(MODULE='org', SELECTOR='(tag slow)', TEST_FILES='a.el b.el', EMACS_TEST_TIMEOUT='15', JOBS='2')
        overrides = dict(MODULE='gnosis', SELECTOR='t', TEST_FILES='c.el', EMACS_TEST_TIMEOUT='12', JOBS='4')
        keys = tuple(inherited)
        probe = f'import json, os; print(json.dumps([os.getenv(k) for k in {keys!r}]))'
        python = shlex.join([sys.executable, '-IB', '-c', probe]).replace('$', '$$')
        cases = (({}, {}), (dict.fromkeys(keys, ''), {}), (inherited, {}), ({}, overrides), (inherited, overrides))
        for target in ('gate-full', 'check'):
            for env, args in cases:
                with self.subTest(target=target, env=env, args=args):
                    command = ['make', '-s', '--no-print-directory', target, f'PYTHON={python}']
                    command.extend(f'{k}={v}' for k, v in args.items())
                    output = subprocess.check_output(command, cwd=ROOT, text=True,
                                                     env={'PATH': os.environ['PATH'], **env})
                    expected = env | args
                    self.assertEqual(json.loads(output), [expected.get(k) for k in keys])
