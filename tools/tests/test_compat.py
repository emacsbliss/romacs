"""tools/compat: the comparison and the ERT protocol reading."""
import copy
import io
import json
import os
import subprocess
import tempfile
from pathlib import Path
import sys
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/lib'))
import compat_compare  # noqa: E402
import compat_ert  # noqa: E402

STATE = {'buffers': [{'name': 'text.txt', 'hash': 'a', 'point': 3}], 'kill': 'x', 'echo': None}


def run_record():
    return {
        'binary': sys.executable, 'sha256': '0' * 64, 'tree_commit': 'c',
        'ert': {
            'units': {
                'pkg': {'files': ['test/pkg-tests.el']},
                'lib': {'files': [], 'require': 'lib'},
            },
            'files': {
                'test/pkg-tests.el': {'status': 'pass', 'tests': {'t1': 'passed', 't2': 'failed'}},
            },
            'loads': {'lib': {'loaded': True}},
        },
        'journeys': {
            'wayland:pkg-view': {'runs': [STATE, STATE], 'error': None, 'package': 'pkg'},
            'wayland:type-text': {'runs': [STATE, STATE], 'error': None},
            'wayland:wobbly': {'runs': [STATE, dict(STATE, kill='y')], 'error': None},
        },
    }


class CompareTest(unittest.TestCase):
    def record(self, data):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        path = Path(directory.name)
        (path / 'run.json').write_text(json.dumps(data))
        return path

    def compat(self, *args):
        return subprocess.run([sys.executable, ROOT / 'tools/compat', *args], capture_output=True, text=True)

    def test_journeys_alone_hold_a_package_to_its_baseline(self):
        base = run_record()
        del base['ert']
        cand = copy.deepcopy(base)
        cand['journeys']['wayland:pkg-view']['runs'] = [dict(STATE, kill='z')] * 2
        result = self.compat('compare', self.record(base), self.record(cand))
        self.assertEqual(result.returncode, 1, result.stdout)
        self.assertIn('MISS unit pkg', result.stdout)

    def test_resume_rejects_relabelled_evidence_before_a_journey(self):
        data = run_record()
        data['binary'] = str(Path(sys.executable).resolve())
        data['tree'] = str(ROOT)
        data['tree_commit'] = subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=ROOT, text=True).strip()
        out = self.record(data)
        result = self.compat('run', '--resume', '--parts', 'journeys', '--journey', 'type-text',
                             '--out', out, '--binary', sys.executable)
        self.assertNotEqual(result.returncode, 0)
        self.assertFalse((out / 'world-store').exists())
        self.assertEqual(json.loads((out / 'run.json').read_text()), data)

    def test_short_runs_are_refused_before_starting_the_host(self):
        for count in ('0', '1'):
            with self.subTest(count=count), tempfile.TemporaryDirectory() as parent:
                out = Path(parent) / 'record'
                result = self.compat('run', '--repeat', count, '--out', out, '--binary', sys.executable,
                                     '--parts', 'journeys', '--journey', 'type-text')
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertIn('--repeat', result.stderr)
                self.assertFalse(out.exists())

    def test_short_baselines_cannot_hide_a_changed_journey(self):
        for key, count in [('wayland:pkg-view', 0), ('wayland:type-text', 1)]:
            with self.subTest(key=key):
                data = run_record()
                data['journeys'] = {key: data['journeys'][key]}
                data['journeys'][key]['runs'] = [STATE] * count
                base = self.record(data)
                data['journeys'][key]['runs'] = [dict(STATE, kill='z')] * 2
                cand = self.record(data)
                for pair in [(base, cand), (cand, base)]:
                    result = self.compat('compare', *pair)
                    self.assertEqual(result.returncode, 2, result.stdout)
                    self.assertIn(key, result.stderr)
                summary = self.compat('summary', base).stdout
                self.assertIn(f'incomplete {key}', summary)
                self.assertIn('selected=1 ran=0 stable=0', summary)

    def test_an_error_alongside_matching_runs_is_not_a_flake(self):
        data = run_record()
        clean = self.record(data)
        for runs in ([], [STATE, STATE]):
            data['journeys']['wayland:pkg-view'].update(error='timeout', runs=runs)
            timed_out = self.record(data)
            self.assertEqual(self.compat('compare', timed_out, clean).returncode, 2)
            result = self.compat('compare', clean, timed_out)
            self.assertEqual(result.returncode, 1)
            self.assertIn('timeout', result.stdout)

    def test_a_late_repeat_changes_the_verdict_and_the_summary(self):
        data = run_record()
        base = self.record(data)
        data['journeys']['wayland:type-text']['runs'].append(dict(STATE, kill='z'))
        cand = self.record(data)
        result = self.compat('compare', base, cand)
        self.assertEqual(result.returncode, 1, result.stdout)
        self.assertIn("flaky on the candidate: .kill: 'x' -> 'z'", result.stdout)
        self.assertIn("flaky wayland:type-text: .kill: 'x' -> 'z'", self.compat('summary', cand).stdout)
        self.assertEqual(self.compat('compare', cand, base).returncode, 0)

    def test_base_against_itself_misses_nothing(self):
        base = run_record()
        result = compat_compare.compare(base, copy.deepcopy(base))
        self.assertTrue(all(u['passed'] for u in result['packages']))
        verdicts = {j['journey']: j['verdict'] for j in result['journeys']}
        self.assertEqual(verdicts, {'wayland:type-text': 'pass', 'wayland:wobbly': 'base-flaky'})
        text = compat_compare.render(result)
        self.assertIn('packages: 2/2 units pass (100.0%)', text)
        self.assertIn('interface journeys: 1/1 pass (100.0%)', text)
        self.assertNotIn('MISS', text)

    def test_planted_differences_are_named(self):
        base, cand = run_record(), run_record()
        cand['ert']['files']['test/pkg-tests.el']['tests']['t1'] = 'failed'
        cand['ert']['loads']['lib'] = {'loaded': False}
        cand['journeys']['wayland:type-text']['runs'] = [dict(STATE, kill='z')] * 2
        cand['journeys']['wayland:pkg-view']['runs'] = [STATE, dict(STATE, echo='hi')]
        text = compat_compare.render(compat_compare.compare(base, cand))
        self.assertIn('packages: 0/2', text)
        self.assertIn('test/pkg-tests.el: t1: failed', text)
        self.assertIn("(require 'lib) fails", text)
        self.assertIn('journey wayland:pkg-view: flaky on the candidate', text)
        self.assertIn("MISS journey wayland:type-text: .kill: 'x' -> 'z'", text)

    def test_runs_of_the_journeys_alone_compare(self):
        base = run_record()
        del base['ert']
        text = compat_compare.render(compat_compare.compare(base, copy.deepcopy(base)))
        self.assertIn('interface journeys: 1/1 pass (100.0%)', text)

    def test_a_test_the_baseline_failed_is_not_owed(self):
        base, cand = run_record(), run_record()
        cand['ert']['files']['test/pkg-tests.el']['tests'].pop('t2')
        result = compat_compare.compare(base, cand)
        self.assertTrue(next(u for u in result['packages'] if u['unit'] == 'pkg')['passed'])


class PlanTest(unittest.TestCase):
    def test_obsolete_gnu_key_is_rejected(self):
        for spec in (
            {'ext': {'gnu': ['lisp/foo-tests.el']}},
            {'ext': {'gnu': ['lisp/foo-tests.el'], 'tests': ['t.el'], 'require': 'ext'}},
            {'ext': {'gnu': []}},
        ):
            with self.subTest(spec=spec), self.assertRaisesRegex(ValueError, 'obsolete "gnu"'):
                compat_ert.plan(ROOT, spec)


class OutcomesTest(unittest.TestCase):
    def test_bad_mail_override_refuses_mail_but_runs_other_files_without_it(self):
        home = Path(self.enterContext(tempfile.TemporaryDirectory()))
        mail, other = home / 'romacs-mail-e2e-tests.el', home / 'other-tests.el'
        for suite in (mail, other):
            suite.write_text('(ert-deftest a () (should t))')
        host, ran = home / 'romacs-vm-gui', home / 'ran'
        host.write_text(f"""#!/bin/sh
case "$*" in *--world-build*) exit 1;; esac
echo "${{ROMACS_MAIL_PROGRAM-unset}}" >> '{ran}'
exit 1
""")
        host.chmod(0o700)
        (home / 'romacs-mail').symlink_to(host)
        bad = str(home / 'missing/../romacs-mail')
        units = {'isolated': {'tests': [str(mail), str(other)]}}
        with (patch.dict(os.environ, ROMACS_MAIL_PROGRAM=bad), patch.object(compat_ert, 'modules', return_value={}),
              patch('sys.stdout', io.StringIO()), patch('sys.stderr', io.StringIO()) as errors):
            record = compat_ert.run(host, ROOT, units, home, 1, 20, home / 'store', print, only=units)
        result = record['files'][str(mail)]
        self.assertEqual(result['status'], 'incomplete')
        self.assertIn(bad, result['reason'])
        self.assertIn('; fix:', result['reason'])
        self.assertIn(result['reason'], errors.getvalue())
        self.assertEqual(ran.read_text().splitlines(), ['unset'])

    def test_protocol_rows_and_missing_results(self):
        output = '\n'.join([
            'noise',
            'ERT-SCOREBOARD {"event": "selected", "names": ["a", "b", "c"]}',
            'ERT-SCOREBOARD {"event": "started", "test": "a"}',
            'ERT-SCOREBOARD {"event": "result", "test": "a", "outcome": "passed", "as_expected": true}',
            'ERT-SCOREBOARD {"event": "result", "test": "b", "outcome": "skipped", "as_expected": true}',
            'ERT-SCOREBOARD garbled',
        ])
        self.assertEqual(compat_ert.outcomes(output), {'a': 'passed', 'b': 'skipped', 'c': 'missing'})


class KeysTest(unittest.TestCase):
    def setUp(self):
        sys.path.insert(0, str(ROOT / 'crates/romacs-vm-gui/harness/compat'))
        import journeys_live
        self.groups = journeys_live.groups

    def test_kbd_notation(self):
        self.assertEqual(self.groups('C-x 2'), [['-M', 'ctrl', 'x', '-m', 'ctrl'], ['2']])
        self.assertEqual(self.groups('M-DEL <f3> S-<right>'),
                         [['-M', 'alt', '-k', 'BackSpace', '-m', 'alt'], ['-k', 'F3'],
                          ['-M', 'shift', '-k', 'Right', '-m', 'shift']])
        self.assertEqual(self.groups('C-M-% RET'),
                         [['-M', 'ctrl', '-M', 'alt', '%', '-m', 'alt', '-m', 'ctrl'], ['-k', 'Return']])
        self.assertEqual(self.groups('"Hello world"'), [['Hello world']])
        self.assertEqual(self.groups('what n'), [['what'], ['n']])


if __name__ == '__main__':
    unittest.main()
