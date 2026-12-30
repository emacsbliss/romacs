"""ERT CLI and scheduling contracts, without a built editor."""
from contextlib import nullcontext, redirect_stderr, redirect_stdout
import io
import json
import os
from pathlib import Path
import signal
import sys
import tempfile
from threading import Event
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/lib'))
import ert_runner as ert  # noqa: E402
import ert_schedule as schedule  # noqa: E402


def result(path, status='pass', elapsed=1):
    return dict(ert.NOTHING, path=path, status=status, elapsed=elapsed, output=path.name,
                reason=None, selected=1, started=1, completed=1, passed=int(status == 'pass'),
                failed=int(status == 'fail'), skipped=int(status == 'skip'))


class Runner(unittest.TestCase):
    def setUp(self):
        self.home = Path(self.enterContext(tempfile.TemporaryDirectory())).resolve()
        self.logs = self.home / 'logs'
        self.cache = self.home / 'timings.json'
        self.files = [self.home / f'{name}.el' for name in 'abcd']
        for path in self.files:
            path.write_text('(ert-deftest fixture () (should t))')
        self.enterContext(patch.dict(os.environ, MODULE='', TEST_FILES='', SELECTOR='', JOBS=''))
        self.enterContext(patch.object(ert, 'prepared_store', return_value=nullcontext((self.home, [], None))))
        self.enterContext(patch.object(ert, 'write_inventory', return_value=self.home / 'inventory'))

    def invoke(self, run, *args, modules=False):
        argv = ['--binary', sys.executable, '--store', str(self.home), '--logs', str(self.logs), *args]
        if not modules:
            for path in self.files:
                argv.extend(['--file', str(path)])
        stdout, stderr = io.StringIO(), io.StringIO()
        with redirect_stdout(stdout), redirect_stderr(stderr), patch.object(ert, 'run_suite', run):
            code = ert.main(argv)
        return code, stdout.getvalue(), stderr.getvalue()

    def test_fail_fast_streams_logs_then_drains_only_started_files(self):
        first, fast, *queued = self.files
        started, written = Event(), Event()
        report = ert.report

        def observe(row, args):
            report(row, args)
            if row['path'] == fast:
                written.set()

        def run(path, *_):
            if path == first:
                started.set()
                self.assertTrue(written.wait(5), 'fast log waited for the first input')
                self.assertEqual(next(self.logs.iterdir()).read_text(), fast.name)
                return result(path)
            self.assertEqual(path, fast, 'queued suite ran after failure')
            self.assertTrue(started.wait(5))
            return result(path, 'fail')

        with patch.object(ert, 'report', observe):
            code, out, err = self.invoke(run, '--jobs', '2', '--json', '--fail-fast')
        data = json.loads(out)
        self.assertEqual((code, data['exit'], data['verdict'], data['partial']), (1, 1, 'failed', True), err)
        self.assertEqual((data['selected_files'], data['completed_files']), (4, 2))
        self.assertEqual(data['unstarted_files'], list(map(str, queued)))
        self.assertEqual([Path(r['log']).read_text() for r in data['files']], [first.name, fast.name])
        self.assertEqual(data['counts']['failing_files'], 1)
        self.assertFalse(self.cache.exists())

    def test_quiet_keeps_slow_and_failure_details_and_summary(self):
        def run(path, *_):
            status = ('pass', 'skip', 'empty', 'fail')[self.files.index(path)]
            return dict(result(path, status), slow=[(2.5, 'busy')] if status == 'pass' else [])
        code, out, _ = self.invoke(run, '--quiet')
        self.assertEqual(code, 1)
        self.assertEqual([line.split()[0] for line in out.splitlines()], ['FAIL', 'd.el', 'ERT', 'ERT'])
        self.assertIn('ERT slow: 2.5s CPU busy', out)
        self.assertIn('ERT complete: files=4', out)
        self.assertEqual(len(list(self.logs.iterdir())), 4)

    def test_serial_stops_on_timeout_or_incomplete_and_preserves_input_order(self):
        for status in ('timeout', 'incomplete'):
            ran = []
            def run(path, *_):
                ran.append(path)
                return result(path, 'skip' if path == self.files[0] else status)
            code, out, _ = self.invoke(run, '--jobs', '1', '--fail-fast')
            self.assertEqual(ran, self.files[:2])
            self.assertEqual(code, 1)
            self.assertIn('unstarted=2', out)

    def test_unexpected_pass_is_a_failure_even_with_zero_failed_bodies(self):
        output = """ERT-SCOREBOARD {"event":"selected","names":["x","s"]}
ERT-SCOREBOARD {"event":"started","test":"x"}
ERT-SCOREBOARD {"event":"result","test":"x","outcome":"passed","as_expected":false,"cpu":2,"vacuous_void_function":[]}
ERT-SCOREBOARD {"event":"started","test":"s"}
ERT-SCOREBOARD {"event":"result","test":"s","outcome":"skipped","as_expected":false,"vacuous_void_function":[]}
Ran 2 tests, 0 results as expected, 1 unexpected, 1 skipped (date, 0.001 sec)
ERT-SCOREBOARD {"event":"done"}
"""
        def run(path, *_):
            return dict(ert.verdict(output, 1), path=path, elapsed=3, output=output)
        code, out, _ = self.invoke(run, '--jobs', '1', '--fail-fast', '--json')
        data = json.loads(out)
        self.assertEqual((code, data['counts']['failed'], data['counts']['skipped']), (1, 0, 1))
        failure, = data['failures']
        self.assertEqual((failure['test'], failure['outcome']), ('x', 'passed'))
        self.assertEqual(data['slow'], [dict(file=str(self.files[0]), test='x', cpu=2)])

    def test_interruption_reports_signal_and_unstarted_files(self):
        def run(path, *args):
            if args[-1]():
                return None
            signal.raise_signal(signal.SIGTERM)
            return result(path, 'incomplete')
        code, out, _ = self.invoke(run, '--jobs', '1', '--json')
        data = json.loads(out)
        self.assertEqual((code, data['exit'], data['partial']), (143, 143, True))
        self.assertEqual(data['unstarted_files'], list(map(str, self.files[1:])))
        self.assertFalse(self.cache.exists())

    def test_module_union_overrides_environment_and_rejects_unknown_members(self):
        os.environ['MODULE'] = 'gnosis-agent-romacs'
        first, second = 'gnosis-agent-romacs', 'romacs-agent-log-attach'
        def run(path, *_):
            return result(path)
        code, out, _ = self.invoke(run, '--json', modules=True)
        self.assertEqual((code, list(json.loads(out)['module_files'])), (0, [first]))
        os.environ['MODULE'] = 'missing'
        flags = ['--module', second, '--module', first, '--module', second, '--json']
        with patch.object(ert, 'run_files', wraps=ert.run_files) as runs:
            code, out, err = self.invoke(run, *flags, modules=True)
        runs.assert_called_once()
        data = json.loads(out)
        self.assertEqual((code, data['completed_files'], set(data['module_files'])), (0, 2, {first, second}), err)
        code, out, err = self.invoke(run, *flags, '--module', 'missing', modules=True)
        self.assertEqual((code, json.loads(out)['exit']), (2, 2))
        self.assertIn('missing', err)

    def test_cache_uses_only_whole_successes_and_survives_bad_storage(self):
        self.cache.write_bytes(b'\xff')
        def run(path, *_):
            index = self.files.index(path)
            return result(path, ('pass', 'skip', 'empty', 'fail')[index], index + 1)
        self.invoke(run)
        known = json.loads(self.cache.read_text())
        self.assertEqual(known, {str(self.files[0]): 1, str(self.files[1]): 2})
        self.files[3].write_text(' ' * 100)
        self.assertEqual(schedule.dispatch_order(self.files, 2, known, ert.shown), [1, 0, 3, 2])
        self.assertEqual(schedule.dispatch_order(self.files, 1, known, ert.shown), [0, 1, 2, 3])
        self.invoke(lambda path, *_: result(path, elapsed=9), '--selector', 'fixture')
        self.assertEqual(json.loads(self.cache.read_text()), known)
        self.cache.unlink()
        self.cache.mkdir()
        code, out, _ = self.invoke(lambda path, *_: result(path), '--json')
        self.assertEqual((code, json.loads(out)['completed_files']), (0, 4))

    def test_job_precedence(self):
        with patch.object(os, 'cpu_count', return_value=64):
            self.assertEqual(ert.arguments([])[1].jobs, 16)
            os.environ['JOBS'] = '3'
            self.assertEqual(ert.arguments([])[1].jobs, 3)
            self.assertEqual(ert.arguments(['--jobs', '2'])[1].jobs, 2)

    def test_darwin_runs_directly_and_stops_the_session_on_timeout(self):
        log = self.home / 'output'
        def host(form, timeout):
            return ert.run_host([sys.executable, '-c', form], os.environ, self.home, log, timeout, lambda: False)
        with (patch.object(sys, 'platform', 'darwin'), patch.object(ert, 'REAPER', self.home / 'missing'),
              patch.object(os, 'killpg', wraps=os.killpg) as stop):
            self.assertEqual(host('import os; print(os.getpid() == os.getsid(0))', 10), 0)
            self.assertEqual(log.read_text().strip(), 'True')
            self.assertIsNone(host('import signal; signal.pause()', 0))
            stop.assert_called_once()


if __name__ == '__main__':
    unittest.main()
