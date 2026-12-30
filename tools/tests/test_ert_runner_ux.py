"""ERT CLI and scheduling contracts, without a built editor."""
from contextlib import nullcontext, redirect_stderr, redirect_stdout
import errno
import io
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
from threading import Event, main_thread
import time
import unittest
from unittest.mock import Mock, patch

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/lib'))
import ert_runner as ert  # noqa: E402
import ert_schedule as schedule  # noqa: E402

FAILED = """ERT-SCOREBOARD {"event":"selected","names":["bad"]}
ERT-SCOREBOARD {"event":"started","test":"bad"}
ERT-SCOREBOARD {"event":"result","test":"bad","outcome":"failed","as_expected":false,"vacuous_void_function":[],"condition":"oops","backtrace":"frame","truncated":true}
"""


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
            # As from outside: only the main thread runs handlers, and a signal to this one leaves it waiting.
            signal.pthread_kill(main_thread().ident, signal.SIGTERM)
            deadline = time.monotonic() + 5
            while not args[-1]() and time.monotonic() < deadline:
                time.sleep(0.001)
            return result(path, 'incomplete')
        code, out, _ = self.invoke(run, '--jobs', '1', '--json')
        data = json.loads(out)
        self.assertEqual((code, data['exit'], data['partial']), (143, 143, True))
        self.assertEqual(data['unstarted_files'], list(map(str, self.files[1:])))
        self.assertFalse(self.cache.exists())

    def cli(self, *args):
        command = [sys.executable, '-IB', 'tools/test', 'ert', '--file', self.files[0],
                   '--store', self.home, '--binary', sys.executable, '--json', *args]
        run = subprocess.run(command, cwd=ROOT, capture_output=True, text=True, timeout=30)
        self.assertNotIn('Traceback', run.stderr)
        data = json.loads(run.stdout)
        self.assertEqual(data['exit'], run.returncode)
        return data

    def test_single_failed_host_keeps_diagnostics_and_is_not_partial(self):
        host = self.home / 'host'
        output = FAILED + """Ran 1 tests, 0 results as expected, 1 unexpected (date, 0.001 sec)
ERT-SCOREBOARD {"event":"done"}
"""
        host.write_text(f'#!{sys.executable}\nimport sys\nif "--world-build" not in sys.argv:\n'
                        f'    print({output!r})\nsys.exit(1)\n')
        host.chmod(0o700)
        data = self.cli('--binary', host, '--fail-fast')
        self.assertEqual(data['exit'], 1)
        failure, = data['failures']
        self.assertEqual(failure, dict(file=str(self.files[0]), test='bad', outcome='failed',
                                       reason='oops', condition='oops', backtrace='frame', truncated=True))
        self.assertFalse(data['partial'])
        self.assertEqual(data['unstarted_files'], [])

    def test_stopped_host_retains_results_before_the_unfinished_test(self):
        output = FAILED.replace('["bad"]', '["bad","hang"]') + 'ERT-SCOREBOARD {"event":"started","test":"hang"}\n'
        argv = ['--binary', sys.executable, '--store', str(self.home), '--file', str(self.files[0]), '--json']
        for sig, status, code in ((None, 'timeout', 1), (signal.SIGTERM, 'incomplete', 143)):
            stopped = Event()
            def stop(command, env, home, log, timeout, interrupted, warnings=None):
                log.write_text(output)
                stopped.set()
            stdout = io.StringIO()
            with self.subTest(status=status), redirect_stdout(stdout), patch.object(ert, 'run_host', stop):
                self.assertEqual(ert.execute(argv, lambda: sig if stopped.is_set() else None), code)
                data = json.loads(stdout.getvalue())
                row, = data['files']
                self.assertEqual((row['status'], data['partial']), (status, bool(sig)))
                self.assertIn('interrupted' if sig else 'no result within', row['reason'])
                counts = dict(selected=2, started=2, completed=1, passed=0, failed=1, skipped=0)
                self.assertEqual(row['counts'], counts)
                self.assertEqual({key: data['counts'][key] for key in counts}, counts)
                self.assertEqual(data['failures'][0]['condition'], 'oops')
                self.assertEqual(data['failures'][0]['backtrace'], 'frame')

    def test_setup_path_errors_are_json(self):
        for option in ('--logs', '--store'):
            with self.subTest(option=option):
                data = self.cli(option, self.files[1])
                self.assertEqual((data['exit'], data['verdict'], data['partial']), (2, 'incomplete', True))
                self.assertIn(str(self.files[1]), data['reason'])
                self.assertEqual(data['unstarted_files'], [str(self.files[0])])

    def test_full_log_disk_does_not_erase_finished_suites(self):
        self.files = self.files[:2]
        write = Path.write_text
        def full(path, text, **kwargs):
            if path.parent == self.logs and text == self.files[1].name:
                raise OSError(errno.ENOSPC, os.strerror(errno.ENOSPC), str(path))
            return write(path, text, **kwargs)
        with patch.object(Path, 'write_text', full):
            code, out, _ = self.invoke(lambda path, *_: result(path), '--jobs', '1', '--json')
        data = json.loads(out)
        self.assertEqual((code, data['completed_files'], data['unstarted_files']), (2, 2, []))
        first, second = data['files']
        self.assertEqual(Path(first['log']).read_text(), self.files[0].name)
        self.assertEqual((first['status'], second['status']), ('pass', 'incomplete'))
        self.assertNotIn('log', second)
        self.assertIn(os.strerror(errno.ENOSPC), second['reason'])
        self.assertEqual(data['counts']['completed'], 2)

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

    def test_allow_missing_modules_keeps_inventory_even_when_none_run(self):
        module = 'gnosis-agent-romacs'
        flags = ['--json', '--allow-missing-modules', '--module', 'missing']
        run = Mock(side_effect=lambda path, *_: result(path))
        code, out, err = self.invoke(run, *flags, '--module', module, modules=True)
        data = json.loads(out)
        self.assertEqual((code, data['completed_files']), (0, 1), err)
        run.assert_called_once()
        self.assertEqual(data['module_files'], {'missing': [], module: [data['files'][0]['file']]})
        code, out, _ = self.invoke(run, *flags, '--module', 'absent', modules=True)
        data = json.loads(out)
        self.assertEqual((code, data['exit'], data['selected_files']), (2, 2, 0))
        self.assertEqual(data['module_files'], {'missing': [], 'absent': []})
        run.assert_called_once()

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

    def test_later_suite_oserror_preserves_earlier_json_failures(self):
        self.files = self.files[:2]
        def run(path, *_):
            if path == self.files[0]:
                return dict(result(path, 'fail'), failures=[dict(test='bad', outcome='failed', reason='oops')])
            raise FileNotFoundError(errno.ENOENT, os.strerror(errno.ENOENT), str(path))
        code, out, _ = self.invoke(run, '--jobs', '1', '--json')
        data = json.loads(out)
        self.assertEqual((code, data['completed_files'], data['unstarted_files']), (1, 2, []))
        self.assertEqual([r['status'] for r in data['files']], ['fail', 'incomplete'])
        self.assertEqual(data['failures'], [dict(file=str(self.files[0]), test='bad', outcome='failed', reason='oops')])
        self.assertIn(os.strerror(errno.ENOENT), data['files'][1]['reason'])

    def test_json_without_logs_keeps_bounded_output_tail_on_crash(self):
        host = self.home / 'crash-host'
        host.write_text(f'#!{sys.executable}\nimport sys\n'
                        f'if "--world-build" not in sys.argv:\n'
                        f'    print("fatal startup boom")\nsys.exit(2)\n')
        host.chmod(0o700)
        data = self.cli('--binary', host)
        self.assertEqual(data['exit'], 1)
        row, = data['files']
        self.assertEqual(row['status'], 'incomplete')
        self.assertIn('fatal startup boom', row['output'])

    def test_storage_reason_ignores_protocol_rows(self):
        message = 'No space left on device'
        output = FAILED.replace('oops', message)
        self.assertIsNone(ert.storage_fault(self.files[0], output, self.home))
        diagnostic = f'Write error: {message}'
        self.assertEqual(ert.storage_fault(self.files[0], output + diagnostic, self.home), diagnostic)

    def test_cleanup_survives_non_utf8_bytes_in_both_ps_scans(self):
        ps = self.home / 'ps'
        tagged = os.getpid() + 1
        ps.write_text(f"""#!{sys.executable}
import os, sys
os.write(1, b"101 100\\n\\xff\\n" if '-eo' in sys.argv else b"{tagged} child \\xff ROMACS_ERT_RUN=fixture\\n")
""")
        ps.chmod(0o700)
        with (patch.dict(os.environ, PATH=str(self.home)), patch.object(os, 'killpg') as group,
              patch.object(os, 'kill', side_effect=ProcessLookupError) as kill):
            self.assertEqual(schedule.end_tree(Mock(pid=100, returncode=1), 'fixture'), [])
        group.assert_called_once_with(100, signal.SIGKILL)
        for pid in (101, tagged):
            kill.assert_any_call(pid, signal.SIGKILL)

    def test_darwin_cleanup_warns_without_losing_host_status(self):
        process = Mock(pid=100, returncode=1)
        process.wait.side_effect = [subprocess.TimeoutExpired('host', 0.2), 1]

        def ps(command, **kwargs):
            if command[1] == 'ewwx':
                raise OSError('cannot scan environment')
            if process.wait.call_count == 1:
                return '101 100\n'
            raise subprocess.CalledProcessError(1, command)

        stderr = io.StringIO()
        with (patch.object(sys, 'platform', 'darwin'),
              patch.object(subprocess, 'Popen', return_value=process), patch.object(os, 'killpg'),
              patch.object(os, 'kill'), patch.object(subprocess, 'check_output', ps),
              patch.object(schedule, 'time') as clock, redirect_stderr(stderr)):
            clock.monotonic.side_effect = [0, 2]
            self.assertEqual(ert.run_host(['host'], {}, self.home, self.home / 'output', 10, lambda: False), 1)
        self.assertIn('ps', stderr.getvalue())
        self.assertIn('cannot scan environment', stderr.getvalue())
        self.assertIn('non-zero', stderr.getvalue())
        self.assertIn('101', stderr.getvalue())

    def test_json_preserves_incomplete_reason_and_cleanup_warnings(self):
        unmapped = ert.ROOT / 'lisp/unmapped-demo.el'
        suite = ert.ROOT / 'test/demo-tests.el'
        skipped = dict(ert.NOTHING, path=suite, status='skip', reason=None, elapsed=0.1,
                       selected=2, started=2, completed=2, skipped=2, local=False,
                       warnings=['host 99 cleanup: ps scan failed'])
        stdout, stderr = io.StringIO(), io.StringIO()
        args = type('Args', (), {'json': True, 'module_files': {}})()
        with redirect_stdout(stdout), redirect_stderr(stderr):
            code = ert.summarize([skipped], {unmapped: set()}, 0.0, args, [suite])
        self.assertEqual(code, 2)
        payload = json.loads(stdout.getvalue())
        self.assertEqual(payload['verdict'], 'incomplete')
        self.assertIn('no related suites for lisp/unmapped-demo.el', payload['reason'])
        self.assertIn('All selected tests skipped', payload['reason'])
        self.assertEqual(payload['warnings'], ['host 99 cleanup: ps scan failed'])

    def test_json_all_unmapped_related_keeps_specific_path(self):
        stdout, stderr = io.StringIO(), io.StringIO()
        argv = ['--json', '--related', 'tools/lib/romacs-real-ert-reporter.el']
        with redirect_stdout(stdout), redirect_stderr(stderr):
            code = ert.execute(argv, lambda: None)
        self.assertEqual(code, 2)
        payload = json.loads(stdout.getvalue())
        self.assertEqual(payload['verdict'], 'incomplete')
        self.assertIn('tools/lib/romacs-real-ert-reporter.el', payload['reason'])

    def test_timed_out_ps_preserves_detached_children_from_earlier_polls(self):
        process = Mock(pid=100, returncode=0)
        watch = schedule.ChildWatch()
        scans = iter(['101 100\n', '101 1\n'])

        def ps(command, **kwargs):
            timeout = kwargs.get('timeout')
            self.assertTrue(timeout and 0 < timeout <= 2, command)
            if output := next(scans, None):
                return output
            raise subprocess.TimeoutExpired(command, timeout)

        with (patch.object(subprocess, 'check_output', ps), patch.object(os, 'killpg'),
              patch.object(os, 'kill', side_effect=ProcessLookupError) as kill):
            for _ in range(3):
                watch.poll(process.pid)
            warnings = schedule.end_tree(process, 'test', watch)
        kill.assert_any_call(101, signal.SIGKILL)
        self.assertTrue(any('timed out' in w for w in warnings), warnings)

    def test_darwin_cleans_up_separate_session_and_normal_exit_children(self):
        log = self.home / 'output'
        pidfile = self.home / 'child.pid'
        def host(form, timeout, interrupted=lambda: False):
            return ert.run_host([sys.executable, '-c', form], os.environ, self.home, log, timeout, interrupted)
        child_script = 'import time; time.sleep(30)'
        spawn_detached_hang = (
            f'import pathlib, signal, subprocess, sys; '
            f'p = subprocess.Popen([sys.executable, "-c", {child_script!r}], start_new_session=True); '
            f'pathlib.Path({str(pidfile)!r}).write_text(str(p.pid)); signal.pause()')
        spawn_detached_exit = (
            f'import pathlib, subprocess, sys; '
            f'p = subprocess.Popen([sys.executable, "-c", {child_script!r}], start_new_session=True); '
            f'pathlib.Path({str(pidfile)!r}).write_text(str(p.pid))')
        spawn_same_pg_exit = (
            f'import pathlib, subprocess, sys; '
            f'p = subprocess.Popen([sys.executable, "-c", {child_script!r}]); '
            f'pathlib.Path({str(pidfile)!r}).write_text(str(p.pid))')
        pids = []
        with (patch.object(sys, 'platform', 'darwin'), patch.object(ert, 'REAPER', self.home / 'missing')):
            self.assertEqual(host('import os; print(os.getpid() == os.getsid(0))', 10), 0)
            self.assertEqual(log.read_text().strip(), 'True')
            pidfile.unlink(missing_ok=True)
            self.assertIsNone(host(spawn_detached_hang, 10, lambda: pidfile.exists()))
            pids.append(int(pidfile.read_text()))
            for script in (spawn_detached_exit, spawn_same_pg_exit):
                pidfile.unlink(missing_ok=True)
                self.assertEqual(host(script, 10), 0)
                pids.append(int(pidfile.read_text()))
        for pid in pids:
            with self.assertRaises(ProcessLookupError):
                os.kill(pid, 0)


if __name__ == '__main__':
    unittest.main()
