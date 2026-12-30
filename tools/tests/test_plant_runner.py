"""Only a test that ran and failed catches a plant, broken code is no defect, and no plant reaches the caller's files."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

TOOLS = Path(__file__).resolve().parents[1]
sys.path[:0] = [str(TOOLS / 'lib'), str(TOOLS / 'tests')]
import git_fixture  # noqa: E402
import plant_runner as runner  # noqa: E402

LISP, TESTS = 'lisp/a.el', 'test/romacs/lisp/a-tests.el'
SOURCE = '(defun a () (max 1 2))\n(defun b () (list 3 3))\n'
SUITE = '(ert-deftest a)\n(ert-deftest b)\n'
# Stands in for tools/test in the worktree: `a' and `b' of the suite assert what those are, and any other test fails.
ERT = '''
import json, pathlib, re, sys
assert sys.argv[1:3] == ['ert', '--json'] and sys.argv[-2:] == ['--file', 'test/romacs/lisp/a-tests.el']
text = pathlib.Path('lisp/a.el').read_text()
pathlib.Path('left-behind').write_text('x')
names = re.findall('ert-deftest (.+?)[)]', pathlib.Path('test/romacs/lisp/a-tests.el').read_text())
failed = [name for name in names if dict(a='(max 1 2)', b='(list 3 3)').get(name, 'absent') not in text]
log = pathlib.Path(sys.argv[sys.argv.index('--logs') + 1], 'log')
log.parent.mkdir(exist_ok=True)
log.write_text('ERT-SCOREBOARD ' + json.dumps(dict(event='selected', names=names)) + '\\n')
print(json.dumps(dict(
    exit=int(bool(failed)), reason=None, partial=False, selected_files=1, completed_files=1, unstarted_files=[],
    counts=dict(selected=2, started=2, passed=2 - len(failed), skipped=0, timeouts=0, incomplete=0),
    files=[dict(file='a-tests.el', status='fail' if failed else 'pass', reason=None, log=str(log))],
    failures=[dict(test=name, reason='  (should x)') for name in failed])))
'''


def plant(original='(max 1 2)', mutated='(max 1 3)', **fields):
    return {'id': 'P1', 'file': LISP, 'original': original, 'mutated': mutated, 'tests': {'file': TESTS}, **fields}


def ran(code=0, *, failed=(), status='pass', reason=None, output='', began=True, unstarted=(), names=None, **counts):
    """A Run whose report is what tools/test ert --json writes and its log says."""
    counts = {'selected': 9, 'started': 9, 'passed': 9, 'skipped': 0, 'timeouts': 0, 'incomplete': 0, **counts}
    selected = names or [f't{n}' for n in range(counts['selected'])]
    return runner.Run({'exit': code, 'reason': None, 'counts': counts, 'partial': bool(unstarted),
                       'selected_files': 1 + len(unstarted), 'completed_files': 1, 'unstarted_files': list(unstarted),
                       'files': [{'file': TESTS, 'status': status, 'reason': reason, 'output': output, 'began': began,
                                  'selected': selected, 'skipped': selected[:counts['skipped']]}],
                       'failures': [{'test': f't{n}', 'reason': why} for n, why in enumerate(failed)]})


# Conditions a real host reported, each with what it says of a plant.
CONDITIONS = {
    'killed': ('  (should (equal got \'(:time 100.0)))\n  form: (equal (:time 130.0) (:time 100.0))\n',
               "  (should-not (car '(1)))\n  form: (car (1))\n  value: 1\n",
               '  (should-error (ignore 1))\n  fail-reason: "did not signal an error"\n',
               '  Test failed: "words"\n  (ert-test-failed "words")\n'),
    'killed_error': ('  Wrong type argument: hash-table-p, nil\n  (wrong-type-argument hash-table-p nil)\n',
                     '  Boom 1\n  (error "Boom 1")\n', '  Quit\n  (quit)\n'),
    'error_load': ('  Symbol’s function definition is void: f\n  (void-function f)\n',
                   '  Symbol’s value as variable is void: v\n  (void-variable v)\n')}
ASSERTED, SIGNALLED, BROKEN = (CONDITIONS[kind][0] for kind in ('killed', 'killed_error', 'error_load'))
# A host that ended early, for which the runner counts no test whether or not one started.
LOST = dict(status='incomplete', reason='abnormal ERT process exit', selected=0, started=0, passed=0, incomplete=1)
# What real hosts printed whose suite could not load.
LOAD_ERRORS = ('/w/a-tests.el: line 3 form 3: reader: end-of-file reading Lisp at byte 13\n',
               'Eager macro-expansion failure: (error "inmacro")\n',
               'Cannot open load file: No such file or directory, no-such-lib\n',
               'loading\nSymbol’s function definition is void: no-such-fn\n', 'Wrong type argument: listp, 1\n')


class JudgeTest(unittest.TestCase):
    def outcome(self, run):
        return runner.judge(ran(), run).outcome

    def test_a_failure_is_judged_by_its_condition(self):
        for wanted, conditions in CONDITIONS.items():
            for condition in conditions:
                self.assertEqual(wanted, self.outcome(ran(1, failed=[condition], status='fail', passed=8)), condition)

    def test_a_run_without_a_whole_result_catches_nothing(self):
        for wanted, run in (
                ('killed', ran(1, failed=[BROKEN, SIGNALLED, ASSERTED], status='fail', passed=6)),
                ('killed_error', ran(1, failed=[BROKEN, SIGNALLED], status='fail', passed=7)),
                ('survived', ran()),
                ('invalid', ran(1, status='timeout', reason='no result within 300s', started=3, passed=2, timeouts=1)),
                ('invalid', ran(1, failed=[ASSERTED], status='timeout', reason='late', passed=2, timeouts=1)),
                ('invalid', ran(1, failed=[ASSERTED], status='incomplete', reason='lost', passed=2, incomplete=1)),
                ('invalid', ran(1, failed=[ASSERTED], status='fail', passed=8, unstarted=['b-tests.el'])),
                ('invalid', ran(unstarted=['b-tests.el'])),
                ('invalid', ran(1, status='incomplete', reason='abnormal ERT process exit', started=3, incomplete=1)),
                ('invalid', ran(2, selected=0, started=0, passed=0)),
                ('invalid', runner.Run(None, 'exit 137: '))):
            self.assertEqual(wanted, self.outcome(run), run)

    def test_a_host_that_ended_early_shows_a_load_error_only_before_its_first_test(self):
        for said in LOAD_ERRORS:
            self.assertEqual('error_load', self.outcome(ran(1, **LOST, output=said, began=False)), said)
            self.assertEqual('invalid', self.outcome(ran(1, **LOST, output=said, began=True)), said)
        for said in ('', 'Loading mail...\n'):    # As after (kill-emacs 17).
            self.assertEqual('invalid', self.outcome(ran(1, **LOST, output=said, began=False)), said)

    def test_a_plant_that_drops_or_skips_tests_has_no_verdict_whatever_failed(self):
        for failed in ((), (ASSERTED,), (SIGNALLED,)):
            code, status = (1, 'fail') if failed else (0, 'pass')
            for counts in (dict(selected=8, started=8), dict(skipped=1), dict(names=[f't{n}' for n in range(1, 10)])):
                self.assertEqual('invalid', self.outcome(ran(code, failed=failed, status=status, **counts)), counts)

    def test_the_same_number_of_skips_of_other_tests_is_no_match(self):
        def skipping(test):
            run = ran(1, failed=[ASSERTED], status='fail', skipped=1)
            run.report['files'][0]['skipped'] = [test]
            return run

        self.assertEqual('invalid', runner.judge(skipping('t1'), skipping('t2')).outcome)

    def test_a_log_names_the_tests_and_one_cut_short_still_tells_they_began(self):
        log = ('loading\nERT-SCOREBOARD {"event":"selected","names":["a","b"]}\n'
               'ERT-SCOREBOARD {"event":"started","test":"a"}\n'
               'ERT-SCOREBOARD {"event":"result","test":"a","outcome":"skipped","as_expected":true}\n'
               'ERT-SCOREBOARD {"event":"sta')
        self.assertEqual({'output': 'loading', 'began': True, 'selected': ['a', 'b'], 'skipped': ['a']},
                         runner.logged(log))
        self.assertEqual({'output': 'loading', 'began': False, 'selected': [], 'skipped': []}, runner.logged('loading'))

    def test_a_run_whose_log_is_lost_neither_judges_nor_survives(self):
        lost = ran()
        lost.report['files'][0]['selected'] = []
        self.assertIsNotNone(runner.control_problem(lost))
        self.assertEqual('invalid', runner.judge(lost, lost).outcome)

    def test_a_control_must_pass_at_least_one_test(self):
        self.assertIsNone(runner.control_problem(ran()))
        for run in (ran(1, failed=[ASSERTED], status='fail', passed=8), ran(2, selected=0, started=0, passed=0),
                    ran(selected=9, passed=0, skipped=9), ran(1, **LOST, output='built for generation 8'),
                    runner.Run(None, 'exit 1: ')):
            self.assertIsNotNone(runner.control_problem(run), run)


class PlantsTest(unittest.TestCase):
    def test_a_text_that_is_missing_repeated_or_breaks_the_file_is_not_planted(self):
        for original, mutated, why in (('(min 1 2)', 'x', 'not in the file'), ('3', '4', 'more than once'),
                                       ('(max 1 2)', '(max 1 2', 'does not read')):
            text, said = runner.mutation(runner.plant(plant(original, mutated)), SOURCE)
            self.assertIsNone(text)
            self.assertIn(why, said)
        self.assertEqual((SOURCE.replace('(max 1 2)', ''), None),
                         runner.mutation(runner.plant(plant(mutated='')), SOURCE))

    def test_a_list_that_could_plant_or_test_the_wrong_thing_is_refused(self):
        for rows in ([], [plant(), plant()], [plant(mutated='(max 1 2)')], [plant(original='')],
                     [plant(file='crates/a/src/lib.rs')], [plant(file=f'../x/{LISP}')], [plant(tests={})],
                     [plant(tests={'file': f'/root/{TESTS}'})], [plant(tests={'related': LISP, 'module': 'a'})]):
            with self.assertRaises(runner.SpecError, msg=rows):
                runner.plants(rows)


class CommandTest(unittest.TestCase):
    """tools/plant-check on a repository whose tools/test needs no host."""

    def setUp(self):
        git_fixture.clear_redirectors(self)
        made = tempfile.TemporaryDirectory()
        self.addCleanup(made.cleanup)
        self.root, self.scratch = Path(made.name, 'repo'), Path(made.name, 'scratch')
        self.scratch.mkdir()
        for name, text in ((LISP, SOURCE), (TESTS, SUITE), ('tools/test', ERT)):
            path = self.root / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text)
        git_fixture.git(self.root, 'init', '-q')
        self.commit()

    def commit(self):
        git_fixture.git(self.root, 'add', '-A')
        git_fixture.git(self.root, 'commit', '-q', '-m', 'c')

    def check(self, rows):
        """What tools/plant-check says of ROWS when its caller's environment names other tests and another repository."""
        done = subprocess.run([sys.executable, '-B', str(TOOLS / 'plant-check'), '-', '--json', '--root', str(self.root),
                               '--binary', sys.executable, '--tmp', str(self.scratch)], input=json.dumps(rows),
                              capture_output=True, text=True,
                              env={**os.environ, 'TEST_FILES': 'elsewhere.el', 'GIT_DIR': '/nowhere', 'GIT_INDEX_FILE': '/nowhere/i'})
        return done, json.loads(done.stdout)

    def test_each_plant_runs_alone_and_the_checkout_is_untouched(self):
        (self.root / LISP).write_text('uncommitted\n')
        done, told = self.check([plant(), plant('(list 3 3)', '(list 3 4)', id='P2'), plant('(defun a', '(defun  a', id='P3'),
                                 plant('absent', 'x', id='P4')])
        self.assertEqual([('killed', ['a']), ('killed', ['b']), ('survived', []), ('invalid', [])],
                         [(row['outcome'], row['failed']) for row in told['plants']], done.stderr)
        self.assertEqual((2, 1), (done.returncode, len(told['controls'])))
        self.assertIn('uncommitted changes are not under test', done.stderr)
        self.assertEqual('uncommitted\n', (self.root / LISP).read_text())
        self.assertEqual(1, git_fixture.git(self.root, 'worktree', 'list').count('\n'))
        self.assertEqual([], list(self.scratch.iterdir()))

    def test_a_plant_behind_a_link_out_of_the_worktree_is_refused(self):
        outside = self.root.parent / 'callers'
        outside.mkdir()
        (outside / 'a.el').write_text(SOURCE)
        (self.root / 'lisp/file.el').symlink_to(outside / 'a.el')
        (self.root / 'lisp/directory').symlink_to(outside)
        self.commit()
        _, told = self.check([plant(file='lisp/file.el'), plant(file='lisp/directory/a.el', id='P2')])
        self.assertEqual(['invalid'] * 2, [row['outcome'] for row in told['plants']])
        self.assertIn('symbolic link', told['plants'][0]['reason'])
        self.assertEqual(SOURCE, (outside / 'a.el').read_text())

    def test_a_failing_test_put_in_the_place_of_another_is_no_kill(self):
        done, told = self.check([plant('(ert-deftest a)', '(ert-deftest other)', file=TESTS)])
        self.assertEqual((2, 'invalid'), (done.returncode, told['plants'][0]['outcome']), done.stderr)
        self.assertIn('a (selected), other (selected)', told['plants'][0]['reason'])

    def test_a_survivor_fails_the_command(self):
        done, _ = self.check([plant('(defun a', '(defun  a')])
        self.assertEqual(1, done.returncode, done.stderr)


class CallerTest(unittest.TestCase):
    def test_the_callers_repository_is_untouched(self):
        git_fixture.check_outer_repository(self, 'test_plant_runner.CommandTest')


if __name__ == '__main__':
    unittest.main()
