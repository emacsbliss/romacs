"""Plant defects in Lisp one at a time and say which the ERT suites catch.

A plant replaces one exact text, which its file holds once, by another. The
plants run in a detached worktree of a commit, made on disk for the run and
removed after it, so the caller's checkout is never written. Each distinct test
selection first runs without a plant: only a selection that passes there can
judge one.

A plant's outcome:
  killed        a test that ran failed an assertion
  killed_error  a test that ran failed, but only by a signalled error or a quit
  survived      the tests that ran without the plant ran again and passed
  error_load    the plant is broken code, not a defect: every suite stopped at
                a Lisp error it printed before its first test (LOAD_ERRORS), or
                tests failed only by what such code signals (CODE_ERRORS)
  invalid       no verdict: the file is behind a link, the text is missing or
                repeated, the planted file does not read, the control failed, a
                suite timed out, lost its host or never ran, or a suite
                selected or skipped tests of other names than in the control,
                whatever failed besides
The first two are caught, and the table gives the error of the second to read.
tools/plant-check is the command.
"""
from contextlib import contextmanager, suppress
from dataclasses import dataclass, field
import json
import os
import re
from pathlib import Path, PurePosixPath
import subprocess
import sys
import tempfile
import time

sys.path.insert(0, str(Path(__file__).resolve().parent))
import git_changes  # noqa: E402
import lisp_functions  # noqa: E402
from ert_report import PREFIX  # noqa: E402

KILLED, KILLED_ERROR, SURVIVED = 'killed', 'killed_error', 'survived'
ERROR_LOAD, INVALID = 'error_load', 'invalid'
CAUGHT = (KILLED, KILLED_ERROR)
OUTCOMES = (KILLED, KILLED_ERROR, SURVIVED, ERROR_LOAD, INVALID)
SELECTORS = ('file', 'module', 'related')
# A failed test's condition as lisp/elisp/test/ert-report.el writes it: the `should' form that
# failed, or a message and under it the condition itself.
ASSERTION = re.compile(r'\A\s*\(should(?:-not|-error)?\s|^\s*\(ert-test-failed\s', re.MULTILINE)
CODE_ERRORS = re.compile(r'^\s*\((?:void-function|void-variable|invalid-function|invalid-read-syntax|end-of-file)\b',
                         re.MULTILINE)
# What the ERT runner takes from the environment, which would change the selection.
RUNNER_SETTINGS = ('TEST_FILES', 'MODULE', 'SELECTOR', 'ROMACS_TEST_COMPILED', 'ROMACS_TEST_STORE')
# What a batch host prints of an error that ends the loading of a file. An error with a text of its
# own says too little: a host that was killed may have printed as much.
LOAD_ERRORS = re.compile(r"^(?:Symbol.s (?:function definition|value as variable) is void: |Cannot open load file: "
                         r'|Invalid (?:function|read syntax): |Wrong (?:type argument|number of arguments): '
                         r'|.*(?:Eager macro-expansion failure: |: line \d+ form \d+: ))', re.MULTILINE)
WHY_LENGTH = 300


class SpecError(ValueError):
    """The plant list itself is wrong, so nothing ran."""


@dataclass(frozen=True)
class Plant:
    id: str
    file: str
    original: str
    mutated: str
    tests: tuple[str, ...]  # The ERT runner's selection arguments.


@dataclass(frozen=True)
class Verdict:
    outcome: str
    reason: str = ''
    failed: tuple[str, ...] = ()  # The tests that failed, those by an assertion first.


@dataclass(frozen=True)
class Run:
    """One run of the ERT runner: its JSON report, or None and why there is none."""
    report: dict | None
    error: str = ''
    seconds: float = 0.0


@dataclass(frozen=True)
class Result:
    plant: Plant
    verdict: Verdict
    line: int | None = None
    run: Run = field(default_factory=lambda: Run(None))


# The plant list.

def inside(path):
    """Whether PATH, as given, is relative and stays under the root."""
    parts = PurePosixPath(path)
    return bool(path) and not parts.is_absolute() and '..' not in parts.parts


def selection(tests):
    """The runner's arguments for TESTS, {selector: name or [names]}."""
    if not isinstance(tests, dict) or not tests or set(tests) - set(SELECTORS):
        raise SpecError(f'`tests\' needs one or more of {", ".join(SELECTORS)}, not {tests!r}')
    if 'related' in tests and len(tests) > 1:
        raise SpecError('`related\' cannot be combined with `file\' or `module\'')
    named = {key: [names] if isinstance(names, str) else names for key, names in tests.items()}
    for key, names in named.items():
        if not isinstance(names, list) or not names or not all(isinstance(name, str) and name for name in names):
            raise SpecError(f'`{key}\' needs a name or a list of names, not {tests[key]!r}')
        if key != 'module' and not all(map(inside, names)):
            raise SpecError(f'`{key}\' needs paths from the root, not {names}')
    return tuple(arg for key in SELECTORS for name in named.get(key, ()) for arg in (f'--{key}', name))


def plant(row):
    """The Plant of ROW, one object of the list."""
    texts = ('id', 'file', 'original', 'mutated')
    if not isinstance(row, dict) or set(row) != {*texts, 'tests'}:
        raise SpecError(f'a plant has exactly {", ".join(texts)} and tests: {row!r}')
    if not all(isinstance(row[key], str) for key in texts) or not row['id'] or not row['original']:
        raise SpecError(f'plant {row["id"]!r}: {", ".join(texts)} are strings, only `mutated\' may be empty')
    if row['original'] == row['mutated']:
        raise SpecError(f'plant {row["id"]}: `original\' and `mutated\' are the same')
    if not inside(row['file']) or not row['file'].endswith('.el'):
        raise SpecError(f'plant {row["id"]}: {row["file"]!r} is no .el path from the root; '
                        'the ERT host is built already, so a plant elsewhere would never run')
    return Plant(*(row[key] for key in texts), selection(row['tests']))


def plants(rows):
    """The Plants of ROWS, a decoded list, whose ids differ."""
    if not isinstance(rows, list) or not rows:
        raise SpecError('the plants are a JSON list of one or more objects')
    found = [plant(row) for row in rows]
    repeated = sorted({p.id for p in found if sum(p.id == q.id for q in found) > 1})
    if repeated:
        raise SpecError(f'repeated plant ids: {", ".join(repeated)}')
    return found


# What a plant and a run mean.

def mutation(plant, text):
    """(the planted text, None) of TEXT, PLANT's file, or (None, why it cannot be planted)."""
    at = text.find(plant.original)
    if at < 0:
        return None, 'the original text is not in the file'
    if text.find(plant.original, at + 1) >= 0:
        return None, 'the original text is in the file more than once; give more of its context'
    planted = text[:at] + plant.mutated + text[at + len(plant.original):]
    try:
        lisp_functions.read(planted)
    except lisp_functions.ReadError as error:
        return None, f'the planted file does not read: {error}'
    return planted, None


def severity(condition):
    """How much a failed test's CONDITION says of a plant: KILLED, KILLED_ERROR or ERROR_LOAD."""
    return KILLED if ASSERTION.search(condition) else ERROR_LOAD if CODE_ERRORS.search(condition) else KILLED_ERROR


def failures(report):
    """The Verdict that REPORT's failed tests give, the most telling first, or None."""
    order = (KILLED, KILLED_ERROR, ERROR_LOAD)
    rows = sorted(report['failures'], key=lambda row: order.index(severity(row['reason'])))
    return Verdict(severity(rows[0]['reason']), ' '.join(rows[0]['reason'].split())[:WHY_LENGTH],
                   tuple(row['test'] for row in rows)) if rows else None


def unfinished(report):
    """What ended each file of REPORT that has no whole result."""
    return '; '.join(f'{row["file"]}: {row["reason"]}: {" ".join(row["output"].split())[-WHY_LENGTH:]}'
                     for row in report['files'] if row['status'] in ('incomplete', 'timeout'))


def whole(report):
    """Whether every suite REPORT selected ran to its end."""
    counts = report['counts']
    named = sum(len(row['selected']) for row in report['files'])
    return not (report['partial'] or report['unstarted_files'] or counts['timeouts'] or counts['incomplete']) \
        and report['completed_files'] == report['selected_files'] and named == counts['selected']


def control_problem(run):
    """Why RUN, without a plant, cannot judge one, or None."""
    if run.report is None:
        return f'the control did not run: {run.error}'
    counts = run.report['counts']
    if run.report['exit'] == 0 and whole(run.report) and counts['passed'] > 0:
        return None
    failed = failures(run.report)
    why = unfinished(run.report) or failed and ', '.join(failed.failed) or run.report['reason'] or 'no test passed'
    return f'the control failed: {why}'


def unloaded(report):
    """Whether every suite of REPORT stopped at a load error, with no test started."""
    return report['completed_files'] == report['selected_files'] and all(
        row['status'] == 'incomplete' and not row['began'] and LOAD_ERRORS.search(row['output'])
        for row in report['files'])


def chosen(report):
    """{(suite, `selected' or `skipped', test)} of REPORT, which a plant may not change."""
    return {(row['file'], how, test) for row in report['files'] for how in ('selected', 'skipped') for test in row[how]}


def judge(control, run):
    """The Verdict of RUN, a plant's, against CONTROL, the same selection's passing run."""
    if run.report is None:
        return Verdict(INVALID, f'the runner gave no report: {run.error}')
    report = run.report
    if not whole(report):
        return Verdict(ERROR_LOAD if unloaded(report) else INVALID, unfinished(report) or 'some suites did not run')
    if changed := chosen(report) ^ chosen(control.report):
        told = ', '.join(f'{test} ({how})' for _, how, test in sorted(changed))
        return Verdict(INVALID, f'other tests ran than in the control: {told}'[:WHY_LENGTH])
    if failed := failures(report):
        return failed
    if report['exit']:
        return Verdict(INVALID, report['reason'] or f'the runner ended with {report["exit"]}')
    return Verdict(SURVIVED)


# The worktree and the ERT runner.

def environment(scratch):
    """The environment of a run whose temporary files go to SCRATCH, no caller's Git or ERT settings in it."""
    dropped = {*git_changes.REDIRECTORS, *RUNNER_SETTINGS}
    return {**{key: value for key, value in os.environ.items() if key not in dropped}, 'TMPDIR': str(scratch)}


def git(root, *args):
    """What a Git command prints in ROOT, no hook run and no redirecting variable kept."""
    env = {key: value for key, value in os.environ.items() if key not in git_changes.REDIRECTORS}
    done = subprocess.run(['git', '-c', 'core.hooksPath=/dev/null', *args], cwd=root, env=env,
                          capture_output=True, text=True)
    if done.returncode:
        raise RuntimeError(f'git {args[0]} failed in {root}: {done.stderr.strip()}')
    return done.stdout.strip()


@contextmanager
def overlay(root, commit, directory):
    """A detached worktree of ROOT's COMMIT in a new directory under DIRECTORY, and that directory."""
    with tempfile.TemporaryDirectory(prefix='plants-', dir=directory) as scratch:
        tree = Path(scratch) / 'tree'
        try:
            git(root, 'worktree', 'add', '--quiet', '--detach', str(tree), commit)
            (Path(scratch) / 'tmp').mkdir()
            yield tree, Path(scratch)
        finally:
            with suppress(RuntimeError):  # Git may have failed to make it, whose error says why.
                git(root, 'worktree', 'remove', '--force', str(tree))


@contextmanager
def planted(tree, path, text):
    """TREE with TEXT in PATH, put back to its commit after."""
    (tree / path).write_bytes(text.encode())
    try:
        yield
    finally:
        git(tree, 'reset', '--quiet', '--hard')
        git(tree, 'clean', '-fdq')


def event(line):
    """What the protocol LINE of a log says; nothing of one a host's end cut short."""
    try:
        return json.loads(line.removeprefix(PREFIX))
    except ValueError:
        return {}


def logged(log):
    """What a suite's LOG says: its own words, whether it reached its tests, and those it selected and
    skipped. The runner's report has no names, and of a host that ended early no counts."""
    lines = log.split('\n')
    events = [event(line) for line in lines if line.startswith(PREFIX)]
    return {'output': '\n'.join(line for line in lines if not line.startswith(PREFIX)), 'began': bool(events),
            'selected': [name for each in events if each.get('event') == 'selected' for name in each['names']],
            'skipped': [each['test'] for each in events if each.get('outcome') == 'skipped']}


def with_logs(report):
    """REPORT with what each suite's log says; one without a log says nothing."""
    def log(row):
        return Path(row['log']).read_text(encoding='utf-8', errors='replace') if 'log' in row else ''

    return {**report, 'files': [{**row, **logged(log(row))} for row in report['files']]}


def ert(binary, timeout, tree, scratch, tests):
    """The Run of the selection TESTS on TREE's Lisp, by TREE's own runner."""
    command = [sys.executable, '-B', str(tree / 'tools/test'), 'ert', '--json', '--binary', str(binary),
               '--store', str(scratch / 'store'), '--logs', str(scratch / 'logs'), '--timeout', str(timeout), *tests]
    started = time.monotonic()
    process = subprocess.Popen(command, cwd=tree, env=environment(scratch / 'tmp'), stdin=subprocess.DEVNULL,
                               stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, errors='replace')
    try:
        output, said = process.communicate()
    except BaseException:
        process.terminate()  # The runner ends its hosts.
        process.communicate()
        raise
    seconds = time.monotonic() - started
    try:
        return Run(with_logs(json.loads(output)), seconds=seconds)
    except ValueError:
        return Run(None, f'exit {process.returncode}: {said.strip()[-WHY_LENGTH:]}', seconds)


def source(tree, path):
    """(PATH's text in TREE, None) or (None, why it has none). A link could lead out of TREE, to a
    file of the caller's, so none may be on the way."""
    if (tree / path).resolve() != tree.resolve() / path:
        return None, f'{path} is behind a symbolic link; name the file itself'
    try:
        return (tree / path).read_bytes().decode(), None
    except (OSError, UnicodeDecodeError) as error:
        return None, f'cannot read {path}: {error}'


def check(plant, tree, control, run):
    """PLANT's Result in TREE. CONTROL gives its selection's Run without it, RUN one with it."""
    text, why = source(tree, plant.file)
    changed, why = mutation(plant, text) if why is None else (None, why)
    if why:
        return Result(plant, Verdict(INVALID, why))
    line = text.count('\n', 0, text.find(plant.original)) + 1
    clean = control(plant.tests)
    if why := control_problem(clean):
        return Result(plant, Verdict(INVALID, why), line)
    with planted(tree, plant.file, changed):
        ran = run(plant.tests)
    return Result(plant, judge(clean, ran), line, ran)


def check_all(root, commit, found, directory, run, report=lambda result: None):
    """The Results of the plants FOUND on COMMIT, and {selection: its control Run}. RUN takes the
    worktree, its scratch directory and a selection. REPORT hears each result as it comes."""
    controls, results = {}, []
    with overlay(root, commit, directory) as (tree, scratch):
        def control(tests):
            if tests not in controls:
                controls[tests] = run(tree, scratch, tests)
            return controls[tests]

        for each in found:
            results.append(check(each, tree, control, lambda tests: run(tree, scratch, tests)))
            report(results[-1])
    return results, controls


# What the caller reads.

def tally(results):
    return {outcome: sum(result.verdict.outcome == outcome for result in results) for outcome in OUTCOMES}


def exit_code(results):
    """0 when every plant was caught, 1 when one survived, 2 when one has no verdict."""
    counts = tally(results)
    return 2 if counts[INVALID] or counts[ERROR_LOAD] else 1 if counts[SURVIVED] else 0


def row(result):
    """One line of the table."""
    verdict = result.verdict
    place = f'{result.plant.file}:{result.line}' if result.line else result.plant.file
    detail = '  '.join(filter(None, (', '.join(verdict.failed), verdict.reason if verdict.outcome != KILLED else '')))
    return f'{result.plant.id:8} {verdict.outcome:12} {result.run.seconds:6.1f}s  {place}  {detail}'.rstrip()


def summary(results):
    """The table's last line."""
    counts = tally(results)
    return (f'plants: {sum(counts[outcome] for outcome in CAUGHT)}/{len(results)} caught: '
            + ', '.join(f'{n} {outcome}' for outcome, n in counts.items() if n))


def document(results, controls, commit, binary):
    """The JSON of a run."""
    def told(run):
        return {'seconds': round(run.seconds, 1), 'counts': run.report['counts'] if run.report else None}

    return {'commit': commit, 'binary': str(binary), 'exit': exit_code(results), 'outcomes': tally(results),
            'controls': [{'tests': tests, 'problem': control_problem(run), **told(run)}
                         for tests, run in controls.items()],
            'plants': [{'id': r.plant.id, 'file': r.plant.file, 'line': r.line, 'tests': r.plant.tests,
                        'outcome': r.verdict.outcome, 'reason': r.verdict.reason, 'failed': r.verdict.failed,
                        **told(r.run)} for r in results]}
