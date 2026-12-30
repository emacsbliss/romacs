"""Integrity-checked GNU ERT batch reports (not the reduced mini harness).

Counts describe raw outcomes; :expected-result is retained independently in
``as_expected``.  A completed suite with unexpected results is a valid report,
not an execution-integrity error.  ReportError retains all captured diagnostics.
"""
from __future__ import annotations

import json
import os
import pathlib
import re
import subprocess

PREFIX = 'ERT-SCOREBOARD '
SUCCESS = ('pass', 'skip', 'empty')
NOTHING = dict(selected=0, started=0, completed=0, passed=0, failed=0, skipped=0)
DIAGNOSTICS = {'condition': str, 'backtrace': str, 'truncated': bool}
SUMMARY = re.compile(
    r'^Ran (\d+) tests, (\d+) results as expected, (\d+) unexpected'
    r'(?:, (\d+) skipped)? \([^\n]+, [0-9.]+ sec\)$')


class ReportError(ValueError):
    def __init__(self, message: str, output: str = '', evidence: dict | None = None):
        super().__init__(message)
        self.output = output
        self.evidence = evidence or dict(selected=[], started=[], terminal=[], results={},
                                        execution=dict(selected=0, started=0, terminal=0),
                                        complete=False)


class EmptySelection(ReportError):
    """A completed zero-test run. Only a multi-file runner can use it."""


def _inventory(row, require):
    names = row.get('names')
    require(isinstance(names, list)
            and all(isinstance(name, str) and name for name in names),
            'invalid selection inventory')
    require(len(set(names)) == len(names), 'duplicate selected identity')
    return names


def _start(name, names, started, results, require):
    # The inventory is unique and ordered. Checking the next slot also
    # excludes unknown and repeated names without rescanning either list.
    require(len(started) < len(names) and name == names[len(started)],
            'start differs from selected order')
    require(len(started) == len(results), 'start before previous terminal result')
    started.append(name)


def _record(row, started, results, require):
    name = row.get('test')
    require(started and name == started[-1] and len(started) == len(results) + 1,
            'result without matching start')
    require(row.get('outcome') in ('passed', 'failed', 'skipped', 'quit')
            and type(row.get('as_expected')) is bool, 'invalid ERT result')
    vacuous = row.get('vacuous_void_function')
    require(isinstance(vacuous, list) and all(isinstance(x, str) and x for x in vacuous),
            'invalid vacuous-pass evidence')
    result = dict(outcome=row['outcome'], as_expected=row['as_expected'])
    if 'defined_here' in row:
        require(type(row['defined_here']) is bool, 'invalid ERT suite ownership')
        result['defined_here'] = row['defined_here']
    if 'cpu' in row:
        require(type(row['cpu']) in (int, float), 'invalid ERT CPU time')
        result['cpu'] = row['cpu']
    for key, kind in DIAGNOSTICS.items():
        if key in row:
            require(type(row[key]) is kind, f'invalid ERT {key}')
            result[key] = row[key]
    if vacuous:
        result['vacuous_void_function'] = vacuous
    results[name] = result


def outcome_counts(results: dict) -> dict[str, int]:
    """Raw outcomes of the validated terminal rows, even if the host stopped."""
    return dict(passed=sum(row['outcome'] == 'passed' for row in results.values()),
                failed=sum(row['outcome'] in ('failed', 'quit') for row in results.values()),
                skipped=sum(row['outcome'] == 'skipped' for row in results.values()))


def unexpected(results: dict, output: str):
    """An expected failure counts as failed, but only unexpected outcomes fail the suite."""
    conditions = dict(re.findall(r'^Test (.+) condition:\n[ \t]+(.+)$', output, re.MULTILINE))
    for name, row in results.items():
        if not row['as_expected'] and row['outcome'] != 'skipped':
            detail = {k: row[k] for k in DIAGNOSTICS if k in row}
            reason = row.get('condition') or conditions.get(name) or f"unexpected {row['outcome']}"
            yield dict(test=name, outcome=row['outcome'], reason=reason, **detail)


def json_summary(results, files, counts, elapsed, slow, code, fault, shown, module_files) -> dict:
    """Describe completed and interrupted files without exposing protocol lines."""
    completed = {r['path'] for r in results}
    unstarted = [str(shown(p)) for p in files if p not in completed]
    rows, failures = [], []
    for result in results:
        path = str(shown(result['path']))
        row = dict(file=path, counts={k: result[k] for k in NOTHING})
        row.update({k: result[k] for k in ('status', 'reason', 'elapsed', 'log') if k in result})
        if result['status'] not in SUCCESS and 'log' not in row:
            tail = '\n'.join(l for l in result.get('output', '').split('\n') if not l.startswith(PREFIX)).strip()
            if tail:
                row['output'] = tail[-4000:]
        rows.append(row)
        failures.extend(dict(file=path, **item) for item in result.get('failures', ()))
    verdict = {0: 'passed', 1: 'failed', 2: 'incomplete'}.get(code, 'interrupted')
    if code == 2 and not fault:
        fault = next((r['reason'] for r in results if r.get('log_error')), None)
    warnings = [w for r in results for w in r.get('warnings', ())]
    return dict(verdict=verdict, exit=code, partial=bool(verdict == 'interrupted' or unstarted),
                reason=fault, warnings=warnings, counts=counts, elapsed=elapsed,
                selected_files=len(files), completed_files=len(rows), files=rows, failures=failures,
                unstarted_files=unstarted,
                module_files=module_files,
                slow=[dict(file=str(shown(p)), test=name, cpu=cpu) for cpu, name, p in slow])


def _summary(native_summary, results, returncode, require):
    total, expected, unexpected, skipped = native_summary
    require(total == len(results), 'native summary total differs from inventory')
    counts = outcome_counts(results)
    actual_skipped = counts['skipped']
    actual_expected = sum(row['as_expected'] and row['outcome'] != 'skipped'
                          for row in results.values())
    actual_unexpected = len(results) - actual_expected - actual_skipped
    require((expected, unexpected, skipped) == (actual_expected, actual_unexpected, actual_skipped),
            'native summary differs from result rows')
    require(returncode == int(unexpected > 0), 'exit status differs from native summary')
    return dict(counts, total=total)


def _events(output, evidence):
    for line in output.split('\n'):
        if line.startswith(PREFIX):
            try:
                row = json.loads(line[len(PREFIX):])
            except (ValueError, TypeError) as error:
                raise ReportError('garbled ERT protocol', output, evidence()) from error
            if not isinstance(row, dict):
                raise ReportError('protocol row must be an object', output, evidence())
            yield row, None
        elif line.startswith(('Ran ', 'Aborted: Ran ')):
            yield None, SUMMARY.fullmatch(line)


def parse_report(output: str, returncode: int) -> dict:
    """Check GNU's batch listener events against the native summary and exit status."""
    names = None
    started = []
    results = {}

    def evidence():
        return dict(selected=list(names or []), started=list(started), terminal=list(results),
                    results=dict(results), execution=dict(selected=len(names or []),
                                                         started=len(started), terminal=len(results)),
                    complete=False)

    def require(condition, message):
        if not condition:
            raise ReportError(message, output, evidence())

    native_summary = None
    done = False
    for row, match in _events(output, evidence):
        if row is not None:
            kind = row.get('event')
            require(not done, 'protocol after completion')
            if kind == 'selected':
                require(names is None and not started and not results and native_summary is None,
                        'duplicate or late selection inventory')
                names = _inventory(row, require)
            elif kind == 'started':
                require(names is not None and native_summary is None, 'start outside run')
                _start(row.get('test'), names, started, results, require)
            elif kind == 'result':
                require(names is not None and native_summary is None, 'result outside run')
                _record(row, started, results, require)
            elif kind in ('done', 'empty'):
                require(names is not None and native_summary is not None, 'premature completion')
                require(kind == ('done' if names else 'empty'), 'completion differs from inventory')
                done = True
            else:
                raise ReportError('unknown ERT protocol event', output, evidence())
        else:
            require(match is not None and native_summary is None and not done,
                    'missing, duplicate or invalid native ERT summary')
            require(names is not None, 'summary before inventory')
            native_summary = tuple(int(value or 0) for value in match.groups())
    require(type(returncode) is int and returncode in (0, 1), 'abnormal ERT process exit')
    require(done and names is not None and native_summary is not None, 'incomplete ERT report')
    require(set(results) == set(started) == set(names), 'selected/started/result identities differ')
    summary = _summary(native_summary, results, returncode, require)
    if not names:
        raise EmptySelection('no tests selected', output, evidence())
    return dict(evidence(), summary=summary, registered=len(names), complete=True)


def run_native(binary, rel_path: pathlib.Path, mini_harness: pathlib.Path | None,
               ert_path: pathlib.Path, load_paths: list[str], home: pathlib.Path,
               timeout: float, environment: dict | None = None, selector: str = 't') -> dict:
    """Load pinned ERT source, load the test file, then run real batch ERT.

    ``rel_path`` resolves relative to the caller's cwd.  Mini fidelity remains a
    separate runner; passing a mini harness here is an explicit error.
    SELECTOR is a Lisp expression evaluated once before the batch run.
    """
    if mini_harness is not None:
        raise ReportError('native ERT reporting does not execute the mini harness')
    ert_path = pathlib.Path(ert_path).resolve()
    target = pathlib.Path(rel_path).resolve()
    if not ert_path.is_file() or not target.is_file():
        raise ReportError('missing pinned ERT source or test file')
    if timeout <= 0:
        raise ReportError('native ERT timeout must be positive')
    # JSON strings are valid Emacs Lisp string literals for ordinary filesystem
    # paths; ensure_ascii=False avoids JSON-only Unicode escape syntax.
    quote = lambda value: json.dumps(str(value), ensure_ascii=False)
    reporter = (pathlib.Path(__file__).parent / 'romacs-real-ert-reporter.el').read_text()
    expression = (f'(progn (load {quote(ert_path)} nil t t) '
                  f'(load {quote(target)} nil t t) '
                  f'(setq ert-scoreboard-selector {selector}) '
                  f'(kill-emacs (progn {reporter})))')
    command = [str(binary), '-Q', '--batch']
    for path in load_paths:
        command.extend(['-L', str(path)])
    command.extend(['--eval', expression])
    env = dict(os.environ if environment is None else environment)
    env.pop('EMACSLOADPATH', None)
    env['LANG'] = 'C'
    env['HOME'] = str(home)
    # A throwaway HOME spawns no world builder: Romacs boots from source.
    env['ROMACS_WORLD'] = 'off'
    # Avoid test report side effects inherited from the caller.
    env.pop('EMACS_TEST_JUNIT_REPORT', None)
    try:
        process = subprocess.run(command, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                 encoding='utf-8', errors='replace', timeout=timeout, env=env,
                                 cwd=target.parent)
    except subprocess.TimeoutExpired as error:
        output = error.output or b''
        if isinstance(output, bytes):
            output = output.decode('utf-8', errors='replace')
        try:
            parse_report(output, -1)
        except ReportError as partial:
            raise ReportError('native ERT timed out', output, partial.evidence) from error
    except OSError as error:
        raise ReportError(f'cannot execute native ERT: {error}') from error
    result = parse_report(process.stdout, process.returncode)
    result.update(output=process.stdout, returncode=process.returncode, status='complete')
    return result
