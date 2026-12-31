"""Run bundled Lisp packages' ERT suites on a prebuilt host, without Cargo.

Each suite runs in a fresh process with a private HOME and a shared short
XDG_RUNTIME_DIR. With no selection, run all suites in test/packages and
test/romacs/lisp, excluding expensive and unstable tests. Imported suites
leave their tests to their own process. Hosts share a prepared batch world
when possible and fall back to source when unavailable.
"""
import argparse
from contextlib import contextmanager
import errno
import json
import math
import os
from pathlib import Path
import re
import shlex
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import tomllib
import uuid

from ert_report import (NOTHING, PREFIX, SUCCESS, EmptySelection, ReportError, json_summary,
                        outcome_counts, parse_report, unexpected)
from built_host import HOST
import ert_schedule
import impact
import lisp_layout

# A checkout can symlink tools/lib and still own its suites.
ROOT = Path(__file__).parents[2].resolve()
SELECTOR_DEFAULT = '(not (or (tag :expensive-test) (tag :unstable)))'
# What make check, check-expensive and check-all run: whole suites, not tests by name.
WHOLE_SELECTORS = (SELECTOR_DEFAULT, '(not (tag :unstable))', 't')
TIMEOUT_DEFAULT = 600.0
SCRUBBED = ('DISPLAY', 'WAYLAND_DISPLAY', 'DBUS_SESSION_BUS_ADDRESS', 'EMACSLOADPATH',
            'EMACS_TEST_JUNIT_REPORT', 'MAIL', 'MAILDIR', 'NOTMUCH_CONFIG', 'NOTMUCH_DATABASE')
XDG = ('XDG_CONFIG_HOME', 'XDG_CACHE_HOME', 'XDG_DATA_HOME', 'XDG_STATE_HOME')
REAPER = ROOT / 'tools/lib/reaper.py'
NOT_STARTED = object()
TIMED_OUT = 'no result within the timeout'
WHY_LENGTH = 8000  # Of a host's last words, past any path in them.
# The library each file's world holds beside the batch chain (`--world-preload').
PRELOADED = ('--world-preload', 'ert')
SLOW_CPU = 1.0  # Seconds of CPU over which the summary names a test.
# The programs the Lisp starts, each with the suites that fail without it rather than skip, and
# the suites that fail with an AGENT_HOST of before CLEAR_SOCKETS.
AGENT_HOST = 'romacs-agent-host'
MAIL = 'romacs-mail'
MAIL_SETTING = 'ROMACS_MAIL_PROGRAM'
CLEAR_SOCKETS = '--clear-sockets'
CLEARING_SUITES = frozenset(('romacs-agent-marks-reap-tests.el',))
COMPANION_SUITES = {program: frozenset(f'romacs-agent-{name}-tests.el' for name in names) for program, names in (
    (AGENT_HOST, ('compressed', 'compressed-read', 'contract-unread', 'dead-host', 'dead-peer', 'index', 'launch', 'marks-reap', 'notes-host', 'refusals', 'relay', 'results')),
    ('romacs-mcp', ('dead-host', 'dead-peer', 'launch', 'refusals', 'relay', 'results')))}
COMPANION_SUITES[MAIL] = frozenset(('romacs-agent-mail-tests.el', *(
    f'romacs-mail-{name}-tests.el' for name in ('cut', 'e2e', 'identity', 'place', 'place-window', 'search-field', 'search-handover', 'seen', 'show'))))
# Each package of them, with where a program not beside the host may be.
COMPANION_PACKAGES = (('romacs-mcp', 'on PATH', (AGENT_HOST, 'romacs-mcp')), (MAIL, f'in {MAIL_SETTING}', (MAIL,)))
STORAGE_ERRNOS = (errno.ENOSPC, errno.EDQUOT)
STORAGE_SAID = tuple(re.compile(f'^.*{words}.*$', re.IGNORECASE | re.MULTILINE)
                     for words in ('no space left on device', 'disk quota exceeded'))


def directories(root):
    """ROOT's runtime load-path (lisp/bundled.json, tools/lib/lisp_layout.py load_path): lisp/,
    its library directories, then each bundled package."""
    return lisp_layout.load_path(root)


def load_switches(directories):
    """The host's `-L' switches for DIRECTORIES, in order.  This tree's own Lisp goes after
    the host's load-path (`-L :DIR'): a Romacs host starts on it already, and a GNU host
    keeps its own libraries rather than this tree's copies of them.  Any other directory, a
    suite's or an external package's, goes ahead of the host's."""
    lisp = ROOT / 'lisp'
    return [arg for d in map(Path, directories)
            for arg in ('-L', f'{os.pathsep}{d}' if d.is_relative_to(lisp) else str(d))]


def is_suite(path):
    return any(b'(ert-deftest' in line and not line.lstrip().startswith(b';')
               for line in path.read_bytes().splitlines())


def suites_under(directory):
    return sorted(p for p in directory.rglob('*.el') if is_suite(p))


def bundled_names(bases):
    """What a test directory or MODULE may name: a directory of the load-path BASES, a bundled
    package among them, or a library on it."""
    return {base.name for base in bases} | {p.stem for d in bases for p in d.glob('*.el')}


def suite_roots(root: Path) -> tuple[Path, ...]:
    return tuple(root / path for path in impact.ERT_ROOTS)


def packages(bases):
    """Test directories named for a directory or a library of the load-path BASES."""
    names = bundled_names(bases)
    return sorted(d for tests in suite_roots(ROOT) for d in tests.iterdir() if d.is_dir() and d.name in names)


def module_suites(module, bases):
    """Suites of a package directory, or of one library by the naming convention:
    NAME-tests.el, or PACKAGE-test-REST.el for the library PACKAGE-REST."""
    if module not in bundled_names(bases):
        return []
    for directory in packages(bases):
        if directory.name == module:
            return suites_under(directory)
    return sorted({p for tests in suite_roots(ROOT) for pattern in impact.ert_patterns(module)
                   for p in tests.rglob(pattern) if is_suite(p)})


def all_suites(root: Path = ROOT) -> list[Path]:
    return [p for tests in suite_roots(root) for p in suites_under(tests)]


def listed_modules(bases):
    """Match module names against one inventory instead of walking the tree per library."""
    filenames = {p.name for p in all_suites()}
    names = {d.name for d in packages(bases)}
    for module in bundled_names(bases) - names:
        if any(impact.ert_names(module, filenames)):
            names.add(module)
    return sorted(names)


ELSEWHERE = 'romacs-test-ert--elsewhere'


def suite_selector(selector):
    """Lisp form for every file: the tests of SELECTOR but those of a suite in ELSEWHERE,
    which each file's driver fills from the inventory.  A test names its file as it was
    loaded, perhaps through a link, so ELSEWHERE also keeps the answer for each such name."""
    # ert-run-tests-batch treats a top-level nil as t.
    return (f"(list 'and (or '{selector} t) '(satisfies (lambda (test) "
            f"(let* ((file (ert-test-file-name test)) (known (gethash file {ELSEWHERE} 'new))) "
            f"(not (if (and file (eq known 'new)) "
            f"(puthash file (gethash (file-truename file) {ELSEWHERE}) {ELSEWHERE}) (eq known t)))))))")


def write_inventory(files, directory):
    """The suites whose tests run in their own process alone, the run's FILES and every
    suite of the tree by its true name, read once by each file's driver."""
    inventory = directory / 'suites.eld'
    suites = sorted({p.resolve() for p in (*files, *all_suites())})
    inventory.write_text('(' + ' '.join(json.dumps(str(p), ensure_ascii=False) for p in suites) + ')\n',
                         encoding='utf-8')
    return inventory


def driver(path, selector, inventory):
    quote = json.dumps(str(path), ensure_ascii=False)
    reporter = (ROOT / 'tools/lib/romacs-real-ert-reporter.el').read_text()
    elsewhere = (
        f"(defvar {ELSEWHERE} (make-hash-table :test 'equal))\n"
        f"(with-temp-buffer (insert-file-contents {json.dumps(str(inventory), ensure_ascii=False)})\n"
        f"  (dolist (file (read (current-buffer))) (puthash file t {ELSEWHERE})))\n"
        f"(remhash {json.dumps(str(path.resolve()), ensure_ascii=False)} {ELSEWHERE})\n")
    return (f"(setq load-prefer-newer t)\n(require 'ert)\n{elsewhere}(load {quote} nil t t)\n"
            f"(setq ert-scoreboard--suite-file {quote} ert-scoreboard-selector {selector})\n(kill-emacs (progn {reporter}))\n")


def host_environment(home, runtime_dir, binary, store, compiled=False):
    """A file's private HOME, with worlds off unless the run has a world STORE: a
    throwaway HOME would only start a world builder of its own.  The STORE is
    also in ROMACS_WORLD_STORE, so a Romacs a test starts restores the same
    world.  COMPILED loads libraries compiled, through the store's compiled-Lisp
    store."""
    env = {k: v for k, v in os.environ.items() if k not in SCRUBBED}
    runtime = binary.parent / 'lisp'
    env.setdefault('ROMACS_LISP_DIR', str(runtime if runtime.is_dir() else ROOT / 'lisp'))
    # The CLI pins both paths for every selection. Direct compatibility
    # callers can use a host's installed Lisp or a local build's implicit root.
    if env['ROMACS_LISP_DIR'] == str(ROOT / 'lisp') and not binary.is_relative_to(ROOT / 'target'):
        env.setdefault('ROMACS_RUNTIME_ROOT', str(ROOT))
    env.update(HOME=str(home), TMPDIR=str(home), XDG_RUNTIME_DIR=runtime_dir,
               ROMACS_TEST_RUNTIME_ROOT=runtime_dir,
               ROMACS_COMPILED_LISP='on' if compiled and store else 'off')
    env.pop(MAIL_SETTING, None)
    if store is None:
        env['ROMACS_WORLD'] = 'off'
        env.pop('ROMACS_WORLD_STORE', None)
    else:
        env.pop('ROMACS_WORLD', None)
        env['ROMACS_WORLD_STORE'] = str(store)
    for key in XDG:
        directory = home / key.lower()
        directory.mkdir()
        env[key] = str(directory)
    return env


def starts_romacs(path):
    """Whether the suite at PATH names the running Romacs, as a test that starts one does.
    A wrong answer costs time alone: a session with no world boots from source."""
    return b'invocation-' in path.read_bytes()


def build_world(command, env, home, log, timeout, interrupted):
    """Build the world the host's COMMAND names. None, or why there is none."""
    status = run_host([*command, '--world-build', '--batch'], env, home, log, timeout, interrupted)
    if interrupted() or status == 0 and any(Path(env['ROMACS_WORLD_STORE']).glob('**/*.rwi')):
        return None
    if status is None:
        return TIMED_OUT
    said = log.read_text(encoding='utf-8', errors='replace').strip()
    return f'exit {status}: {said[-WHY_LENGTH:] or "no world built"}'


def refused(why, store):
    """Whether WHY is the host's refusal of the directory STORE
    (crates/romacs-vm/src/world/store/directory.rs), not a failure of the host."""
    return f'{store} is no world store: ' in why or f'world store {store}: ' in why


@contextmanager
def own_directory(shared, scratch):
    """A directory for this run's own worlds, removed after it: beside the store SHARED,
    on its disk, as a world is hundreds of MB and SCRATCH often memory. In SCRATCH when
    nothing can be written there."""
    try:
        directory = tempfile.TemporaryDirectory(prefix='run-', dir=shared.parent)
    except OSError:
        directory = tempfile.TemporaryDirectory(prefix='run-', dir=scratch)
    with directory as path:
        yield Path(path)


def warn_own_store(shared, why):
    advice = ('; fix: with no test running, move that directory away once, and the next run makes a new one'
              if refused(why, shared) else '')
    print(f'ERT WARNING: this run has a world store of its own, as the host made no world in {shared}: {why}{advice}',
          file=sys.stderr, flush=True)


@contextmanager
def prepared_store(files, binary, persistent, directory, runtime_dir, timeout, compiled, interrupted):
    """While the run lasts, the batch world store in PERSISTENT and the switches with which each
    of FILES restores its world there, and None; or None, no switches and why: a host that cannot
    build one runs each file booting from source, as before.  A world is built for this host once
    (`--world-build --batch`, a no-op when an earlier run built it).  It is the runtime
    at the chain's end, with ERT loaded from source unless the host has no such world or
    the run is COMPILED, whose ERT each file loads as its other libraries, the same in
    every process; each file still takes its startup steps and runs its tests in its own
    process and HOME.  DIRECTORY holds this run's own files.  When the host makes no world
    in PERSISTENT, which every checkout shares and which holds something, the run has a
    store of its own (`own_directory`)."""
    home, log = directory / 'home', directory / 'prepare.log'
    home.mkdir()
    env = host_environment(home, runtime_dir, binary, persistent / 'worlds')

    def prepared(store):
        """The switches that restore a world from STORE and None, or None and why not."""
        store.mkdir(parents=True, exist_ok=True)

        def built(*preload):
            return build_world([str(binary), '--world-store', str(store), *preload],
                               env | {'ROMACS_WORLD_STORE': str(store)}, home, log, timeout, interrupted)

        preload = PRELOADED if not compiled and built(*PRELOADED) is None else ()
        if not preload or any(map(starts_romacs, files)):
            why = built()
            if why and not preload:
                return None, why
        return ['--world-store', str(store), *preload], None

    shared = persistent / 'worlds'
    used = shared.is_dir() and any(shared.iterdir())  # A host refuses no empty directory.
    world, why = prepared(shared)
    if world or not used or why == TIMED_OUT:
        yield (shared, world, None) if world else (None, [], why)
        return
    with own_directory(shared, directory) as own:
        world, own_why = prepared(own / 'worlds')
        if world:
            warn_own_store(shared, why)
        yield (own / 'worlds', world, None) if world else (None, [], f'{why}; and in a store of its own, {own_why}')


def clears_sockets(agent_host):
    """Whether AGENT_HOST takes CLEAR_SOCKETS. Alone it does nothing, and an older program
    refuses it. One too slow to answer is not known to be old."""
    try:
        return subprocess.run([agent_host, CLEAR_SOCKETS], stdin=subprocess.DEVNULL, capture_output=True,
                              timeout=30).returncode == 0
    except subprocess.TimeoutExpired:
        return True
    except OSError:
        return False


def companion_rebuild(binary, packages=('romacs-mcp',)):
    """How to build what goes beside BINARY, whose directory Cargo named for its profile."""
    profiles = tomllib.loads((ROOT / 'Cargo.toml').read_text(encoding='utf-8'))['profile']
    built = binary.parent.name
    profile = 'dev' if built == 'debug' else built if built in profiles else 'PROFILE'
    return f'in the tree that built the host, cargo build --locked --profile {profile} -p {" -p ".join(packages)} --bins'


def mail_program() -> tuple[Path | None, str | None]:
    """The resolved override and any fault. Path would strip a trailing / or /. before the OS sees it."""
    named = os.environ.get(MAIL_SETTING)
    if not named:
        return None, None
    if not runs(named):
        return None, f'{MAIL_SETTING} names {named}, which is no program: unset it for the one beside the host'
    return Path(named).resolve(), None


def runs(program):
    return os.path.isfile(program) and os.access(program, os.X_OK)


def companion_fault(files, binary, selector=SELECTOR_DEFAULT):
    """Why FILES cannot run on the Romacs BINARY for want of the programs beside it, which
    building the editor alone does not build, or None. Found as `romacs-agent--found-program'
    finds them, but for MAIL: one on PATH is an installed Romacs's, and can be older than this Lisp."""
    if binary.name != HOST:
        return None
    names = {p.name for p in files}
    named, invalid = mail_program()

    def found(program):
        beside = binary.parent / program
        if program == MAIL:
            return named or (beside if runs(beside) else None)
        return beside if runs(beside) else shutil.which(program)

    missing = {program: names & suites for program, suites in COMPANION_SUITES.items()
               if names & suites and not found(program)}
    if invalid and (needing := names & COMPANION_SUITES[MAIL]):
        fault, packages = invalid, [MAIL]
    elif selector not in WHOLE_SELECTORS:
        # A selected test can run without companions, but never forward a bad mail override.
        return None
    elif missing:
        needing = set().union(*missing.values())
        lacking = [(package, place, [p for p in programs if p in missing]) for package, place, programs in COMPANION_PACKAGES]
        packages = [package for package, _, programs in lacking if programs]
        fault = '; '.join(f'{" and ".join(programs)} {"are" if len(programs) > 1 else "is"} neither beside {binary} nor {place}'
                          for _, place, programs in lacking if programs)
    elif (needing := names & CLEARING_SUITES) and not clears_sockets(found(AGENT_HOST)):
        fault = f'{found(AGENT_HOST)} does not take {CLEAR_SOCKETS}: it is older than this Lisp'
        packages = ['romacs-mcp']
    else:
        return None
    return f'{fault}; needed by {", ".join(sorted(needing))}; fix: {companion_rebuild(binary, packages)}'


def storage_reason(said, directories):
    return (f'storage ran out, so its results say nothing of the Lisp: {said}; fix: free space in '
            f'{" or ".join(map(str, directories))}, or keep the run off a /tmp in memory with TMPDIR=/var/tmp')


def storage_fault(path, output, home):
    """What shows that the suite at PATH ran out of storage, or None: its HOME takes no
    more, or its host's OUTPUT says so. A suite that has an error's words itself stages that
    error, so there they show nothing."""
    try:
        # Unnamed: a test may have left a link of any name.
        with tempfile.TemporaryFile(dir=home) as space:
            space.write(bytes(1 << 16))
    except OSError as error:
        if error.errno in STORAGE_ERRNOS:
            return error.strerror
    source = path.read_text(encoding='utf-8', errors='replace')
    said = (line[0] for words in STORAGE_SAID if not words.search(source)
            for line in words.finditer(output) if not line[0].startswith(PREFIX))
    return next((line.strip()[:300] for line in said), None)


def wait_host(process, timeout, interrupted, watch=None):
    deadline = time.monotonic() + timeout
    while not interrupted() and (remaining := deadline - time.monotonic()) > 0:
        try:
            return process.wait(timeout=min(0.2, remaining))
        except subprocess.TimeoutExpired:
            if watch:
                watch.poll(process.pid)
    return None


def run_host(command, env, home, log, timeout, interrupted, warnings=None):
    """Launch in a private HOME with output on disk. Linux's subreaper
    also collects descendants that start their own sessions."""
    if interrupted():
        return NOT_STARTED
    watch = None
    if sys.platform == 'linux':
        command = [sys.executable, '-I', str(REAPER), *command]
        env = dict(env, REAPER_PARENT=str(os.getpid()))
    else:
        watch = ert_schedule.ChildWatch()
        tag = uuid.uuid4().hex
        env = dict(env, ROMACS_ERT_RUN=tag)
    with log.open('wb') as sink:
        process = subprocess.Popen(command, stdout=sink, stderr=subprocess.STDOUT, env=env,
                                   cwd=home, start_new_session=True)
    try:
        return wait_host(process, timeout, interrupted, watch)
    finally:
        if watch:
            for warning in ert_schedule.end_tree(process, tag, watch):
                note = f'host {process.pid} cleanup: {warning}'
                if warnings is not None:
                    warnings.append(note)
                print(f'ERT WARNING: {note}', file=sys.stderr, flush=True)
        elif process.returncode is None:
            process.terminate()
            process.wait()


def verdict(output, status):
    """A file's result: its class, why when it did not finish, and its counts."""
    try:
        report = parse_report(output, -1 if status is None else status)
    except EmptySelection:
        return dict(NOTHING, status='empty', reason=None)
    except ReportError as error:
        evidence = error.evidence
        result = dict(NOTHING, status='incomplete', reason=str(error),
                      failures=list(unexpected(evidence['results'], output)))
        if status is None:  # The runner stopped the host. Count only validated terminal rows.
            execution = evidence['execution']
            result.update(selected=execution['selected'], started=execution['started'],
                          completed=execution['terminal'], **outcome_counts(evidence['results']))
        return result
    counts, execution = report['summary'], report['execution']
    slow = [(row['cpu'], name) for name, row in report['results'].items() if row.get('cpu', 0) > SLOW_CPU]
    local = any(row.get('defined_here') and row['outcome'] != 'skipped' for row in report['results'].values())
    skipped = counts['skipped'] == execution['selected']
    return dict(status='fail' if status else 'skip' if skipped else 'pass', reason=None, local=local, slow=slow,
                failures=list(unexpected(report['results'], output)) if status else [],
                selected=execution['selected'], started=execution['started'],
                completed=execution['terminal'], passed=counts['passed'],
                failed=counts['failed'], skipped=counts['skipped'])


def run_suite(path, *run):
    """`host_suite', a file the runner itself has no storage for being incomplete."""
    started = time.monotonic()
    try:
        return host_suite(path, *run)
    except OSError as error:
        if error.errno not in STORAGE_ERRNOS:
            raise
        reason = storage_reason(error.strerror, [tempfile.gettempdir()])
        return dict(NOTHING, status='incomplete', reason=reason, path=path, output='',
                    elapsed=time.monotonic() - started)


def host_suite(path, selector, inventory, binary, timeout, load_paths, store, world, runtime_dir, compiled,
               interrupted):
    """PATH's result on the host started with the switches WORLD, which name its world in STORE."""
    if interrupted():
        return None
    named, invalid = mail_program()
    if invalid and path.name in COMPANION_SUITES[MAIL]:
        reason = f'{invalid}; fix: {companion_rebuild(binary, [MAIL])}'
        return dict(NOTHING, status='incomplete', reason=reason, path=path, output='', elapsed=0)
    with tempfile.TemporaryDirectory(prefix='romacs-ert-') as temp:
        home = Path(temp)
        script = home / 'driver.el'
        script.write_text(driver(path, selector, inventory))
        env = host_environment(home, runtime_dir, binary, store, compiled)
        if named:
            env[MAIL_SETTING] = str(named)
        command = [str(binary), *world, '-Q', '--batch']
        command += load_switches(load_paths + [path.parent])
        started = time.monotonic()
        warnings = []
        status = run_host(command + ['-l', str(script)], env, home, home / 'output', timeout, interrupted, warnings)
        if status is NOT_STARTED:
            return None
        output = (home / 'output').read_text(encoding='utf-8', errors='replace')
        result = verdict(output, status)
        if status is None:
            if interrupted():
                result.update(status='incomplete', reason='interrupted')
            else:
                result.update(status='timeout', reason=f'no result within {timeout:g}s')
        finished = result['status'] in SUCCESS or result['reason'] == 'interrupted'
        if not finished and (said := storage_fault(path, output, home)):
            places = [home.parent, runtime_dir, *([store] if store else [])]
            result = dict(NOTHING, status='incomplete', reason=storage_reason(said, places))
        if warnings:
            result['warnings'] = warnings
    return dict(result, path=path, output=output, elapsed=time.monotonic() - started)


def shown(path):
    return path.relative_to(ROOT) if path.is_relative_to(ROOT) else path


def verbose(args):
    return not (getattr(args, 'json', False) or getattr(args, 'quiet', False))


def save_log(result, logs):
    """A missing log invalidates success without erasing observed results."""
    target = logs / (str(shown(result['path'])).replace('/', '_') + '.log')
    try:
        target.write_text(result['output'], encoding='utf-8')
        result['log'] = str(target)
    except OSError as error:
        reason = f'cannot write {target}: {error.strerror or error}'
        if result['status'] in SUCCESS:
            result.update(status='incomplete', reason=reason, log_error=True)
        else:
            result['reason'] = '; '.join(filter(None, (result['reason'], reason)))


def report(result, args):
    path = shown(result['path'])
    success = result['status'] in SUCCESS
    if getattr(args, 'json', False) or success and not verbose(args):
        return
    print(f"{result['status'].upper():10} {path}  {result['passed']}/{result['selected']}"
          f" skipped={result['skipped']} {result['elapsed']:.1f}s", flush=True)
    if not success:
        lines = [l for l in result['output'].split('\n') if not l.startswith(PREFIX)]
        print('\n'.join(lines), flush=True)
        if result['reason']:
            print(f"ERT incomplete: {path}: {result['reason']}", file=sys.stderr, flush=True)


def required_suites(matches):
    """A consumer cannot stand in for the edited suite's own tests."""
    return {p: {p} if p in suites else suites for p, suites in matches.items()}


def focused(args):
    suites = suite_roots(ROOT)
    roots = (ROOT / 'lisp', *suites)
    if args.changed:
        paths = [ROOT / name for name in impact.quick_ert(impact.changed(ROOT, args.base))]
    else:
        paths = [p.resolve() for p in args.related]
    if not paths:
        raise ValueError('No changed Lisp files in the ERT roots')
    valid = {p for p in paths if p.suffix == '.el' and p.is_file() and any(p.is_relative_to(r) for r in roots)}
    matches = impact.ert_suites(valid, ROOT / 'lisp', suites, transitive=args.transitive)
    files = sorted(set().union(*matches.values()))
    coverage = required_suites(matches)
    coverage.update((p, set()) for p in set(paths) - valid)
    return files, coverage


def selection(args, bases):
    files = args.file or [Path(p) for p in shlex.split(os.environ.get('TEST_FILES', ''))]
    if args.related or args.changed:
        if files or args.module:
            raise ValueError('Focused selection cannot be combined with --file, TEST_FILES or a module')
        return focused(args)
    if args.transitive:
        raise ValueError('--transitive needs --related or --changed')
    if files:
        return sorted({p.resolve() for p in files}), {}
    if args.module:
        modules = {name: module_suites(name, bases) for name in args.module}
        args.module_files = {name: [str(shown(p)) for p in paths] for name, paths in modules.items()}
        missing = [name for name, suites in modules.items() if not suites]
        if missing and not getattr(args, 'allow_missing_modules', False):
            raise ValueError(f'No suites for module(s) {", ".join(missing)}; make check-list names the modules')
        return sorted(set().union(*modules.values())), {}
    return all_suites(), {}


def runtime_directory():
    try:
        return tempfile.TemporaryDirectory(prefix='rte-', dir=f'/run/user/{os.getuid()}')
    except OSError:
        return tempfile.TemporaryDirectory(prefix='rte-', dir='/tmp')


def run_suites(args, files, binary, load_paths, runtime_dir, scratch, prepared, interrupted):
    store, world, _ = prepared
    inventory = write_inventory(files, scratch)
    selector = suite_selector(args.selector)
    cache = args.store.expanduser()
    fail_fast = getattr(args, 'fail_fast', False)

    def run(path):
        try:
            result = run_suite(path, selector, inventory, binary, args.timeout, load_paths, store,
                               world, runtime_dir, args.compiled, interrupted)
        except OSError as error:
            return dict(NOTHING, status='incomplete', reason=str(error), path=path, output='', elapsed=0.0)
        if result is not None and args.logs:
            save_log(result, args.logs)
        return result

    order = ert_schedule.dispatch_order(files, args.jobs, ert_schedule.timings(cache), shown)
    results = ert_schedule.dispatch(args.jobs, files, order, run, lambda r: report(r, args), fail_fast)
    if (args.selector in WHOLE_SELECTORS and not interrupted() and not fail_fast
            and not any(r['status'] == 'timeout' for r in results)):
        ert_schedule.remember(cache, {str(shown(r['path'])): r['elapsed'] for r in results
                                      if r['status'] in ('pass', 'skip')})
    return results


def run_files(args, files, binary, load_paths, interrupted):
    before = time.monotonic()
    with (runtime_directory() as runtime_dir,
          tempfile.TemporaryDirectory(prefix='romacs-ert-world-') as scratch,
          prepared_store(files, binary, args.store.expanduser().resolve(), Path(scratch), runtime_dir,
                         args.timeout, args.compiled, interrupted) as prepared):
        if interrupted():
            return []
        store, _, why = prepared
        if verbose(args):
            print(f'ERT batch world: prepared in {time.monotonic() - before:.2f}s' if store else
                  f'ERT batch world: none ({why}); each file boots from source', flush=True)
        results = run_suites(args, files, binary, load_paths, runtime_dir, Path(scratch), prepared, interrupted)
    if not store and any(r['status'] not in SUCCESS for r in results):
        print(f'ERT WARNING: every file booted from source ({why}); a test that needs a restored world fails there',
              file=sys.stderr, flush=True)
    return results


def arguments(argv):
    parser = argparse.ArgumentParser(prog='tools/test ert', description=__doc__)
    focus = parser.add_mutually_exclusive_group()
    focus.add_argument('--related', action='append', type=Path, metavar='FILE', help='Suites related to FILE')
    focus.add_argument('--changed', action='store_true', help='Suites related to changed Lisp files')
    parser.add_argument('--base', default=os.environ.get('ROMACS_BASE', 'beta'), help='Base for --changed')
    parser.add_argument('--transitive', action='store_true', help='Include indirect library dependents')
    parser.add_argument('--plan', action='store_true', help='Print selected suite files without running')
    parser.add_argument('--module', action='append', help='Run the union of named modules (repeatable)')
    parser.add_argument('--allow-missing-modules', action='store_true',
                        help='Run available modules even if others have no suites')
    parser.add_argument('--fail-fast', action='store_true', help='Stop starting suites after a failure')
    parser.add_argument('--quiet', action='store_true', help='Only failures, slow tests and summary')
    parser.add_argument('--json', action='store_true', help='Write one JSON document to stdout')
    parser.add_argument('--list', action='store_true')
    parser.add_argument('--binary', default=os.environ.get('ROMACS_TEST_BINARY'))
    parser.add_argument('--selector', default=os.environ.get('SELECTOR') or SELECTOR_DEFAULT)
    parser.add_argument('--file', action='append', type=Path, default=[])
    parser.add_argument('--timeout', type=float, default=float(os.environ.get('EMACS_TEST_TIMEOUT') or TIMEOUT_DEFAULT),
                        help='Seconds for each test file')
    parser.add_argument('--jobs', type=int, default=os.environ.get('JOBS') or ert_schedule.default_jobs())
    parser.add_argument('--logs', type=Path, help='Keep each file\'s output in this directory')
    parser.add_argument('--store', type=Path, default=os.environ.get('ROMACS_TEST_STORE') or
                        Path(os.environ.get('XDG_CACHE_HOME') or Path.home() / '.cache') / 'romacs/test-ert',
                        help='The persistent world and compiled-Lisp store (ROMACS_TEST_STORE)')
    parser.add_argument('--compiled', action='store_true', default=os.environ.get('ROMACS_TEST_COMPILED') == '1',
                        help='Load libraries compiled, through the store (ROMACS_TEST_COMPILED=1)')
    args = parser.parse_args(argv)
    module = os.environ.get('MODULE')
    args.module = list(dict.fromkeys(args.module or ([module] if module else [])))
    if not math.isfinite(args.timeout) or args.timeout <= 0:
        parser.error('timeout must be positive and finite')
    if args.jobs < 1:
        parser.error('jobs must be positive')
    return parser, args


def checked_selection(args, bases):
    files, coverage = selection(args, bases)
    missing = {p for p, suites in coverage.items() if not suites}
    for path in sorted(missing):
        print(f'ERT incomplete: no related suites for {shown(path)}. Use --file or make check', file=sys.stderr)
    if not files:
        raise ValueError(f'no related suites for {", ".join(str(shown(p)) for p in sorted(missing))}'
                         if missing else 'No suites selected; make check-list names the modules')
    if any(not p.is_file() or p.suffix != '.el' for p in files):
        raise ValueError('Every selected suite must be an existing .el file')
    return files, coverage, missing


def execute(argv, interrupted):
    started = time.monotonic()
    parser, args = arguments(argv)
    try:
        bases = directories(ROOT)
        if args.list:
            modules = listed_modules(bases)
            print(json.dumps(modules) if args.json else '\n'.join(modules))
            return 0
        files, coverage, missing = checked_selection(args, bases)
    except (ValueError, OSError, subprocess.CalledProcessError) as error:
        if not args.json:
            parser.error(str(error))
        return summarize([], {}, started, args, [], fault=str(error))
    if args.plan:
        paths = [str(shown(path)) for path in files]
        print(json.dumps(paths) if args.json else '\n'.join(paths))
        return 2 if missing else 0
    try:
        return run_selected(parser, args, bases, files, coverage, started, interrupted)
    except OSError as error:
        place = error.filename or f'{tempfile.gettempdir()} or {args.store}'
        reason = storage_reason(error.strerror, [place]) if error.errno in STORAGE_ERRNOS else str(error)
        return summarize([], coverage, started, args, files, interrupted(), fault=reason)


def run_selected(parser, args, bases, files, coverage, started, interrupted):
    target = Path(os.environ.get('CARGO_TARGET_DIR', ROOT / 'target'))
    binary = Path(args.binary or target / 'gate/romacs-vm-gui').expanduser().resolve()
    if not binary.is_file() or not os.access(binary, os.X_OK):
        fault = 'Prebuilt host missing; set ROMACS_TEST_BINARY to its executable'
        if not args.json:
            parser.error(fault)
    else:
        fault = companion_fault(files, binary, args.selector)
    if fault:
        return summarize([], coverage, started, args, files, fault=fault)
    # The CLI tests this checkout even when launched inside a different Romacs.
    # compat_ert calls run_files directly to exercise an installed runtime.
    os.environ.update(ROMACS_LISP_DIR=str(ROOT / 'lisp'), ROMACS_RUNTIME_ROOT=str(ROOT))
    scope = 'focused' if args.related or args.changed else ','.join(args.module) or 'all'
    if verbose(args):
        print(f'ERT module={scope} files={len(files)} selector={args.selector} '
              f'jobs={args.jobs} timeout={args.timeout:g}s host={binary}', flush=True)
    if args.logs:
        args.logs.mkdir(parents=True, exist_ok=True)
    results = run_files(args, files, binary, bases, interrupted)
    return summarize(results, coverage, started, args, files, interrupted())


def missing_coverage(results, coverage):
    """Inputs with related suites but no completed local test body among them."""
    ran = {r['path'] for r in results if r.get('local')}
    return {path for path, suites in coverage.items() if suites and suites.isdisjoint(ran)}


def summary_exit(results, coverage, counts, notes=None):
    if any(r['status'] not in SUCCESS and not r.get('log_error') for r in results):
        return 1
    if counts['incomplete']:
        return 2
    add = (notes.append if notes is not None else lambda _msg: None)
    uncovered = sorted(missing_coverage(results, coverage))
    for path in uncovered:
        note = f'no related test bodies completed for {shown(path)}'
        print(f'ERT incomplete: {note}', file=sys.stderr)
        add(note)
    unmapped = sorted(p for p, suites in coverage.items() if not suites)
    if unmapped:
        add(f'no related suites for {", ".join(str(shown(p)) for p in unmapped)}')
    if counts['selected'] == counts['skipped']:
        note = f"{'All selected tests skipped' if counts['selected'] else 'No tests selected'}; no test bodies completed"
        print(f'ERT incomplete: {note}', file=sys.stderr)
        add(note)
        return 2
    return 2 if uncovered or unmapped else 0


def summarize(results, coverage, started, args=None, files=None, caught=None, fault=None):
    if fault:
        print(f'ERT incomplete: {fault}', file=sys.stderr)
    counts = {key: sum(r[key] for r in results) for key in NOTHING}
    for key, status in (('failing_files', 'fail'), ('timeouts', 'timeout'), ('incomplete', 'incomplete')):
        counts[key] = sum(r['status'] == status for r in results)
    notes = []
    code = 128 + caught if caught else 2 if fault else summary_exit(results, coverage, counts, notes)
    reason = fault or ('; '.join(notes) if notes else None)
    elapsed = time.monotonic() - started
    slow = sorted(((*test, r['path']) for r in results for test in r.get('slow', ())), reverse=True)
    if getattr(args, 'json', False):
        print(json.dumps(json_summary(results, files, counts, elapsed, slow, code, reason, shown,
                                      getattr(args, 'module_files', {}))))
    elif not caught and not fault:
        for cpu, name, path in slow:
            print(f'ERT slow: {cpu:.1f}s CPU {name} ({shown(path)})')
        fields = ' '.join(f"{key.replace('_', '-')}={value}" for key, value in counts.items())
        omitted = len(files) - len(results) if files else 0
        extra = f' unstarted={omitted}' if omitted else ''
        print(f'ERT complete: files={len(results)} {fields} elapsed={elapsed:.2f}s{extra}')
    return code


def main(argv: list[str]) -> int:
    caught = None

    def stop(number, _frame):
        nonlocal caught
        if caught is None:
            caught = number

    signals = (signal.SIGINT, signal.SIGTERM, signal.SIGHUP)
    previous = {number: signal.signal(number, stop) for number in signals}
    try:
        status = execute(argv, lambda: caught)
    finally:
        for number, handler in previous.items():
            signal.signal(number, handler)
    if caught is not None:
        print(f'ERT interrupted by {signal.Signals(caught).name}', file=sys.stderr)
        return 128 + caught
    return status
