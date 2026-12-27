"""Check a working tree against its trunk.

Forecast the merge of committed work. Check generated files, AGENTS.md,
Git callers, function limits, runtime contract fragments, Lisp lint, Rust
source rules, loaddefs and macOS support on the working tree. By default
also run affected Python suites and Rust tests. If the change can reach
everything, check structural rules and non-incremental tests and report
the remainder as incomplete.

Exit 0 on success, 1 on failure, 2 when checks are incomplete.
"""
import argparse
from collections import Counter
import contextlib
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import time

import agents_md
import build_scope
import generated_files
import git_changes
import impact
import lisp_layout
import python_tests
import smells
import tool_env

ROOT = Path(__file__).parents[2].resolve()
EDITOR_LAUNCH = ('DISPLAY', 'WAYLAND_DISPLAY', 'DBUS_SESSION_BUS_ADDRESS',
                 'ROMACS_RUNTIME_ROOT', 'ROMACS_LISP_DIR', 'ROMACS_SOURCE_DIRECTORY', 'ROMACS_USAGE_LOG',
                 'ROMACS_GUI_FONT', 'ROMACS_GUI_FONT_SIZE')
DISPLAY_PACKAGES = {
    'romacs-display-runtime', 'romacs-renderer-wgpu',
    'romacs-font', 'romacs-face', 'romacs-gui-oracle', 'romacs-display-protocol',
    'romacs-test-fonts', 'romacs-layout-input',
    'romacs-layout', 'romacs-vm-gui',
}

LANDINGS = 150
ADVICE = {'additive': 'both sides add at the same place; fix: merge the trunk in and keep both sides\' lines',
          'overlap': 'both sides rewrote the same lines; fix: merge the trunk in and resolve it',
          'whole': 'one side deleted or moved it; fix: merge the trunk in and carry the change to where it went'}


# The forecast.

def merged(output):
    """(TREE, FILES) of `git merge-tree -z --write-tree --name-only --no-messages` OUTPUT.
    NUL-delimited: git quotes a path with a quote, a backslash or a byte past ASCII otherwise."""
    tree, *files = [field for field in output.split('\0') if field]
    return tree, files


def hunks(text):
    """The conflict hunks of diff3-marked TEXT, each (OURS, BASE, THEIRS) as line lists."""
    found, sides, side = [], None, None
    for line in text.splitlines():
        if line.startswith('<<<<<<< '):
            sides, side = ([], [], []), 0
        elif sides is not None and line.startswith('||||||| '):
            side = 1
        elif sides is not None and line == '=======':
            side = 2
        elif sides is not None and line.startswith('>>>>>>> '):
            found.append(sides)
            sides = None
        elif sides is not None:
            sides[side].append(line)
    return found


def within(part, whole):
    """Whether the lines PART are in WHOLE, in order."""
    rest = iter(whole)
    return all(line in rest for line in part)


def kind(text):
    """How a conflicting file's merged TEXT conflicts: additive, overlap or whole."""
    found = hunks(text)
    if not found:
        return 'whole'
    return 'additive' if all(within(base, ours) and within(base, theirs) for ours, base, theirs in found) else 'overlap'


def landings(log):
    """How many landings touched each file, from `git log -z --first-parent -m --name-only --format=tformat:` LOG:
    its fields are paths, the first of a landing after a newline."""
    return Counter(field.lstrip('\n') for field in log.split('\0') if field.strip('\n'))


def conflict(path, how, touched):
    """The finding for PATH conflicting as HOW, TOUCHED of the last landings having changed it.
    A file one landing in twenty changes is hot: it will have moved again by the next attempt."""
    hot = touched * 20 >= LANDINGS
    return (f'conflict {path}: {how}{" in a hot file" if hot else ""} ({touched} of the last {LANDINGS} landings touched it), '
            f'{ADVICE[how]}{", then land at once: it moves often" if hot else ""}')


def git(root, *args, check=True):
    done = subprocess.run(['git', '-C', str(root), *args], capture_output=True, text=True, errors='replace')
    if check and done.returncode:
        raise RuntimeError(f'git {" ".join(args)}: {done.stderr.strip()}')
    return done


def forecast(root, trunk):
    """(STATUS, SUMMARY, FINDINGS) of merging ROOT's HEAD with TRUNK."""
    tip = git(root, 'rev-parse', '--short=12', trunk).stdout.strip()
    behind = git(root, 'rev-list', '--count', '--first-parent', f'HEAD..{trunk}').stdout.strip()
    dirty = len(git(root, 'status', '--porcelain').stdout.splitlines())
    notes = [f'{dirty} uncommitted path(s) are not in the forecast; fix: commit them first'] if dirty else []
    done = git(root, '-c', 'merge.conflictStyle=diff3', 'merge-tree', '-z', '--write-tree', '--name-only', '--no-messages',
               trunk, 'HEAD', check=False)
    if done.returncode == 0:
        return 'ok', f'merges cleanly with {trunk} {tip} ({behind} landing(s) behind)', notes
    if done.returncode != 1:
        raise RuntimeError(f'git merge-tree: {done.stderr.strip()}')
    tree, files = merged(done.stdout)
    touched = landings(git(root, 'log', '-z', '--first-parent', '-m', '--name-only', '--format=tformat:', '-n', str(LANDINGS), trunk).stdout)
    findings = [conflict(path, kind(git(root, 'show', f'{tree}:{path}', check=False).stdout), touched[path]) for path in files]
    return 'FAIL', f'{len(files)} conflict(s) with {trunk} {tip} ({behind} landing(s) behind)', findings + notes


# Generated files.

def generated(root):
    """(STATUS, SUMMARY, FINDINGS): no generator's output is tracked."""
    found = generated_files.tracked(root)
    findings = [f'{name} is tracked; {generated_files.OUTPUTS[name]} makes it; fix: git rm it' for name in found]
    return ('FAIL', f'{len(found)} generated file(s) tracked', findings) if found else ('ok', 'no generated file is tracked', [])


# The runtime tree's generation.

EPOCH = 'etc/romacs-runtime-epoch.d'
FRAGMENT_NAME = re.compile(r'[0-9]{4}-[0-9]{2}-[0-9]{2}-[a-z0-9]+(?:-[a-z0-9]+)*')


def epoch(root):
    """(STATUS, SUMMARY, FINDINGS) of the runtime contract fragments."""
    directory = root / EPOCH
    if not directory.is_dir() or directory.is_symlink():
        return 'FAIL', f'{EPOCH} is missing', [f'{EPOCH}: fix: restore the fragment directory']
    fragments = sorted(directory.iterdir())
    if not fragments:
        return 'FAIL', f'{EPOCH} is empty', [f'{EPOCH}: fix: restore the runtime contract fragments']
    bad = [f'{EPOCH}/{entry.name}: fix: use a regular file named YYYY-MM-DD-change-name'
           for entry in fragments
           if entry.is_symlink() or not entry.is_file() or not FRAGMENT_NAME.fullmatch(entry.name)]
    if bad:
        return 'FAIL', f'{len(bad)} invalid epoch fragment(s)', bad
    return 'ok', f'{len(fragments)} runtime contract fragment(s)', []


# The AGENTS.md files.

def agents(root):
    """(STATUS, SUMMARY, FINDINGS): every AGENTS.md names only what the tree has."""
    found = agents_md.check(root)
    count = len(agents_md.files(root))
    if found:
        return 'FAIL', f'{len(found)} stale line(s) in the AGENTS.md files', found
    return 'ok', f'{count} AGENTS.md file(s) name nothing missing', []


def git_tests(root):
    """Check the Rust Git callers before building test targets."""
    path = 'tools/tests/test_gate_git_roots.py'
    _, ok, _, output = python_tests.run(root, path)
    if ok:
        return 'ok', 'Git callers can find the source checkout', []
    return ('SKIP' if ok is None else 'FAIL'), f'{path} did not pass', output.splitlines()


# The Lisp functions' length.

def functions(root, trunk):
    """(STATUS, SUMMARY, FINDINGS): no long Lisp or Rust function is added or
    grows, and the Rust floors and mutable statics do not rise. A wide struct
    is printed as a warning."""
    try:
        found = smells.functions_held_to_base(root, trunk)
    except (ValueError, subprocess.CalledProcessError) as exc:
        return 'SKIP', 'the functions were not measured', [f'{exc}; fix: merge the trunk in, or name it with --trunk']
    if found:
        return 'FAIL', f'{len(found)} failing function finding(s)', found
    return 'ok', 'no long Lisp or Rust function added or grown, no Rust floor or mutable static risen; wide structs only warn', []


# The lint.

def lisp_files(names, root, moved=None):
    """Runtime Lisp to lint. Exact moves only add findings across owned subsystem boundaries."""
    layout = lisp_layout.layout(root)
    packages = 'lisp/' + layout['packages'] + '/'
    return sorted(name for name in names if name.startswith('lisp/') and name.endswith('.el')
                  and not name.startswith(packages) and (root / name).is_file()
                  and (not moved or name not in moved or lisp_layout.changes_subsystem(layout, moved[name], name)))


def moved_unchanged(root, base):
    """The exact renames from BASE, keyed by new path."""
    done = git(root, 'diff', '-z', '--name-status', '--diff-filter=R', '-M100%', base)
    return git_changes.renames(done.stdout)


def lint_stage(status, output, errors):
    """(STATUS, SUMMARY, FINDINGS) of a tools/romacs-lint run that exited with STATUS:
    its closing line is the summary, the lines before it the findings. Exit 2
    with a closing line judged some files and left others unjudged: the stage
    is incomplete, with what it found and the files it could not judge."""
    lines = output.splitlines()
    if status == 2 and lines and lines[-1].startswith('romacs-lint: '):
        unjudged = [line for line in errors.splitlines() if line.startswith('romacs-lint: ')]
        return 'SKIP', lines[-1].removeprefix('romacs-lint: '), lines[:-1] + unjudged
    if status not in (0, 1) or not lines:
        why = (errors.strip().splitlines() or ['no output'])[-1]
        return 'SKIP', 'tools/romacs-lint gave no result', [f'{why}; fix: pass --binary HOST, or build one (cargo build --profile gate -p romacs-vm-gui)']
    return ('FAIL' if status else 'ok'), lines[-1].removeprefix('romacs-lint: '), lines[:-1]


def lint_command(root, files, base, binary):
    """The tools/romacs-lint run of FILES against the revision BASE, by the host BINARY or the lint's own choice."""
    return [sys.executable, '-B', str(root / 'tools/romacs-lint'), '--base', base, *(['--binary', binary] if binary else []), *files]


def lint(root, names, trunk, binary):
    """(STATUS, SUMMARY, FINDINGS) of the lint on the Lisp among the changed paths NAMES:
    what the branch adds since its merge-base with TRUNK, the base the paths were taken from."""
    base = git_changes.merge_base(root, trunk)
    files = lisp_files(names, root, moved_unchanged(root, base))
    if not files:
        return 'ok', 'no runtime Lisp file changed', []
    # Inside Romacs the environment names the running session's Lisp, not this tree's.
    env = {k: v for k, v in os.environ.items() if k not in EDITOR_LAUNCH}
    done = subprocess.run(lint_command(root, files, base, binary), cwd=root, env=env, capture_output=True, text=True,
                          errors='replace', stdin=subprocess.DEVNULL)
    return lint_stage(done.returncode, done.stdout, done.stderr)


def macos(root, names):
    """(STATUS, SUMMARY, FINDINGS) of the macOS type check, for a change that can break it."""
    if sys.platform == 'darwin':
        return 'ok', 'this host compiles it', []
    if not any(impact.NATIVE.search(name) for name in names):
        return 'ok', 'no native source changed', []
    done = subprocess.run([sys.executable, '-B', str(root / 'tools/check-macos')], cwd=root, capture_output=True, text=True, errors='replace')
    if done.returncode == 0:
        return 'ok', 'type-checks for aarch64-apple-darwin', []
    if done.returncode == 1:
        return 'FAIL', 'does not type-check for aarch64-apple-darwin', [*(build_errors(done.stderr) or done.stderr.splitlines()[-2:]), 'fix: tools/check-macos PACKAGE shows it whole']
    return 'SKIP', 'incomplete: tools/check-macos could not run', done.stderr.splitlines()[-2:]


# The loaddefs files.

def loaddefs(root, names, binary):
    """(STATUS, SUMMARY, FINDINGS) of tools/lisp-loaddefs --check, for a change that can move them."""
    touched = [n for n in names if (n.startswith('lisp/') and n.endswith('.el')) or n.startswith('etc/themes/')]
    if not touched:
        return 'ok', 'no Lisp or theme file changed', []
    command = [sys.executable, '-B', str(root / 'tools/lisp-loaddefs'), '--check', *(['--binary', binary] if binary else [])]
    done = subprocess.run(command, cwd=root, capture_output=True, text=True)
    if done.returncode == 0:
        return 'ok', 'the loaddefs files are current', []
    findings = [line for line in done.stdout.splitlines() if line.startswith('lisp/')]
    if findings:
        return 'FAIL', f'{len(findings)} loaddefs file(s) out of date', findings
    why = (done.stderr.strip().splitlines() or ['no output'])[-1]
    return 'SKIP', 'tools/lisp-loaddefs could not run', [f'{why}; fix: build romacs-vm-gui or pass --binary']


# The tests a change can reach.

def plan(answer, root, structural=None, covered=()):
    """IMPACT's runs for ANSWER, one a package, less the rules that run the
    compiler, left to tools/test full, and those another stage COVERED. None
    when the change reaches everything."""
    return impact.runs(answer, root, leave=(*impact.SLOW_RULES, *covered), structural=structural)


def left(answer):
    """What this check does not run of ANSWER, as text: slow rules and live harnesses."""
    slow = ', '.join(name.split('::')[1] for name in impact.SLOW_RULES)
    harnesses = ', '.join(sorted(answer['harnesses']))
    return f'tools/test full runs {slow}' + (f'; live harnesses separate: {harnesses}' if harnesses else '')


def toolchain_path(env):
    """ENV's PATH (tool_env.prepare_shell orders it) when it has cargo and cargo-nextest, else None,
    so ended that the cargo-nextest found here is the one run."""
    path = env.get('PATH', '')
    if not all(shutil.which(tool, path=path) for tool in ('cargo', 'cargo-nextest')):
        return None
    return tool_env.with_cargo_home(path, env)


NO_CARGO = ('SKIP', 'incomplete: no cargo (neither tools/agent-env, PATH nor ROMACS_TOOLCHAIN_BIN and ROMACS_NEXTEST_BIN has cargo and cargo-nextest)',
            ['fix: run tools/agent-env --wait to see why it has none, or put the pinned toolchain on PATH'])
RULE_THREADS = 4    # at most, for the source rules


@contextlib.contextmanager
def toolchain(trunk):
    """Whether there is a toolchain. What a stage runs finds it on PATH and compares with
    TRUNK, as resolved here: its own default may name nothing in this clone. The caller's
    settings are put back."""
    path = toolchain_path(os.environ)
    if path is None:
        yield False
        return
    settings = {'PATH': path, 'ROMACS_BASE': trunk}
    before = {name: os.environ.get(name) for name in settings}
    os.environ.update(settings)
    try:
        yield True
    finally:
        for name, value in before.items():
            if value is None:
                del os.environ[name]
            else:
                os.environ[name] = value


def failures(log):
    """The failing tests of a nextest LOG as ((BINARY_ID, TEST), panic lines) pairs."""
    found, lines = {}, log.splitlines()
    for index, line in enumerate(lines):
        failed = re.match(r'\s+(?:FAIL|TIMEOUT|SIG[A-Z0-9]+|ABORT|EXEC FAIL)\b.*?\]\s+(?:\(.*?\)\s+)?(\S+)\s+(\S+)\s*$', line)
        if failed:
            found.setdefault(failed.groups(), [])
        panic = re.match(r"\s+thread '([^']+)' \(\d+\) panicked at ", line)
        if panic:
            why = []
            for after in lines[index + 1:index + 12]:
                if not after.strip() or 'RUST_BACKTRACE' in after:
                    break
                why.append(after.strip())
            for test in found:
                if test[1] == panic[1] and not found[test]:
                    found[test] = why
    return sorted(found.items())


def build_errors(log, limit=4):
    """The compiler's errors in a nextest LOG, each its message and where it is: what a
    run that did not build says, rather than leaving the log to be read."""
    lines, found = log.splitlines(), []
    for index, line in enumerate(lines):
        # nextest's own closing words are no compiler error.
        if re.match(r'error(\[E\d+\])?: ', line) and not line.startswith(('error: could not compile', 'error: command', 'error: test run failed')):
            at = next((after.strip().removeprefix('--> ') for after in lines[index + 1:index + 4] if '-->' in after), '')
            found.append(f'{at}: {line}' if at else line)
    return list(dict.fromkeys(found))[:limit]


def log_path(root, name='tests'):
    cache = Path(os.environ.get('XDG_CACHE_HOME') or Path.home() / '.cache') / 'romacs/dev-check'
    cache.mkdir(parents=True, exist_ok=True)
    return cache / (re.sub(r'[^A-Za-z0-9_.-]', '-', str(root).strip('/')) + f'-{name}.log')


def tests(root, names, threads, trunk):
    """(STATUS, SUMMARY, FINDINGS) of the tests the change can reach since TRUNK."""
    if not impact.rust_needed(names):
        return 'ok', 'no Rust test reached', []
    with toolchain(trunk) as found:
        return run_tests(root, names, threads) if found else NO_CARGO


def source_rules(root, names, trunk, threads):
    """(STATUS, SUMMARY, FINDINGS) of the rules that read the Rust sources, for a change
    to a crate they read: a lint, though Cargo runs it as tests."""
    if not impact.source_rules_needed(names):
        return 'ok', 'no source the VM rules read changed', []
    with toolchain(trunk) as found:
        if not found:
            return NO_CARGO
        try:
            command, env = build_scope.scoped(source_rules_command(min(threads, RULE_THREADS)), os.environ)
        except ValueError as exc:
            return 'SKIP', 'the source rules did not run', [str(exc)]
        failed, log, spent = run_builds(root, [([command], {'CARGO_BUILD_JOBS': env['CARGO_BUILD_JOBS']})], 'source-rules')
    if failed:
        return failed_runs(log.read_text(errors='replace'), spent)
    return 'ok', f'{len(impact.SOURCE_RULES)} source rule file(s) hold ({spent})', []


def source_rules_command(threads):
    """The run of every source rule on THREADS workers, in the gate profile the tests stage builds too."""
    package = impact.SOURCE_RULES[0].partition('::')[0]
    flags = [flag for rule in impact.SOURCE_RULES for flag in ('--test', rule.partition('::')[2])]
    return commands([(package, flags, 'all()')], threads)[0]


def test_environment(scratch, environ=os.environ):
    """Isolate tests from the running editor and desktop session."""
    return {k: v for k, v in environ.items() if k not in EDITOR_LAUNCH} | {'TMPDIR': scratch}


# The editor runs these programs from beside its own binary (romacs-keeper.el,
# romacs-agent.el, romacs-attach.el, browser_service.rs). Cargo builds a package's
# own binaries for its tests, never another package's, so a run of the editor's
# tests builds them first.
HOST = 'romacs-vm-gui'
COMPANIONS = {
    'romacs-mcp': ('romacs-mcp', 'romacs-agent-host'),
    'romacs-attach': ('romacs-attach-tool',),
    'romacs-keeper': ('romacs-keeper',),
    'romacs-browser': ('romacs-browser',),
    'romacs-mail': ('romacs-mail',),
}


def companion_build(runs):
    """The command that builds the editor's companions into the gate profile's
    directory before RUNS, or None when no run is the editor's. Cargo makes it
    a no-op once they are built."""
    if all(package != HOST for package, _, _ in runs):
        return None
    return ['cargo', 'build', '--profile', 'gate', '--locked', '--offline',
            *(flag for package in COMPANIONS for flag in ('-p', package)),
            *(flag for names in COMPANIONS.values() for name in names for flag in ('--bin', name))]


def commands(runs, threads):
    """Run each display package serially and give other packages THREADS workers."""
    build = companion_build(runs)
    return ([build] if build else []) + [
        ['cargo', 'nextest', 'run', '--cargo-profile', 'gate', '--locked', '--offline', '-p', package, *flags,
         '--test-threads', str(1 if package in DISPLAY_PACKAGES else threads),
         '--no-fail-fast', '--retries', '0', '--no-tests=fail', '--message-format', 'human', '--color', 'never',
         '--status-level', 'fail', '--final-status-level', 'fail', '-E', rule]
        for package, flags, rule in runs]


def split_runs(runs, entries):
    """Move ENTRIES out of the normal RUNS and into exact, per-package runs."""
    targets, terms = {}, {}
    for binary, name in entries:
        package, _, target = binary.partition('::')
        targets.setdefault(package, set()).add(target)
        terms.setdefault(package, []).append(f'(binary_id(={binary}) & test(={name}))')
    rules = {package: ' | '.join(tests) for package, tests in terms.items()}
    normal = [(package, flags, f'({rule}) & not ({rules[package]})' if package in rules else rule)
              for package, flags, rule in runs]
    separate = [(package, [flag for target in sorted(targets[package])
                           for flag in (('--test', target) if target else ('--lib',))], rule)
                for package, rule in rules.items()]
    return normal, separate


def run_tests(root, names, threads):
    """The tests stage on ROOT's tree, with the toolchain on PATH."""
    metadata = impact.metadata_of(root)
    answer = impact.select(names, root, metadata)
    try:
        entries = impact.selected_nonincremental(impact.nonincremental_tests(root), answer)
    except (OSError, ValueError) as exc:
        return 'FAIL', 'could not read the non-incremental test list', [f'{exc}; fix: check the listed test identities']
    covered = impact.SOURCE_RULES if impact.source_rules_needed(names) else ()    # by the source-rules stage
    runs = plan(answer, root, covered=covered)
    if runs is None:
        runs = plan({**answer, 'everything': False, 'packages': {}, 'files': {}, 'leave': []}, root, structural=True, covered=covered)
    normal, separate = split_runs(runs, entries)
    if not normal and not separate:
        harnesses = ', '.join(sorted(answer['harnesses']))
        summary = f'no Rust test reached; live harnesses: {harnesses}' if harnesses else 'no Rust test reached'
        return 'ok', summary, []
    status, log, spent = execute(root, normal, threads, separate, metadata['target_directory'])
    if status:
        return failed_runs(log.read_text(errors='replace'), spent)
    if answer['everything']:
        why = ', '.join(answer['reasons'][:3]) + (' ...' if len(answer['reasons']) > 3 else '')
        return 'SKIP', f'the change reaches everything ({why}): the structural rules and non-incremental tests hold ({spent})', [
            'fix: run `tools/test full` on a clean commit for the whole suite']
    reached = f'{len(answer["packages"])} package(s) and {len(answer["files"])} test file(s) reached'
    return 'ok', f'{reached} hold ({spent}); {left(answer)}', []


def execute(root, runs, threads, separate, target):
    """Run each selection, sharing builds with the same codegen. Return (FAILED, LOG, SPENT)."""
    if separate and os.environ.get('CARGO_INCREMENTAL') != '1':
        return run_builds(root, [(commands(runs + separate, threads), {'CARGO_INCREMENTAL': '0'})])
    sibling = Path(target).with_name(Path(target).name + '-nonincremental')
    return run_builds(root, [(commands(runs, threads), {}), (commands(separate, threads), {
        'CARGO_INCREMENTAL': '0', 'CARGO_TARGET_DIR': str(sibling)})])


def run_builds(root, builds, name='tests'):
    """Run BUILDS, each its commands and what they change in the tests'
    environment, logged as NAME. Return (FAILED, LOG, SPENT)."""
    log, started = log_path(root, name), time.monotonic()
    with log.open('w', encoding='utf-8', errors='replace') as sink, \
         tempfile.TemporaryDirectory(prefix='rdc-', dir=log.parent) as scratch:
        env = test_environment(scratch)
        codes = [code for work, changes in builds for code in run_commands(root, work, env | changes, sink)]
    return any(codes), log, f'{time.monotonic() - started:.0f} s, log {log}'


def run_commands(root, commands, env, sink):
    """Log each command and return its exit code."""
    codes = []
    for command in commands:
        sink.write(f'$ {" ".join(command)}\n')
        sink.flush()
        try:
            code = subprocess.run(command, cwd=root, env=env, stdin=subprocess.DEVNULL,
                                  stdout=sink, stderr=subprocess.STDOUT).returncode
        except OSError as exc:
            sink.write(f'error: {exc}\n')
            code = 1
        codes.append(code)
    return codes


def failed_runs(log, spent):
    """Report failed runs from the test log."""
    failed, errors = failures(log), build_errors(log)
    findings = [f'{binary} {test}: {" ".join(why)[:400] or "see the log"}' for (binary, test), why in failed] + \
               [f'{error}; fix: make it compile' for error in errors]
    if not failed:
        return 'FAIL', f'the tests did not build or run ({spent})', findings or ['fix: read the log']
    built = '; and a package did not build' if errors else ''
    return 'FAIL', f'{len(failed)} test(s) failed of what the change reaches{built} ({spent})', findings


def python_stage(root, files):
    command = [sys.executable, '-B', 'tools/lib/python_tests.py', *files]
    done = subprocess.run(command, cwd=root, capture_output=True, text=True)
    status = {0: 'ok', 1: 'FAIL'}.get(done.returncode, 'SKIP')
    return status, done.stdout.strip() or 'Python runner did not finish', done.stderr.splitlines()


def report(stages):
    """The lines for STAGES, (NAME, STATUS, SUMMARY, FINDINGS): failures first, and the verdict."""
    order = {'FAIL': 0, 'SKIP': 1, 'ok': 2}
    lines = []
    for name, status, summary, findings in sorted(stages, key=lambda stage: order[stage[1]]):
        lines.append(f'{name}: {status} {summary}')
        lines.extend(f'  {finding}' for finding in findings)
    for status, verdict, code in (('FAIL', 'FAIL', 1), ('SKIP', 'INCOMPLETE', 2)):
        names = [name for name, result, _, _ in stages if result == status]
        if names:
            return lines + [f'dev-check: {verdict} ({", ".join(names)})'], code
    return lines + ['dev-check: ok'], 0


def positive(text):
    """TEXT as a positive count."""
    count = int(text)
    if count < 1:
        raise argparse.ArgumentTypeError(f'must be positive: {text}')
    return count


def arguments(argv: list[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(prog='tools/test preflight', description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('--trunk', default=os.environ.get('ROMACS_BASE', 'beta'), metavar='BASE',
                        help='compare against BASE (default $ROMACS_BASE or beta)')
    parser.add_argument('--binary', metavar='FILE', help='Romacs for lint and loaddefs')
    parser.add_argument('--no-tests', action='store_true',
                        help='omit affected suites, keeping source rules and the macOS type check')
    parser.add_argument('--threads', type=positive, default=8, metavar='N',
                        help='test workers (default 8, one for display packages)')
    return parser.parse_args(argv)


def main(argv: list[str]) -> int:
    args = arguments(argv)
    tool_env.prepare_shell(ROOT)
    trunk = git_changes.trunk(ROOT, args.trunk)
    try:
        names = git_changes.changed(ROOT, trunk)
    except ValueError as exc:
        print(f'dev-check: {exc}', file=sys.stderr)
        return 2
    stages = [
        ('forecast', *forecast(ROOT, trunk)),
        ('generated', *generated(ROOT)),
        ('agents', *agents(ROOT)),
        ('git-tests', *git_tests(ROOT)),
        ('functions', *functions(ROOT, trunk)),
        ('epoch', *epoch(ROOT)),
        ('lint', *lint(ROOT, names, trunk, args.binary)),
        ('source-rules', *source_rules(ROOT, names, trunk, args.threads)),
        ('loaddefs', *loaddefs(ROOT, names, args.binary)),
        ('macos', *macos(ROOT, names)),
    ]
    if not args.no_tests:
        files = impact.python_files(names)
        if files:
            stages.append(('python', *python_stage(ROOT, files)))
        stages.append(('tests', *tests(ROOT, names, args.threads, trunk)))
    lines, status = report(stages)
    print('\n'.join(lines))
    return status
