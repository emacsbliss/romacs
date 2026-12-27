"""Dirty-tree checks, impact selection and the MCP report."""
import io
import os
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/lib'))
import preflight as check  # noqa: E402

DISPLAY = {'romacs-display-runtime', 'romacs-renderer-wgpu', 'romacs-font', 'romacs-face', 'romacs-gui-oracle',
           'romacs-display-protocol', 'romacs-test-fonts', 'romacs-layout-input', 'romacs-layout', 'romacs-vm-gui'}


def marked(ours, base, theirs):
    return '\n'.join(['before', '<<<<<<< beta', *ours, '||||||| 0123abc', *base, '=======', *theirs, '>>>>>>> HEAD', 'after'])


class Kind(unittest.TestCase):
    def test_both_sides_adding_at_one_place_is_additive(self):
        self.assertEqual(check.kind(marked(['a', 'ours'], ['a'], ['a', 'theirs'])), 'additive')
        self.assertEqual(check.kind(marked(['ours'], [], ['theirs'])), 'additive')

    def test_a_side_rewriting_a_base_line_is_an_overlap(self):
        self.assertEqual(check.kind(marked(['a2', 'ours'], ['a'], ['a', 'theirs'])), 'overlap')

    def test_one_overlapping_hunk_makes_the_file_an_overlap(self):
        text = marked(['ours'], [], ['theirs']) + '\n' + marked(['x'], ['a'], ['y'])
        self.assertEqual(check.kind(text), 'overlap')

    def test_a_file_with_no_hunk_conflicts_whole(self):
        self.assertEqual(check.kind('a\nb\n'), 'whole')

    def test_a_file_one_landing_in_twenty_touches_is_hot(self):
        self.assertEqual(check.conflict('a.rs', 'overlap', 7),
                         'conflict a.rs: overlap (7 of the last 150 landings touched it), '
                         'both sides rewrote the same lines; fix: merge the trunk in and resolve it')
        self.assertEqual(check.conflict('a.rs', 'additive', 8),
                         'conflict a.rs: additive in a hot file (8 of the last 150 landings touched it), both sides add at the '
                         "same place; fix: merge the trunk in and keep both sides' lines, then land at once: it moves often")

    def test_landings_count_each_file_once_a_landing(self):
        touched = check.landings('\0\na.rs\0b.rs\0\0\na.rs\0')
        self.assertEqual((touched['a.rs'], touched['b.rs'], touched['c.rs']), (2, 1, 0))


class GitTree(unittest.TestCase):
    def setUp(self):
        self.repo = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.git('init', '-q', '-b', 'beta')

    def git(self, *args):
        # A throwaway fixture: no identity or signing key of the caller's.
        subprocess.run(['git', '-c', 'user.name=t', '-c', 'user.email=t@t', '-c', 'commit.gpgsign=false', *args],
                       cwd=self.repo, check=True)

    def write(self, name, text):
        (self.repo / name).parent.mkdir(parents=True, exist_ok=True)
        (self.repo / name).write_text(text)

    def commit(self, message, files, removed=()):
        for name, text in files.items():
            self.write(name, text)
        for name in removed:
            self.git('rm', '-q', name)
        self.git('add', '.')
        self.git('commit', '-q', '-m', message)


class Forecast(GitTree):
    def setUp(self):
        super().setUp()
        self.commit('base', {'list.txt': 'a\nz\n', 'code.rs': 'fn f() { 1 }\n', 'gone.rs': 'x\n'})
        self.git('checkout', '-q', '-b', 'lane')

    def test_a_branch_the_trunk_has_not_passed_merges_cleanly(self):
        self.commit('lane', {'new.rs': 'y\n'})
        status, summary, findings = check.forecast(self.repo, 'beta')
        self.assertEqual((status, findings), ('ok', []))
        self.assertIn('0 landing(s) behind', summary)

    def test_each_conflicting_file_is_named_with_its_kind(self):
        self.commit('lane', {'list.txt': 'a\nlane\nz\n', 'code.rs': 'fn f() { 2 }\n', 'gone.rs': 'lane\n'})
        self.git('checkout', '-q', 'beta')
        self.commit('trunk', {'list.txt': 'a\ntrunk\nz\n', 'code.rs': 'fn f() { 3 }\n'}, removed=['gone.rs'])
        self.git('checkout', '-q', 'lane')
        status, summary, findings = check.forecast(self.repo, 'beta')
        self.assertEqual(status, 'FAIL')
        self.assertIn('3 conflict(s) with beta', summary)
        self.assertIn('(1 landing(s) behind)', summary)
        kinds = {finding.split(':')[0]: finding.split(': ')[1].split(' ')[0] for finding in findings}
        self.assertEqual(kinds, {'conflict list.txt': 'additive', 'conflict code.rs': 'overlap', 'conflict gone.rs': 'whole'})
        self.assertTrue(all('(2 of the last 150 landings touched it)' in finding for finding in findings))

    def test_a_path_git_would_quote_is_read_as_it_is(self):
        name = 'ελληνικά "x".rs'
        self.git('checkout', '-q', 'beta')
        self.commit('base 2', {name: 'fn f() { 1 }\n'})
        self.git('checkout', '-q', 'lane')
        self.git('merge', '-q', 'beta')
        self.commit('lane', {name: 'fn f() { 2 }\n'})
        self.git('checkout', '-q', 'beta')
        self.commit('trunk', {name: 'fn f() { 3 }\n'})
        self.git('checkout', '-q', 'lane')
        self.assertEqual(check.forecast(self.repo, 'beta')[2],
                         [check.conflict(name, 'overlap', 2)])

    def test_an_owned_move_is_linted_in_both_subsystems(self):
        old = 'lisp/ui/romacs-list-whole.el'
        new = 'lisp/completion/romacs-list-whole.el'
        (self.repo / new).parent.mkdir(parents=True)
        self.commit('source', {old: (ROOT / old).read_text(),
                               'lisp/bundled.json': (ROOT / 'lisp/bundled.json').read_text()})
        self.git('mv', old, new)
        moved = check.moved_unchanged(self.repo, 'HEAD')
        self.assertEqual(check.lisp_files({old, new}, self.repo, moved), [new])
        lint = runpy.run_path(str(ROOT / 'tools/romacs-lint'))
        copies = self.repo / 'copies'
        lint['base_files'](self.repo, 'HEAD', [self.repo / new], copies)
        self.assertEqual([p.read_text() for p in copies.glob('*/' + old)], [(ROOT / old).read_text()])

    def test_only_exact_renames_count_as_moved(self):
        self.commit('more', {'kept.el': '(a)\n', 'edited.el': '(b)\n(c)\n(d)\n'})
        base = subprocess.run(['git', 'rev-parse', 'HEAD'], cwd=self.repo, capture_output=True, text=True).stdout.strip()
        (self.repo / 'lisp').mkdir()
        self.git('mv', 'kept.el', 'lisp/kept.el')
        self.git('mv', 'edited.el', 'lisp/edited.el')
        self.git('commit', '-q', '-m', 'move')
        (self.repo / 'lisp/edited.el').write_text('(b)\n(c)\n(e)\n')
        self.assertEqual(check.moved_unchanged(self.repo, base), {'lisp/kept.el': 'kept.el'})

    def test_uncommitted_work_is_said_to_be_left_out(self):
        (self.repo / 'new.rs').write_text('y\n')
        self.assertIn('1 uncommitted path(s) are not in the forecast', check.forecast(self.repo, 'beta')[2][0])


class Lint(unittest.TestCase):
    def test_runtime_lisp_that_is_still_there_is_linted(self):
        names = {'lisp/elisp/tools/romacs-lint.el', 'lisp/session/romacs-deleted-by-the-change.el', 'lisp/editing/simple.el',
                 'lisp/session/README', 'crates/romacs-vm/src/gc.rs', 'lisp/packages/gnosis/gnosis.el'}
        self.assertEqual(check.lisp_files(names, ROOT), ['lisp/editing/simple.el', 'lisp/elisp/tools/romacs-lint.el'])

    def test_a_file_moved_with_its_text_unchanged_is_not_linted(self):
        names = {'lisp/editing/simple.el', 'lisp/elisp/tools/romacs-lint.el'}
        self.assertEqual(check.lisp_files(names, ROOT, {'lisp/editing/simple.el': 'lisp/simple.el'}), ['lisp/elisp/tools/romacs-lint.el'])

    def test_the_loaddefs_stage_runs_only_for_lisp_and_themes(self):
        self.assertEqual(check.loaddefs(ROOT, {'crates/romacs-vm/src/gc.rs', 'lisp/GENERATED'}, None),
                         ('ok', 'no Lisp or theme file changed', []))

    def test_the_macos_stage_checks_native_changes_and_never_passes_unrun(self):
        done = lambda code, stderr='': subprocess.CompletedProcess([], code, '', stderr)
        with patch.object(check.sys, 'platform', 'linux'), patch.object(check.subprocess, 'run') as run:
            self.assertEqual(check.macos(ROOT, {'lisp/browser/romacs-browser.el'})[:2], ('ok', 'no native source changed'))
            run.assert_not_called()
            for code, status in ((0, 'ok'), (1, 'FAIL'), (2, 'SKIP')):
                run.return_value = done(code, 'error[E0425]: cannot find it\n  --> crates/a/src/b.rs:1:2\n')
                with self.subTest(code=code):
                    self.assertEqual(check.macos(ROOT, {'crates/romacs-vm/src/gc.rs'})[0], status)

    def test_the_lint_is_given_the_base_the_paths_came_from(self):
        command = check.lint_command(ROOT, ['lisp/session/a.el'], 'abc123', '/x/romacs-vm-gui')
        self.assertEqual(command[2:], [str(ROOT / 'tools/romacs-lint'), '--base', 'abc123', '--binary', '/x/romacs-vm-gui', 'lisp/session/a.el'])
        self.assertNotIn('--binary', check.lint_command(ROOT, ['lisp/session/a.el'], 'abc123', None))

    def test_the_lints_closing_line_is_the_summary(self):
        output = "lisp/session/a.el:3: error: in f: `g' is not defined; fix: require its library\nromacs-lint: 1 file, 1 error, 0 warnings, 0 hints new since abc\n"
        self.assertEqual(check.lint_stage(1, output, ''),
                         ('FAIL', '1 file, 1 error, 0 warnings, 0 hints new since abc',
                          ["lisp/session/a.el:3: error: in f: `g' is not defined; fix: require its library"]))
        self.assertEqual(check.lint_stage(0, 'romacs-lint: 1 file, 0 errors, 0 warnings, 0 hints\n', ''),
                         ('ok', '1 file, 0 errors, 0 warnings, 0 hints', []))

    def test_a_lint_that_left_a_file_unjudged_is_incomplete_with_what_it_found(self):
        output = 'romacs-lint: 1 file, 0 errors, 0 warnings, 0 hints new since abc (0 older not shown; --all shows them); 1 more gave no result, so the lint is incomplete\n'
        errors = 'invalid Unicode text\nromacs-lint: lisp/b.el gives no result (exit 255), nor did it at the base (exit 255)\n'
        self.assertEqual(check.lint_stage(2, output, errors),
                         ('SKIP', output.strip().removeprefix('romacs-lint: '),
                          ['romacs-lint: lisp/b.el gives no result (exit 255), nor did it at the base (exit 255)']))

    def test_a_lint_that_gave_no_result_is_not_a_pass(self):
        status, summary, findings = check.lint_stage(2, '', 'usage: romacs-lint\nromacs-lint: error: no host at /x/romacs-vm-gui\n')
        self.assertEqual((status, summary), ('SKIP', 'tools/romacs-lint gave no result'))
        self.assertIn('no host at /x/romacs-vm-gui; fix: pass --binary HOST', findings[0])


def answer(packages=(), files=(), everything=False, harnesses=()):
    """An answer of impact.select's shape, as the tests stage reads it."""
    return {'everything': everything, 'reasons': ['Cargo.lock'] if everything else [], 'packages': {p: 'changed' for p in packages},
            'files': {f: 'changed' for f in files}, 'harnesses': {h: 'changed' for h in harnesses}}


def workers(steps):
    return [(step[step.index('-p') + 1], step[step.index('--test-threads') + 1]) for step in steps if step[1] == 'nextest']


def expected_workers(found, threads):
    return [(package, '1' if package in DISPLAY else str(threads)) for package, _ in found]


class Toolchain(unittest.TestCase):
    def script(self, name, body=''):
        path = self.root / name
        path.parent.mkdir(exist_ok=True)
        path.write_text(f'#!/bin/sh\n{body}\n')
        path.chmod(0o755)

    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory()))
        for name in ('rust/cargo', 'nextest/cargo-nextest', 'both/cargo', 'both/cargo-nextest'):
            self.script(name)
        config = self.root / '.config/environment.d/40-romacs-pins.conf'
        config.parent.mkdir(parents=True)
        config.write_text(f'ROMACS_TOOLCHAIN_BIN={self.root}/rust\nROMACS_DISPLAY_TOOLS={self.root}/display\n')

    def test_a_count_below_one_or_not_a_whole_number_is_refused_before_any_work(self):
        for value, said in (('0', 'must be positive: 0'), ('-1', 'must be positive: -1'),
                            ('x', "invalid positive value: 'x'"), ('1.5', "invalid positive value: '1.5'")):
            with self.subTest(value=value), patch('sys.stderr', new_callable=io.StringIO) as err, \
                 patch('sys.stdout', new_callable=io.StringIO) as out:
                with patch.object(check.tool_env, 'prepare_shell', side_effect=AssertionError), self.assertRaises(SystemExit) as raised:
                    check.main(['--threads', value])
                self.assertEqual((raised.exception.code, out.getvalue()), (2, ''))
                self.assertIn(f'argument --threads: {said}', err.getvalue())

    def test_the_shell_is_ready_before_git_and_no_merge_base_is_incomplete(self):
        self.script('rust/git', 'echo "$ROMACS_DISPLAY_TOOLS" > "$HOME/seen"\nexit 1')
        env = {'HOME': str(self.root), 'PATH': '/nowhere', 'ROMACS_DISPLAY_TOOLS': str(self.root / 'chosen')}
        for mode in ([], ['--no-tests']):
            with self.subTest(mode=mode), patch.dict(os.environ, env, clear=True), patch.object(check, 'ROOT', self.root), \
                 patch('sys.stdout', new_callable=io.StringIO) as out, patch('sys.stderr', new_callable=io.StringIO) as err:
                self.assertEqual(check.main([*mode, '--trunk', 'other']), 2)
                self.assertEqual((self.root / 'seen').read_text().strip(), env['ROMACS_DISPLAY_TOOLS'])
                self.assertEqual(out.getvalue(), '')
                self.assertEqual(err.getvalue(), 'dev-check: no merge-base with other; name the trunk with ROMACS_BASE\n')

    def stripped(self, agent_env, **env):
        self.script('tools/agent-env', agent_env)
        with patch.dict(os.environ, {'HOME': str(self.root / 'empty'), 'PATH': '/nowhere', **env}, clear=True):
            check.tool_env.prepare_shell(self.root)
            path = check.toolchain_path(os.environ)
            return path and tuple(str(Path(shutil.which(tool, path=path)).resolve()) for tool in ('cargo', 'cargo-nextest')), dict(os.environ)

    def profile(self, *programs):
        tools = self.root / 'profile/bin'
        shutil.rmtree(tools.parent, ignore_errors=True)
        tools.mkdir(parents=True)
        for name in programs:
            shutil.copy(self.root / 'both/cargo', tools / name)
        fonts = self.root / 'profile/etc/fonts/fonts.conf'
        fonts.parent.mkdir(parents=True)
        fonts.write_text('')
        return tools, f'[ "$1" = --wait ] && echo {tools}'

    def found(self, cargo, nextest):
        return str((self.root / cargo / 'cargo').resolve()), str((self.root / nextest / 'cargo-nextest').resolve())

    def test_a_stripped_shell_has_the_flakes_tools(self):
        tools, ready = self.profile('cargo', 'rustc', 'cargo-nextest', 'labwc')
        flake = self.found('profile/bin', 'profile/bin')
        found, env = self.stripped(ready)
        self.assertEqual(found, flake)
        self.assertEqual((env['ROMACS_TEST_LABWC'], env['ROMACS_GATE_FONTCONFIG']),
                         (str(tools / 'labwc'), str(self.root / 'profile/etc/fonts/fonts.conf')))
        self.assertEqual(self.stripped(ready, PATH=str(self.root / 'both'))[0], flake, 'before those on PATH')

    def test_the_callers_settings_win_over_the_flake_and_path(self):
        _, ready = self.profile('cargo', 'rustc', 'cargo-nextest', 'labwc')
        other_both = self.root / 'other-both'
        other_both.mkdir(exist_ok=True)
        for tool in ('cargo', 'cargo-nextest'):
            shutil.copy(self.root / 'both' / tool, other_both / tool)
        rust, nextest, both, other = (str(self.root / name) for name in ('rust', 'nextest', 'both', 'other-both'))
        flake = 'profile/bin'
        for agent_env, rest in ((ready, flake), ('exit 1', 'both')):
            for named, expected in (
                    ({'ROMACS_TOOLCHAIN_BIN': rust, 'ROMACS_NEXTEST_BIN': nextest}, ('rust', 'nextest')),
                    ({'ROMACS_TOOLCHAIN_BIN': rust}, ('rust', rest)),
                    ({'ROMACS_NEXTEST_BIN': nextest}, (rest, 'nextest')),
                    ({'ROMACS_NEXTEST_BIN': other}, (rest, 'other-both')),
                    ({'ROMACS_TOOLCHAIN_BIN': both, 'ROMACS_NEXTEST_BIN': nextest}, ('both', 'nextest')),
                    ({'ROMACS_TOOLCHAIN_BIN': rust, 'ROMACS_NEXTEST_BIN': both}, ('rust', 'both')),
                    ({'ROMACS_TOOLCHAIN_BIN': both, 'ROMACS_NEXTEST_BIN': other}, ('both', 'other-both'))):
                with self.subTest(rest=rest, named=named):
                    found, env = self.stripped(agent_env, PATH=both, ROMACS_TEST_LABWC='/chosen', **named)
                    self.assertEqual(found, self.found(*expected))
                    self.assertEqual(env['ROMACS_TEST_LABWC'], '/chosen')
                    self.assertEqual({name: env[name] for name in named}, named)

    def test_only_tools_that_run_are_named(self):
        both, pins = str(self.root / 'both'), check.tool_env.PINS
        _, ready = self.profile('cargo', 'rustc', 'cargo-nextest', 'sccache')
        _, env = self.stripped(ready)
        self.assertEqual(pins.keys() - env.keys(), {'ROMACS_DISPLAY_TOOLS', 'ROMACS_TEST_LABWC', 'ROMACS_TEST_WTYPE'})
        tools, ready = self.profile('cargo', 'rustc', 'weston', 'labwc')
        (tools / 'cargo').chmod(0o644)
        (tools / 'labwc').chmod(0o644)
        found, env = self.stripped(ready, PATH=both)
        self.assertEqual(found, self.found('both', 'both'))
        self.assertEqual(pins.keys() & env.keys(), {'ROMACS_GATE_FONTCONFIG'})

    def test_half_a_group_in_a_profile_already_on_path_hides_no_whole_one(self):
        shutil.copy(self.root / 'both/cargo', self.root / 'both/weston')
        tools, ready = self.profile('cargo', 'cargo-nextest', 'weston')  # No rustc, no Xvfb.
        found, env = self.stripped(ready, PATH=os.pathsep.join([str(tools), str(self.root / 'both')]))
        self.assertEqual(found, self.found('both', 'profile/bin'))
        self.assertEqual(shutil.which('weston', path=env['PATH']), str(self.root / 'both/weston'))

    def test_without_nix_the_tools_come_from_the_hosts_defaults_then_path(self):
        for failing in ('exit 1', f'echo {self.root}/absent/bin', 'true'):
            with self.subTest(agent_env=failing):
                self.assertEqual(self.stripped(failing, PATH=str(self.root / 'both'))[0], self.found('both', 'both'))
                self.assertIsNone(self.stripped(failing)[0])
                host = self.stripped(failing, HOME=str(self.root), PATH=str(self.root / 'nextest'))[0]
                self.assertEqual(host, self.found('rust', 'nextest'))
                host = self.stripped(failing, HOME=str(self.root), PATH=str(self.root / 'both'))[0]
                self.assertEqual(host, self.found('rust', 'both'), 'before PATH')

    def test_a_setting_that_repeats_the_hosts_pin_yields_to_the_flake(self):
        _, ready = self.profile('cargo', 'rustc', 'cargo-nextest', 'labwc')
        fonts = f'{self.root}/pinned.conf'
        with open(self.root / '.config/environment.d/40-romacs-pins.conf', 'a') as config:
            config.write(f'ROMACS_GATE_FONTCONFIG={fonts}\n')
        host = {'HOME': str(self.root), 'ROMACS_TOOLCHAIN_BIN': f'{self.root}/rust', 'ROMACS_GATE_FONTCONFIG': fonts}
        found, env = self.stripped(ready, **host)
        self.assertEqual(found, self.found('profile/bin', 'profile/bin'))
        flake = str(self.root / 'profile/etc/fonts/fonts.conf')
        self.assertEqual((env['ROMACS_GATE_FONTCONFIG'], env['FONTCONFIG_FILE']), (flake, flake))
        found, env = self.stripped(ready, **host | {'ROMACS_TOOLCHAIN_BIN': f'{self.root}/both', 'ROMACS_GATE_FONTCONFIG': '/mine'})
        self.assertEqual(found, self.found('both', 'profile/bin'))
        self.assertEqual(env['ROMACS_GATE_FONTCONFIG'], '/mine')

    def test_cargos_home_comes_last_so_it_does_not_win(self):
        # Cargo puts its home's bin before PATH only when PATH lacks it.
        both = str(self.root / 'both')
        self.assertEqual(check.toolchain_path({'PATH': both, 'CARGO_HOME': '/h'}), os.pathsep.join([both, '/h/bin']))
        self.assertEqual(check.toolchain_path({'PATH': os.pathsep.join(['/h/bin', both]), 'CARGO_HOME': '/h'}),
                         os.pathsep.join(['/h/bin', both]))

    def test_the_stage_runs_on_the_toolchains_path_and_puts_its_callers_back(self):
        path = os.pathsep.join([str(self.root / 'rust'), str(self.root / 'nextest')])
        names = ['crates/romacs-vm/src/gc.rs']
        with patch.dict(os.environ, PATH=path, CARGO_HOME='/h'), \
             patch.object(check, 'run_tests', side_effect=lambda *_: ('ok', os.environ['PATH'], [])) as run:
            self.assertEqual(check.tests(ROOT, names, 1, 'beta'), ('ok', os.pathsep.join([path, '/h/bin']), []))
            self.assertEqual(os.environ['PATH'], path)
            os.environ['PATH'] = str(self.root / 'nextest')
            self.assertEqual(check.tests(ROOT, names, 1, 'beta')[0], 'SKIP')
            self.assertEqual(os.environ['PATH'], str(self.root / 'nextest'))
            run.assert_called_once()

    def test_quiet_paths_skip_the_toolchain_check_and_run_no_rust_tests(self):
        with patch.dict(os.environ, {'PATH': '/nowhere'}, clear=True), \
             patch.object(check, 'run_tests', side_effect=AssertionError('must not run')):
            self.assertEqual(check.tests(ROOT, ['README.md', 'doc/benchmarks.md',
                                                'crates/romacs-vm-gui/harness/perfbench/readme.py'], 1, 'beta'),
                             ('ok', 'no Rust test reached', []))
            self.assertEqual(check.tests(ROOT, [], 1, 'beta'), ('ok', 'no Rust test reached', []))

    def test_the_tests_see_no_running_editors_launch_variables(self):
        env = check.test_environment('/scratch', {'PATH': '/usr/bin', 'ROMACS_SOURCE_DIRECTORY': '/elsewhere',
                                                  'ROMACS_RUNTIME_ROOT': '/build', 'WAYLAND_DISPLAY': 'wayland-1',
                                                  'ROMACS_TOOLCHAIN_BIN': '/rust'})
        self.assertEqual(env, {'PATH': '/usr/bin', 'ROMACS_TOOLCHAIN_BIN': '/rust', 'TMPDIR': '/scratch'})

    def test_neither_way_is_no_toolchain(self):
        self.assertIsNone(check.toolchain_path({'PATH': '/usr/bin'}))
        self.assertIsNone(check.toolchain_path({'PATH': str(self.root / 'rust')}))


class SourceRules(unittest.TestCase):

    def stage(self, names, code=0, log='', path='/tools', trunk='beta', threads=8):
        ran = []

        def run(command, *, env, stdout, **kwargs):
            ran.append((command, env))
            stdout.write(log)
            return subprocess.CompletedProcess(command, code)

        with tempfile.TemporaryDirectory() as cache, patch.dict(os.environ, {'XDG_CACHE_HOME': cache}), \
             patch.object(check, 'toolchain_path', return_value=path), \
             patch.object(check.build_scope, 'scope_available', return_value=True), \
             patch.object(check.subprocess, 'run', side_effect=run):
            return check.source_rules(ROOT, names, trunk, threads), ran

    def test_a_vm_source_runs_every_rule_under_the_memory_cap(self):
        (status, _, findings), ran = self.stage(['crates/romacs-vm/src/worker_jobs.rs'])
        self.assertEqual((status, findings, len(ran)), ('ok', [], 1))
        command, env = ran[0]
        self.assertEqual(command[0], 'systemd-run')
        self.assertEqual(env['PATH'], '/tools')
        self.assertEqual(env['CARGO_BUILD_JOBS'], os.environ.get('ROMACS_CLIPPY_JOBS') or os.environ.get('CARGO_BUILD_JOBS') or '4')
        self.assertEqual(command[command.index('cargo'):][:3], ['cargo', 'nextest', 'run'])
        self.assertEqual([command[i + 1] for i, word in enumerate(command) if word == '-p' and '=' not in command[i + 1]],
                         ['romacs-vm-test-build'])
        self.assertEqual({command[i + 1] for i, word in enumerate(command) if word == '--test'},
                         {rule.partition('::')[2] for rule in check.impact.SOURCE_RULES})

    def test_lisp_and_documents_build_nothing(self):
        (status, summary, _), ran = self.stage(['lisp/agents/romacs-agent.el', 'doc/testing.md', 'crates/romacs-vm/AGENTS.md',
                                                'crates/romacs-vm-gui/src/main.rs'])
        self.assertEqual((status, summary, ran), ('ok', 'no source the VM rules read changed', []))

    def test_a_broken_rule_fails_the_check(self):
        log = '        FAIL [   1.0s] (1/46) romacs-vm-test-build::host_boundary_lint host_boundary_holds\n'
        (status, _, findings), _ = self.stage(['crates/romacs-vm/src/worker_jobs.rs'], code=100, log=log)
        self.assertEqual(status, 'FAIL')
        self.assertIn('host_boundary_holds', findings[0])

    def test_no_toolchain_is_incomplete(self):
        (status, _, _), ran = self.stage(['crates/romacs-vm/src/gc.rs'], path=None)
        self.assertEqual((status, ran), ('SKIP', []))

    def test_the_rules_and_the_tests_compare_with_the_resolved_trunk(self):
        # A clone may have origin/beta alone, where the rules' own default names nothing.
        names, seen = ['crates/romacs-vm/src/gc.rs'], []
        with patch.dict(os.environ):
            os.environ.pop('ROMACS_BASE', None)
            _, ((_, env),) = self.stage(names, trunk='origin/beta')
            self.assertEqual(env['ROMACS_BASE'], 'origin/beta')
            with patch.object(check, 'toolchain_path', return_value='/tools'), \
                 patch.object(check, 'run_tests', side_effect=lambda *_: seen.append(os.environ['ROMACS_BASE'])):
                check.tests(ROOT, names, 1, 'origin/beta')
            self.assertEqual(seen, ['origin/beta'])
            self.assertNotIn('ROMACS_BASE', os.environ)

    def test_the_callers_thread_count_bounds_the_rules(self):
        for threads, workers in ((1, '1'), (3, '3'), (8, '4')):
            with self.subTest(threads=threads):
                _, ((command, _),) = self.stage(['crates/romacs-vm/src/gc.rs'], threads=threads)
                self.assertEqual(command[command.index('--test-threads') + 1], workers)


class Tests(unittest.TestCase):
    def test_a_change_that_reaches_no_rust_test_plans_nothing(self):
        self.assertEqual(check.plan(answer(), ROOT), [])
        self.assertEqual(check.plan(answer(harnesses=['scaling', 'world']), ROOT), [])

    def test_explicit_structural_omits_slow_rules(self):
        runs = {package: (flags, rule) for package, flags, rule in check.plan(answer(), ROOT, structural=True)}
        self.assertEqual(set(runs), {binary.split('::')[0] for binary in check.impact.STRUCTURAL})
        self.assertTrue(set(check.impact.SLOW_RULES) <= set(check.impact.STRUCTURAL))
        self.assertNotIn('compile_boundaries', runs['romacs-vm'][1])
        self.assertNotIn('primitive_gc_boundary', runs['romacs-vm'][1])
        self.assertIn('heap_boundary', runs['romacs-vm'][1])
        self.assertEqual(runs['romacs-vm'][0], ['--test', 'all'])
        self.assertIn('no_remote_references', runs['romacs-vm-test-build'][1])
        self.assertEqual(runs['romacs-vm-test-build'][0], ['--tests'])

    def test_a_reached_package_runs_whole_but_for_the_slow_rules(self):
        runs = {package: rule for package, _, rule in check.plan(answer(packages=['romacs-vm']), ROOT)}
        self.assertTrue(runs['romacs-vm'].startswith('(package(romacs-vm)) & not ('), runs['romacs-vm'])
        self.assertIn('compile_boundaries', runs['romacs-vm'])
        self.assertIn('primitive_gc_boundary', runs['romacs-vm'])

    def test_a_reached_crate_adds_its_own_rule(self):
        runs = {package: rule for package, _, rule in check.plan(answer(packages=['romacs-display-runtime']), ROOT)}
        self.assertIn('time_discipline_test', runs['romacs-display-runtime'])

    def test_the_editors_tests_build_its_companions_first(self):
        runs = check.plan(answer(packages=['romacs-vm-gui']), ROOT)
        steps = check.commands(runs, 2)
        self.assertEqual(steps[0][:3], ['cargo', 'build', '--profile'])
        self.assertEqual(steps[0][3], 'gate', 'beside the gate build the tests run')
        self.assertEqual([step[:3] for step in steps[1:]], [['cargo', 'nextest', 'run']] * len(runs))
        for package, names in check.COMPANIONS.items():
            self.assertIn(['-p', package], [steps[0][i:i + 2] for i in range(len(steps[0]))])
            for name in names:
                self.assertIn(['--bin', name], [steps[0][i:i + 2] for i in range(len(steps[0]))])

    def test_display_packages_run_one_worker_beside_the_others_threads(self):
        self.assertEqual(check.DISPLAY_PACKAGES, DISPLAY)
        runs = check.plan(answer(packages=['romacs-vm', 'romacs-vm-gui', 'romacs-face']), ROOT)
        found = workers(check.commands(runs, 8))
        self.assertEqual(found, expected_workers(found, 8))
        self.assertEqual([dict(found)[package] for package in ('romacs-vm', 'romacs-vm-gui', 'romacs-face')], ['8', '1', '1'])
        self.assertEqual({threads for _, threads in workers(check.commands(runs, 1))}, {'1'})

    def test_a_run_without_the_editor_builds_no_companion(self):
        runs = check.plan(answer(packages=['romacs-face']), ROOT)
        self.assertNotIn(check.HOST, [package for package, _, _ in runs])
        self.assertIsNone(check.companion_build(runs))
        self.assertEqual([step[:3] for step in check.commands(runs, 2)], [['cargo', 'nextest', 'run']] * len(runs))

    def test_each_companion_is_a_binary_of_its_package(self):
        import tomllib
        for package, names in check.COMPANIONS.items():
            manifest = tomllib.loads((ROOT / 'crates' / package / 'Cargo.toml').read_text())
            self.assertEqual(manifest['package']['name'], package)
            self.assertTrue(set(names) <= {b['name'] for b in manifest.get('bin', [])}, (package, names))

    def test_a_change_that_reaches_everything_has_no_plan(self):
        self.assertIsNone(check.plan(answer(everything=True), ROOT))

    def test_the_summary_names_what_is_left_to_the_full_suite_and_to_live_harnesses(self):
        self.assertEqual(check.left(answer(harnesses=['popup', 'agent'])),
                         'tools/test full runs compile_boundaries, primitive_gc_boundary; live harnesses separate: agent, popup')
        self.assertEqual(check.left(answer()), 'tools/test full runs compile_boundaries, primitive_gc_boundary')

    def test_a_build_that_failed_says_its_errors_and_where(self):
        log = '\n'.join([
            'error[E0433]: cannot find type `Path` in this scope',
            '   --> crates/romacs-vm/tests/gnu/../treesit.rs:303:16',
            '    |',
            'error[E0425]: cannot find function `bootstrapped` in this scope',
            '   --> crates/romacs-vm/tests/gnu/../treesit.rs:304:18',
            'error: could not compile `romacs-vm` (test "gnu") due to 2 previous errors',
            'error[E0433]: cannot find type `Path` in this scope',
            '   --> crates/romacs-vm/tests/gnu/../treesit.rs:303:16',
        ])
        self.assertEqual(check.build_errors(log), [
            'crates/romacs-vm/tests/gnu/../treesit.rs:303:16: error[E0433]: cannot find type `Path` in this scope',
            'crates/romacs-vm/tests/gnu/../treesit.rs:304:18: error[E0425]: cannot find function `bootstrapped` in this scope',
        ])

    def test_a_failed_test_and_a_failed_build_are_both_said(self):
        log = '\n'.join([
            '        FAIL [   0.1s] (1/9) romacs-vm::all quit_async::c_g_stops',
            "    thread 'quit_async::c_g_stops' (1) panicked at crates/romacs-vm/tests/all/../quit_async.rs:9:5:",
            '    it did not stop',
            '',
            'error[E0433]: cannot find type `Path` in this scope',
            '   --> crates/romacs-face/tests/x.rs:3:16',
            'error: test run failed',
        ])
        self.assertEqual(check.failed_runs(log, '9 s'), ('FAIL', '1 test(s) failed of what the change reaches; and a package did not build (9 s)', [
            'romacs-vm::all quit_async::c_g_stops: it did not stop',
            'crates/romacs-face/tests/x.rs:3:16: error[E0433]: cannot find type `Path` in this scope; fix: make it compile']))
        self.assertEqual(check.failed_runs('nothing useful', '9 s'), ('FAIL', 'the tests did not build or run (9 s)', ['fix: read the log']))

    def test_a_failing_rule_is_named_with_what_it_printed(self):
        log = '\n'.join([
            '        FAIL [   0.105s] (29/34) romacs-vm::all no_remote_references::cells_only_shrink',
            '  stderr ───',
            "    thread 'no_remote_references::cells_only_shrink' (3029322) panicked at crates/romacs-vm/tests/all/../no_remote_references.rs:857:5:",
            '    Vm.new_field: a cell no census names',
            '    note: run with `RUST_BACKTRACE=1` environment variable to display a backtrace',
            '',
            '        FAIL [   0.105s] (29/34) romacs-vm::all no_remote_references::cells_only_shrink',
        ])
        self.assertEqual(check.failures(log),
                         [(('romacs-vm::all', 'no_remote_references::cells_only_shrink'), ['Vm.new_field: a cell no census names'])])


class Functions(unittest.TestCase):
    def test_a_grown_long_function_fails(self):
        grown = ['long_functions: lisp/ui/a.el:1: f grew to 41 code lines from 40; fix: split it']
        with patch.object(check.smells, 'functions_held_to_base', return_value=grown):
            self.assertEqual(check.functions(ROOT, 'beta'), ('FAIL', '1 failing function finding(s)', grown))

    def test_no_finding_is_ok(self):
        with patch.object(check.smells, 'functions_held_to_base', return_value=[]):
            self.assertEqual(check.functions(ROOT, 'beta')[0], 'ok')


class Report(unittest.TestCase):
    def test_failures_come_first_and_decide_the_exit(self):
        lines, status = check.report([('forecast', 'ok', 'clean', []), ('lint', 'SKIP', 'no host', []),
                                      ('structural', 'FAIL', '1 rule(s) broken', ['a: b'])])
        self.assertEqual(lines, ['structural: FAIL 1 rule(s) broken', '  a: b', 'lint: SKIP no host',
                                 'forecast: ok clean', 'dev-check: FAIL (structural)'])
        self.assertEqual(status, 1)

    def test_the_verdict_names_only_the_incomplete_stages(self):
        lines, status = check.report([('forecast', 'ok', 'clean', []), ('lint', 'SKIP', 'one file unjudged', []),
                                      ('tests', 'SKIP', 'cargo is not on PATH', [])])
        self.assertEqual((lines[-1], status), ('dev-check: INCOMPLETE (lint, tests)', 2))

    def test_all_stages_passing_is_ok(self):
        self.assertEqual(check.report([('forecast', 'ok', 'clean', [])]), (['forecast: ok clean', 'dev-check: ok'], 0))


class Epoch(GitTree):
    def test_missing_and_empty_directories_fail(self):
        self.assertEqual(check.epoch(self.repo)[0], 'FAIL')
        (self.repo / check.EPOCH).mkdir(parents=True)
        self.assertEqual(check.epoch(self.repo)[0], 'FAIL')

    def test_malformed_names_and_non_files_fail(self):
        directory = self.repo / check.EPOCH
        directory.mkdir(parents=True)
        (directory / '2026-11-26-one').write_text('first change\n')
        (directory / 'next').write_text('wrong name\n')
        (directory / '2026-11-26-subdir').mkdir()
        status, _, findings = check.epoch(self.repo)
        self.assertEqual(status, 'FAIL')
        self.assertEqual(len(findings), 2)

    def test_fragments_merge_and_change_the_digest(self):
        def fragment(name):
            self.commit(name, {f'{check.EPOCH}/2026-11-26-{name}': f'{name} contract\n'})
            return self.digest()

        base = fragment('base')
        self.git('switch', '-q', '-c', 'first')
        first = fragment('one')
        self.git('switch', '-q', '-c', 'second', 'beta')
        second = fragment('two')
        self.git('merge', '-q', '--no-ff', '-m', 'combine fragments', 'first')
        self.assertEqual(len({base, first, second, self.digest()}), 4)
        self.assertEqual(sorted(p.name for p in (self.repo / check.EPOCH).iterdir()),
                         ['2026-11-26-base', '2026-11-26-one', '2026-11-26-two'])
        self.assertEqual(check.epoch(self.repo)[0], 'ok')

    def digest(self):
        from hashlib import sha256
        names = sorted(p.name for p in (self.repo / check.EPOCH).iterdir())
        return sha256(''.join(name + '\0' for name in names).encode()).hexdigest()


class Nonincremental(unittest.TestCase):
    BINARY = 'romacs-vm::primitive_call_cost'
    NAME = 'a_cold_list_scan_costs_what_the_plain_scan_does'
    EXACT = f'(binary_id(={BINARY}) & test(={NAME}))'

    def test_manifest_parses_as_binary_and_exact_name_pairs(self):
        entries = check.impact.nonincremental_tests(ROOT)
        self.assertIn((self.BINARY, self.NAME), entries)
        self.assertIn(('romacs-vm', 'threaded::dispatch_tests::every_dispatch_is_a_jump'), entries)

    def test_the_selected_test_runs_once_in_the_sibling_target(self):
        stage, calls = self.run_stage(answer(files=[self.BINARY]))
        self.assertEqual((stage[0], stage[2]), ('ok', []))
        vm, = [call for call in calls if call[1]['CARGO_TARGET_DIR'] == '/lane/target'
               and 'romacs-vm' in call[0]]
        cost, = [call for call in calls if call[1]['CARGO_TARGET_DIR'] == '/lane/target-nonincremental']
        self.assertIn(self.EXACT, vm[0][-1].rsplit('& not (', 1)[1])
        self.assertEqual(vm[1]['CARGO_INCREMENTAL'], '1')
        self.assertEqual(cost[1]['CARGO_INCREMENTAL'], '0')
        self.assertIn(self.EXACT, cost[0][-1])
        self.assertNotIn('every_dispatch_is_a_jump', cost[0][-1])
        self.assertEqual(cost[0][cost[0].index('--test-threads'):-2], vm[0][vm[0].index('--test-threads'):-2])

    def test_split_codegen_runs_give_display_packages_one_worker(self):
        selections = (answer(packages=['romacs-vm', 'romacs-vm-gui'], files=[self.BINARY]), answer(everything=True))
        for selection in selections:
            for incremental in ('1', '0'):
                with self.subTest(everything=selection['everything'], incremental=incremental):
                    stage, calls = self.run_stage(selection, incremental=incremental, threads=8)
                    self.assertNotEqual(stage[0], 'FAIL', stage)
                    nextest = [(cmd, env) for cmd, env in calls if cmd[1] == 'nextest']
                    found = workers([cmd for cmd, _ in nextest])
                    self.assertEqual(found, expected_workers(found, 8))
                    nonincremental = {package for (package, _), (_, env) in zip(found, nextest) if env['CARGO_INCREMENTAL'] == '0'}
                    self.assertTrue({'romacs-vm', 'romacs-vm-gui'} <= nonincremental, nonincremental)
        _, calls = self.run_stage(selections[0], threads=8)
        normal = [cmd for cmd, env in calls if cmd[1] == 'nextest' and env['CARGO_INCREMENTAL'] == '1']
        self.assertEqual(workers(normal), [('romacs-vm', '8'), ('romacs-vm-gui', '1'), ('romacs-vm-test-build', '8')])

    def test_shared_nonincremental_target_for_the_gate_profile(self):
        stage, calls = self.run_stage(answer(files=[self.BINARY]), incremental='0')
        self.assertEqual(stage[0], 'ok')
        self.assertEqual({env['CARGO_TARGET_DIR'] for _, env in calls}, {'/lane/target'})
        self.assertEqual({env['CARGO_INCREMENTAL'] for _, env in calls}, {'0'})
        costs = [cmd for cmd, _ in calls if self.EXACT in cmd[-1] and '& not (' not in cmd[-1]]
        self.assertEqual(len(costs), 1)

    def test_a_change_reaching_no_cost_tests_keeps_its_normal_runs(self):
        stage, calls = self.run_stage(answer(packages=['romacs-face']))
        self.assertEqual((stage[0], stage[2]), ('ok', []))
        self.assertTrue(calls)
        for cmd, env in calls:
            self.assertEqual(env['CARGO_TARGET_DIR'], '/lane/target')
            self.assertNotIn(self.NAME, cmd[-1])

    def test_a_change_reaching_no_rust_test_runs_no_commands(self):
        stage, calls = self.run_stage(answer())
        self.assertEqual(stage, ('ok', 'no Rust test reached', []))
        self.assertEqual(calls, [])
        stage, calls = self.run_stage(answer(harnesses=['world', 'scaling']))
        self.assertEqual(stage, ('ok', 'no Rust test reached; live harnesses: scaling, world', []))
        self.assertEqual(calls, [])

    def test_failures_in_both_builds_are_reported(self):
        stage, _ = self.run_stage(answer(files=[self.BINARY]), failing=('0', '1'))
        self.assertEqual(stage[0], 'FAIL')
        joined = '\n'.join(stage[2])
        self.assertIn('romacs-vm::all quit_polls::one_poll', joined)
        self.assertIn(f'{self.BINARY} {self.NAME}', joined)

    def run_stage(self, selection, failing=(), incremental="1", threads=1, names=()):
        calls = []

        def run(cmd, *, env, stdout, **kwargs):
            calls.append((cmd, env))
            build = env['CARGO_INCREMENTAL']
            failed = 'romacs-vm' in cmd and build in failing
            # Write through the descriptor like a child process.
            with os.fdopen(os.dup(stdout.fileno()), 'w', encoding='utf-8') as log:
                if failed:
                    test = f'{self.BINARY} {self.NAME}' if build == '0' else 'romacs-vm::all quit_polls::one_poll'
                    row = f'        FAIL [   0.1s] (1/2) {test}\n'
                    log.write('    Starting 2 tests across 1 binary\n' + row + '  stderr ───\n'
                              '     Summary [   0.1s] 2 tests run: 1 passed, 1 failed, 0 skipped\n' + row + 'error: test run failed\n')
                else:
                    log.write('    Starting 1 test across 1 binary\n     Summary [   0.1s] 1 test run: 1 passed, 0 skipped\n')
            return subprocess.CompletedProcess(cmd, 100 if failed else 0)

        with tempfile.TemporaryDirectory() as tmp, \
             patch.object(check, 'log_path', return_value=Path(tmp) / 'tests.log'), \
             patch.object(check.impact, 'metadata_of', return_value={'target_directory': '/lane/target'}), \
             patch.object(check.impact, 'select', return_value=selection), \
             patch.dict(os.environ, CARGO_TARGET_DIR='/lane/target', CARGO_INCREMENTAL=incremental), \
             patch.object(check.subprocess, 'run', side_effect=run):
            stage = check.run_tests(ROOT, names, threads)
        return stage, calls

    def test_rules_the_lint_stage_runs_are_not_run_again(self):
        def filters(selection, *names):
            _, calls = self.run_stage(selection, names=names)
            return {cmd[cmd.index('-p') + 1]: cmd[-1] for cmd, _ in calls if cmd[1] == 'nextest'}

        vm = 'crates/romacs-vm/src/gc.rs'
        for selection in (answer(packages=['romacs-vm']), answer(everything=True)):
            with self.subTest(everything=selection['everything']):
                found = filters(selection, vm)
                self.assertNotIn('romacs-vm-test-build', found)
                self.assertIn('romacs-vm', found)
        # The crate's own unit tests stay, and a change the stage passes over keeps the rules.
        own = filters(answer(packages=['romacs-vm-test-build']), 'crates/romacs-vm-test-build/gnu.rs')['romacs-vm-test-build']
        self.assertTrue(own.startswith('(package(romacs-vm-test-build)) & not ('), own)
        for rule in check.impact.SOURCE_RULES:
            self.assertIn(rule, own)
        self.assertIn('quit_polls', filters(answer(packages=['romacs-vm-gui']), 'crates/romacs-vm-gui/src/main.rs')['romacs-vm-test-build'])

    def test_a_change_reaching_everything_runs_structural_and_nonincremental_tests(self):
        (status, summary, _), calls = self.run_stage(answer(everything=True))
        self.assertEqual(status, 'SKIP')
        self.assertIn('structural rules and non-incremental tests hold', summary)
        runs = [(cmd, env['CARGO_INCREMENTAL']) for cmd, env in calls if cmd[1] == 'nextest']
        filters = ' '.join(cmd[-1] for cmd, incremental in runs if incremental == '1')
        for rule in ('quit_polls', 'reentry_sites', 'no_remote_references'):
            self.assertIn(rule, filters)
        self.assertNotIn('package(', filters)
        costs = {cmd[cmd.index('-p') + 1]: cmd[-1] for cmd, incremental in runs if incremental == '0'}
        self.assertEqual(set(costs), {'romacs-vm', 'romacs-vm-gui'})
        self.assertIn(self.EXACT, costs['romacs-vm'])
        for shard in range(4):
            self.assertIn(f'scaling::batch_probes_scale_within_their_budgets_{shard})', costs['romacs-vm-gui'])

    def test_the_rest_is_incomplete_and_names_the_command_that_runs_it(self):
        # romacs#385: never a pass, never "none needed"; exit 2 and the full suite command.
        stage, _ = self.run_stage(answer(everything=True), incremental='0')
        lines, code = check.report([('tests', *stage)])
        self.assertEqual(code, 2)
        self.assertIn('tests: SKIP the change reaches everything (Cargo.lock)', lines[0])
        self.assertNotIn('none needed', '\n'.join(lines))
        self.assertEqual(lines[1:], ['  fix: run `tools/test full` on a clean commit for the whole suite',
                                     'dev-check: INCOMPLETE (tests)'])

    def test_a_failure_in_either_run_prevents_delegation(self):
        for failing in ('1', '0'):
            with self.subTest(incremental=failing):
                stage, _ = self.run_stage(answer(everything=True), failing=(failing,))
                lines, code = check.report([('tests', *stage)])
                self.assertEqual((lines[-1], code), ('dev-check: FAIL (tests)', 1))
                self.assertNotIn('tools/test full', '\n'.join(lines))


class Main(GitTree):
    def test_source_rules_and_affected_suites(self):
        names = ['crates/romacs-vm/src/worker_jobs.rs', 'tools/install-desktop']
        self.commit('base', {names[1]: 'old'})
        self.git('branch', '-m', 'origin/beta')
        for name in names:
            self.write(name, 'dirty')
        stages = dict.fromkeys(('git_tests', 'functions', 'epoch', 'lint', 'macos'), lambda *_: ('ok', '', []))
        for argv, threads, rule, suite, code in (([], 8, 'ok', 'ok', 0), (['--threads', '1'], 1, 'ok', 'FAIL', 1),
                                                 (['--threads', '3'], 3, 'ok', 'SKIP', 2), ([], 8, 'FAIL', 'ok', 1),
                                                 (['--no-tests'], 8, 'FAIL', 'ok', 1)):
            with self.subTest(argv=argv, rule=rule), patch.object(check, 'ROOT', self.repo), patch.multiple(check, **stages), \
                 patch.object(check.tool_env, 'prepare_shell'), patch('sys.stdout', new_callable=io.StringIO) as out, \
                 patch.object(check, 'source_rules', return_value=(rule, '', [])) as rules, \
                 patch.object(check, 'python_stage', return_value=(suite, '', [])) as python, \
                 patch.object(check, 'tests', return_value=('ok', '', [])) as tests:
                self.assertEqual(check.main(['--trunk', 'beta', *argv]), code)
                rules.assert_called_once_with(self.repo, names, 'origin/beta', threads)
                self.assertIn('uncommitted path(s) are not in the forecast', out.getvalue())
                if '--no-tests' in argv:
                    tests.assert_not_called()
                    python.assert_not_called()
                    stages_run = [line.partition(':')[0] for line in out.getvalue().splitlines() if not line.startswith(' ')]
                    expected = 'forecast generated agents git-tests functions epoch lint source-rules loaddefs macos dev-check'
                    self.assertCountEqual(stages_run, expected.split())
                else:
                    python.assert_called_once_with(self.repo, ['tools/tests/test_install_desktop.py'])
                    tests.assert_called_once_with(self.repo, names, threads, 'origin/beta')


if __name__ == '__main__':
    unittest.main()

