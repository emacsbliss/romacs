"""The pinned tools of the caller's shell and the private tools/test environment."""
import os
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
RUNNER = runpy.run_path(str(ROOT / 'tools/test'))
tool_env = RUNNER['tool_env']
DISPLAY = ('weston', 'Xvfb', 'xauth', 'xdpyinfo', 'labwc', 'wtype')


class ToolEnvironment(unittest.TestCase):
    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory())).resolve()
        self.repo = self.root / 'repo'
        (self.repo / 'tools').mkdir(parents=True)
        (self.repo / 'tools/fetch-test-fixtures').touch()
        self.programs('path', 'cargo', 'rustc', 'cargo-nextest', 'sccache', *DISPLAY)

    def programs(self, directory, *names):
        place = self.root / directory
        place.mkdir(parents=True, exist_ok=True)
        if 'cargo' in names and 'rustc' in names:
            names = (*names, 'cargo-clippy')
        for name in names:
            # Cargo's own search for a subcommand is judged with a real cargo below.
            text = 'exec cargo-nextest' if name == 'cargo' else f'echo {directory}'
            (place / name).write_text(f'#!/bin/sh\n{text}\n')
            (place / name).chmod(0o755)
        return str(place)

    def flake(self, *names):
        """A profile of the flake's with NAMES and the fonts, which the fixture's agent-env names."""
        tools = self.programs('profile/bin', *names)
        fonts = self.root / 'profile/etc/fonts/fonts.conf'
        fonts.parent.mkdir(parents=True)
        fonts.touch()
        self.agent_env(f'[ "$1" = --wait ] && echo {tools}')
        return tools, str(fonts)

    def agent_env(self, body):
        script = self.repo / 'tools/agent-env'
        script.write_text(f'#!/bin/sh\n{body}\n')
        script.chmod(0o755)

    def pins(self, **settings):
        config = self.root / '.config/environment.d/40-romacs-pins.conf'
        config.parent.mkdir(parents=True, exist_ok=True)
        config.write_text(''.join(f'{name}={value}\n' for name, value in settings.items()))

    def job(self, **settings):
        shell = {'HOME': str(self.root), 'PATH': f'{self.root}/path:{os.defpath}', **settings}
        prepared = RUNNER['prepared']
        with mock.patch.dict(os.environ, shell, clear=True), \
             mock.patch.dict(prepared.__globals__, ROOT=self.repo, HOME=self.root, LINUX=True):
            tool_env.prepare_shell(self.repo)
            scratch = Path(self.enterContext(tempfile.TemporaryDirectory(dir=self.root)))
            job = prepared(scratch, False)
            nextest = [subprocess.check_output(['cargo', 'nextest'], cwd=self.repo, env=env, text=True).strip()
                       for env in (os.environ, job)]
            return dict(job, nextest=nextest, shell_path=os.environ['PATH'])

    def test_help_and_usage_errors_build_no_tools(self):
        for args, code in ((['--help'], 0), (['only'], 2), (['--mem', '0', 'full'], 2)):
            with self.subTest(args=args), mock.patch.object(sys, 'argv', ['test', *args]), \
                 mock.patch('sys.stdout'), mock.patch('sys.stderr'), \
                 mock.patch.object(tool_env, 'prepare_shell', side_effect=AssertionError('asked for tools')):
                with self.assertRaises(SystemExit) as stopped:
                    RUNNER['main']()
                self.assertEqual(stopped.exception.code, code)

    def test_cost_tests_never_inherit_incremental_codegen(self):
        self.assertEqual(self.job(CARGO_INCREMENTAL='1')['CARGO_INCREMENTAL'], '0')

    def test_runs_have_private_mail_and_no_editor_session(self):
        launch = ('ROMACS_RUNTIME_ROOT', 'ROMACS_LISP_DIR', 'ROMACS_SOURCE_DIRECTORY', 'ROMACS_USAGE_LOG',
                  'ROMACS_GUI_FONT', 'ROMACS_GUI_FONT_SIZE', 'DISPLAY', 'WAYLAND_DISPLAY', 'DBUS_SESSION_BUS_ADDRESS')
        job = self.job(MAIL='/caller/mail', **dict.fromkeys(launch, 'set'))
        self.assertFalse(job.keys() & set(launch))
        mailbox = Path(job['HOME']) / 'mail'
        self.assertEqual(job['MAIL'], str(mailbox))
        self.assertEqual(mailbox.read_bytes(), b'')

    def test_only_literal_host_pins_are_read_and_a_missing_override_fails(self):
        self.pins(ROMACS_TOOLCHAIN_BIN=self.root / 'path', ROMACS_TEST_LABWC='$HOME/labwc',
                  ROMACS_TEST_WTYPE='/bin/`touch was-executed`', ROMACS_GATE_CACHE='/other')
        with mock.patch.dict(os.environ, HOME=str(self.root), clear=True):
            self.assertEqual(tool_env.host_pins(), {'ROMACS_TOOLCHAIN_BIN': str(self.root / 'path')})
        with self.assertRaisesRegex(RuntimeError, 'missing: cargo'):
            self.job(ROMACS_TOOLCHAIN_BIN=str(self.root / 'absent'))

    def test_the_flakes_tools_reach_the_job_without_and_before_host_pins(self):
        tools, fonts = self.flake('cargo', 'rustc', 'cargo-nextest', 'sccache', *DISPLAY)
        expected = {'ROMACS_TOOLCHAIN_BIN': tools, 'ROMACS_NEXTEST_BIN': tools, 'ROMACS_DISPLAY_TOOLS': tools,
                    'ROMACS_SCCACHE': f'{tools}/sccache',
                    'ROMACS_TEST_LABWC': f'{tools}/labwc', 'ROMACS_TEST_WTYPE': f'{tools}/wtype',
                    'FONTCONFIG_FILE': fonts, 'nextest': ['profile/bin'] * 2}
        found = self.job()
        self.assertEqual({name: found[name] for name in expected}, expected)
        for program in ('cargo', 'rustc', 'weston', 'Xvfb'):
            self.assertEqual(shutil.which(program, path=found['PATH']), f'{tools}/{program}')
        self.pins(ROMACS_TOOLCHAIN_BIN='/pinned', ROMACS_GATE_FONTCONFIG='/pinned/fonts.conf')
        found = self.job()
        self.assertEqual({name: found[name] for name in expected}, expected)

    def test_the_callers_settings_win(self):
        tools, _ = self.flake('cargo', 'rustc', 'cargo-nextest', 'sccache', *DISPLAY)
        rust, nextest = (self.programs(name, 'cargo', 'rustc', 'cargo-nextest') for name in ('rust', 'nextest'))
        mine = self.programs('mine', 'labwc', 'sccache')
        for named, expected in (
                ({'ROMACS_TOOLCHAIN_BIN': rust}, {'ROMACS_TOOLCHAIN_BIN': rust, 'nextest': ['profile/bin'] * 2}),
                ({'ROMACS_NEXTEST_BIN': nextest}, {'ROMACS_TOOLCHAIN_BIN': tools, 'nextest': ['nextest'] * 2}),
                ({'ROMACS_TOOLCHAIN_BIN': rust, 'ROMACS_NEXTEST_BIN': nextest},
                 {'ROMACS_TOOLCHAIN_BIN': rust, 'nextest': ['nextest'] * 2}),
                ({'ROMACS_SCCACHE': f'{mine}/sccache', 'ROMACS_TEST_LABWC': f'{mine}/labwc'},
                 {'ROMACS_SCCACHE': f'{mine}/sccache', 'ROMACS_TEST_LABWC': f'{mine}/labwc', 'ROMACS_TEST_WTYPE': f'{tools}/wtype'}),
                ({'FONTCONFIG_FILE': '/mine/fonts'}, {'FONTCONFIG_FILE': '/mine/fonts'}),
                ({'ROMACS_GATE_FONTCONFIG': '/gate/fonts', 'FONTCONFIG_FILE': '/mine/fonts'}, {'FONTCONFIG_FILE': '/gate/fonts'})):
            with self.subTest(named=named):
                found = self.job(**named)
                self.assertEqual({name: found[name] for name in expected}, expected)

    @unittest.skipUnless(shutil.which('cargo'), 'no cargo here')
    def test_cargo_runs_the_chosen_nextest(self):
        # Beside the other's cargo, and before one that cargo install put in a Cargo home.
        self.programs('.cargo/bin', 'cargo-nextest')
        self.programs('other-home/bin', 'cargo-nextest')
        settings = {}
        for name in ('one', 'two'):
            settings[name] = self.programs(name, 'rustc', 'cargo-clippy', 'cargo-nextest')
            Path(settings[name], 'cargo').symlink_to(Path(shutil.which('cargo')).resolve())
        # A store's program need not be called what cargo looks for.
        Path(settings['two'], 'cargo-nextest').rename(self.root / 'nextest-0.9')
        Path(settings['two'], 'cargo-nextest').symlink_to(self.root / 'nextest-0.9')
        for rust, nextest in (('one', 'two'), ('two', 'one'), ('one', 'one')):
            for home in ({}, {'CARGO_HOME': str(self.root / 'other-home')}):
                with self.subTest(rust=rust, nextest=nextest, home=home):
                    named = {'ROMACS_TOOLCHAIN_BIN': settings[rust], 'ROMACS_NEXTEST_BIN': settings[nextest], **home}
                    found = self.job(**named)
                    self.assertEqual((found['ROMACS_TOOLCHAIN_BIN'], found['nextest']), (settings[rust], [nextest] * 2))

    def test_a_setting_that_repeats_the_hosts_pin_is_no_choice(self):
        # systemd exports the host's file to every session.
        tools, fonts = self.flake('cargo', 'rustc', 'cargo-nextest', 'sccache', *DISPLAY)
        host = self.programs('pinned', 'cargo', 'rustc', 'cargo-nextest', 'sccache', *DISPLAY)
        pins = {'ROMACS_TOOLCHAIN_BIN': host, 'ROMACS_NEXTEST_BIN': host, 'ROMACS_DISPLAY_TOOLS': host,
                'ROMACS_TEST_LABWC': f'{host}/labwc', 'ROMACS_TEST_WTYPE': f'{host}/wtype',
                'ROMACS_SCCACHE': f'{host}/sccache', 'ROMACS_GATE_FONTCONFIG': '/pinned/fonts'}
        self.pins(**pins)
        found = self.job(**pins)
        plain = self.job()
        for name in (pins.keys() - {'ROMACS_GATE_FONTCONFIG'}) | {'FONTCONFIG_FILE', 'nextest'}:
            self.assertEqual(found.get(name), plain.get(name))
        self.assertEqual((found['ROMACS_TOOLCHAIN_BIN'], found['ROMACS_SCCACHE'], found['FONTCONFIG_FILE']),
                         (tools, f'{tools}/sccache', fonts))
        rust = self.programs('rust', 'cargo', 'rustc')
        found = self.job(**pins | {'ROMACS_TOOLCHAIN_BIN': rust, 'ROMACS_GATE_FONTCONFIG': '/mine/fonts'})
        self.assertEqual((found['ROMACS_TOOLCHAIN_BIN'], found['nextest'], found['FONTCONFIG_FILE']),
                         (rust, ['profile/bin'] * 2, '/mine/fonts'))
        self.assertEqual(self.job(**pins, FONTCONFIG_FILE='/mine/fonts')['FONTCONFIG_FILE'], '/mine/fonts')
        self.agent_env('exit 1')
        found = self.job(**pins)
        self.assertEqual((found['ROMACS_TOOLCHAIN_BIN'], found['ROMACS_SCCACHE'], found['FONTCONFIG_FILE']),
                         (host, f'{host}/sccache', '/pinned/fonts'))

    def test_what_the_flake_lacks_comes_from_host_pins_then_path(self):
        on_path = str(self.root / 'path')
        rust = self.programs('rust', 'cargo', 'rustc')
        host = self.programs('pinned', 'labwc')
        self.pins(ROMACS_TOOLCHAIN_BIN=rust, ROMACS_TEST_LABWC=f'{host}/labwc', ROMACS_GATE_FONTCONFIG='/pinned/fonts')
        expected = {'ROMACS_TOOLCHAIN_BIN': rust, 'ROMACS_NEXTEST_BIN': on_path,
                    'ROMACS_TEST_LABWC': f'{host}/labwc', 'FONTCONFIG_FILE': '/pinned/fonts'}
        for body in (None, 'exit 1', 'true', f'echo {self.root}/absent/bin'):
            with self.subTest(agent_env=body):
                if body:
                    self.agent_env(body)
                found = self.job()
                self.assertEqual({name: found[name] for name in expected}, expected)
        # macOS's profile has no display tools, and a cargo that cannot run is none.
        tools, _ = self.flake('cargo', 'rustc', 'cargo-nextest', 'sccache')
        Path(tools, 'cargo').chmod(0o644)
        found = self.job()
        self.assertEqual((found['ROMACS_TOOLCHAIN_BIN'], found['nextest'], found['ROMACS_TEST_LABWC'], found['ROMACS_TEST_WTYPE']),
                         (rust, ['profile/bin'] * 2, f'{host}/labwc', f'{on_path}/wtype'))

    def test_half_a_group_in_the_flake_hides_no_whole_one_on_path(self):
        on_path = str(self.root / 'path')
        # A cargo without its rustc, then a weston without its Xvfb.
        for missing, setting in (('rustc', 'ROMACS_TOOLCHAIN_BIN'), ('Xvfb', 'ROMACS_DISPLAY_TOOLS')):
            with self.subTest(missing=missing):
                shutil.rmtree(self.root / 'profile', ignore_errors=True)
                tools, _ = self.flake(*({'cargo', 'rustc', 'cargo-clippy', 'cargo-nextest', 'sccache', *DISPLAY} - {missing}))
                rust, display = (tools, on_path) if missing == 'Xvfb' else (on_path, tools)
                # .envrc puts the profile on PATH, by a link of its own.
                (self.root / 'link').unlink(missing_ok=True)
                (self.root / 'link').symlink_to(self.root / 'profile')
                for before in ('', f'{tools}:', f'{self.root}/link/bin/:{tools}:'):
                    with self.subTest(before=before):
                        found = self.job(PATH=f'{before}{on_path}:{os.defpath}')
                        for name in ('cargo', 'rustc', 'cargo-clippy', 'weston', 'Xvfb'):
                            # romacs-infra uses the explicit display pin, even with other tools on PATH.
                            graphical = name in ('weston', 'Xvfb')
                            path = found['ROMACS_DISPLAY_TOOLS' if graphical else 'PATH']
                            for search in ((found['shell_path'], path) if name != 'cargo-clippy' else (path,)):
                                chosen = Path(shutil.which(name, path=search)).resolve()
                                self.assertEqual(chosen, Path(display if graphical else rust) / name)
                        self.assertEqual((found[setting], found['nextest']), (on_path, ['profile/bin'] * 2))

    def test_split_toolchain_on_path_never_overwrites_cargo_with_clippy_dir(self):
        bare = self.programs('bare', 'cargo', 'rustc', 'cargo-nextest', 'sccache', *DISPLAY)
        (Path(bare) / 'cargo-clippy').unlink()
        clippy_only = self.programs('clippy-only', 'cargo-clippy')
        with self.assertRaisesRegex(RuntimeError, 'missing: cargo-clippy'):
            self.job(PATH=f'{bare}:{clippy_only}:{os.defpath}')

    def test_an_agent_env_that_does_not_answer_is_stopped(self):
        tools = self.programs('profile/bin', 'cargo')
        self.agent_env(f'sleep 15 & wait; touch {self.root}/survived; echo {tools}')
        with mock.patch.object(tool_env, 'AGENT_ENV_SECONDS', 0.5, create=True), \
             mock.patch('sys.stderr') as stderr:
            self.assertIsNone(tool_env.agent_tools(self.repo))
        self.assertIn('tools/agent-env', ''.join(call.args[0] for call in stderr.write.call_args_list))
        self.assertFalse((self.root / 'survived').exists())


if __name__ == '__main__':
    unittest.main()
