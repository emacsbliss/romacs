"""Resource bounds and the one crate excluded from a full run."""
from pathlib import Path
import re
import sys
import tomllib
import unittest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/lib'))
import impact  # noqa: E402

CONFIG = tomllib.loads((ROOT / '.config/nextest.toml').read_text())
PROFILE = CONFIG['profile']['default']
RULES = PROFILE['overrides']
GUI = ROOT / 'crates/romacs-vm-gui/tests'
GRAPHICS, = (rule['filter'] for rule in RULES if rule.get('test-group') == 'graphics')
PAIR = re.compile(r'\(binary_id\((?:/([^/]+)/|=([^)]+))\) & test\(/([^/]+)/\)\)')


def headless(binary, name):
    """Match the binary and test pairs exempted from the graphics group."""
    return any((re.search(pattern, binary) if pattern else exact == binary) and re.search(test, name)
               for pattern, exact, test in PAIR.findall(GRAPHICS))


def resources(name):
    """First matching override per setting, for rules based on the test name alone."""
    found = {}
    for rule in RULES:
        pattern = re.fullmatch(r'test\(/(.+)/\)', rule['filter'])
        if pattern and re.search(pattern[1], name):
            found = rule | found
    return found


class Nextest(unittest.TestCase):
    def test_graphics_and_browser_limits(self):
        self.assertEqual(PROFILE['test-threads'], 8)
        self.assertEqual(CONFIG['test-groups'], {'graphics': {'max-threads': 4}, 'browser': {'max-threads': 2}})
        self.assertIn({'filter': 'binary_id(/^romacs-browser::helper$/)', 'test-group': 'browser'}, RULES)
        packages, exemptions = GRAPHICS.split(' & not (')
        display = {'romacs-display-protocol', 'romacs-display-runtime', 'romacs-face', 'romacs-font',
                   'romacs-gui-oracle', 'romacs-layout', 'romacs-layout-input', 'romacs-renderer-wgpu',
                   'romacs-test-fonts', 'romacs-vm-gui'}
        self.assertEqual(packages, f"package(/^({'|'.join(sorted(display))})$/)")
        self.assertEqual(PAIR.sub('pair', exemptions), 'binary_id(/^romacs-gui-oracle::oracle$/) | pair | pair | pair)')

    def test_only_audited_gui_modules_bypass_graphics(self):
        library = 'romacs-vm-gui'
        folded = 'romacs-vm-gui::all'
        audited = {
            library: ('measure', 'startup', 'command', 'fonts', 'native', 'terminal'),
            folded: ('lisp_tree_compiles', 'compiled_lisp_install', 'compiled_lisp_store', 'world_build',
                     'batch_command_line', 'module_ert', 'oob_defaults', 'perkey_verdicts', 'isolates_gnu',
                     'gnu_completion', 'compile_lisp_exit', 'compile_parent', 'compiled_lisp_no_world',
                     'installed_source_directory', 'late_special_eval', 'locale_startup', 'loadup_errors_shown'),
            'romacs-vm-gui::bin/romacs-vm-gui': ('timers',),
        }
        display = ('browser_service', 'responsive_input', 'native_frames', 'menus', 'display_smoke',
                   'world_build_display', 'scaling', 'frame_tests')
        for binary, allowed in audited.items():
            for module in (*audited[library], *audited[folded], 'timers', *display):
                with self.subTest(binary=binary, module=module):
                    self.assertEqual(headless(binary, module + '::probe'), module in allowed)

    def test_every_scaling_shard_has_its_time_threads_and_priority(self):
        tests = (GUI / 'scaling.rs').read_text()
        names = set(re.findall(r'fn (batch_probes_scale_within_their_budgets_\d+)\(', tests))
        self.assertEqual(len(names), 4)
        listed = impact.nonincremental_tests(ROOT)
        for name in names:
            case = f'scaling::{name}'
            with self.subTest(name=case):
                self.assertIn(('romacs-vm-gui::all', case), listed)
                self.assertTrue(headless('romacs-vm-gui::all', case))
                rule = resources(case)
                self.assertEqual(rule['slow-timeout']['period'], '3600s')
                self.assertEqual((rule['threads-required'], rule['priority']), (2, 50))

    def test_the_longest_tests_start_first(self):
        for module, name, threads, timeout in (
                ('lisp_tree_compiles', 'every_file_of_the_lisp_tree_compiles_but_the_known_failures', 4, '1800s'),
                ('compiled_lisp_install', 'an_installers_tree_compile_keys_by_the_world_its_first_compile_built', 4, '1800s'),
                ('module_ert', 'the_module_ert_runner_passes_its_suite', 1, '600s')):
            self.assertIn(f'fn {name}()', (GUI / f'{module}.rs').read_text())
            rule = resources(f'{module}::{name}')
            self.assertEqual(rule.get('priority'), 50)
            self.assertEqual((rule.get('threads-required', 1), rule['slow-timeout']['period']), (threads, timeout))

    def test_the_oracle_excluded_from_full_runs_is_independent(self):
        crates = {path.parent.name: tomllib.loads(path.read_text()) for path in (ROOT / 'crates').glob('*/Cargo.toml')}
        oracle = 'romacs-gui-oracle'
        self.assertIn(oracle, crates)
        for name, manifest in crates.items():
            tables = [manifest, *manifest.get('target', {}).values()]
            uses = {dep.get('package', key) if isinstance(dep, dict) else key
                    for table in tables for kind in ('dependencies', 'dev-dependencies', 'build-dependencies')
                    for key, dep in table.get(kind, {}).items()}
            self.assertFalse(uses & (crates.keys() if name == oracle else {oracle}), name)
