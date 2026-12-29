#!/usr/bin/env python3
"""What make quick adds to the edit loop: the Rust tests that read bootstrap
Lisp, the VM's source-only rules and the ERT suites of non-Lisp files."""
from pathlib import Path
import re
import runpy
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/lib'))
import impact  # noqa: E402
import test_modules  # noqa: E402

SUBR, FILES = 'lisp/elisp/subr.el', 'lisp/files/files.el'
VM_SOURCE = 'crates/romacs-vm/src/gc.rs'
STARTUP = 'lisp/session/startup.el'
STARTUP_UI = ('lisp/ui/faces.el', 'lisp/ui/frame.el', 'lisp/ui/romacs-frame.el')
RUNNER = runpy.run_path(str(ROOT / 'tools/test'))
SYNTAX = 'regexp::syntax::tests::standard_syntax_is_a_native_character_table'
BOOTSTRAP = ['bootstrap', 'bootstrap_descriptors', 'custom_bootstrap', 'ert_require_chain', 'gv_load_chain',
             'inline_load_chain', 'mapc_frontier', 'source_only_bootstrap_fixture', 'subrp_chain', 'symbol_with_pos',
             'thunk_bootstrap']


class BootstrapReaders(unittest.TestCase):
    def test_quick_keeps_the_load_chains_and_startup_beside_other_crates(self):
        for path in (SUBR, FILES, 'lisp/elisp/cl-lib.el', 'lisp/elisp/cl-macs.el', 'lisp/elisp/cl-seq.el',
                     'lisp/elisp/pcase.el', 'lisp/config/widget.el'):
            with self.subTest(path=path):
                rule = RUNNER['quick_filter']('rdeps(romacs-json)', [path, 'crates/romacs-json/src/lib.rs'])
                self.assertIn('rdeps(romacs-json)', rule)
                self.assertIn('startup::tests::', rule)
                for name in BOOTSTRAP:
                    self.assertIn(name, rule)
                self.assertEqual(SYNTAX in rule, path == SUBR)

    def test_startup_lisp_runs_the_startup_tests_alone(self):
        for path in (STARTUP, 'lisp/session/version.el', *STARTUP_UI):
            with self.subTest(path=path):
                rule = RUNNER['quick_filter']('', [path])
                self.assertIn('startup::tests::', rule)
                self.assertNotIn('bootstrap::', rule)
        self.assertFalse(RUNNER['quick_filter']('', ['lisp/editing/simple.el']))

    def test_the_bootstrap_lists_name_what_the_tree_holds(self):
        self.assertEqual(sorted(impact.BOOTSTRAP_TESTS), BOOTSTRAP)
        folded = test_modules.package(ROOT, 'romacs-vm')[0]
        self.assertEqual({folded.get(name) for name in impact.BOOTSTRAP_TESTS}, {'all'})
        for path in (*impact.BOOTSTRAP_LISP, STARTUP, *STARTUP_UI):
            self.assertTrue((ROOT / path).is_file(), path)
        self.assertLessEqual(impact.BOOTSTRAP_READERS.keys(), impact.BOOTSTRAP_LISP)
        package, module = 'romacs-vm-gui', 'startup::tests::'
        tests = ROOT / 'crates' / package / 'src' / (module.removesuffix('::').replace('::', '/') + '.rs')
        self.assertIn('#[test]', tests.read_text())

    def test_bootstrap_lisp_holds_each_library_the_chains_name(self):
        named = set()
        for name in BOOTSTRAP:
            source = (ROOT / f'crates/romacs-vm/tests/{name}.rs').read_text()
            for listed in re.findall(r'for (?:file|name|\([^)]*\)) in \[(.*?)\] \{', source, re.S):
                named |= set(re.findall(r'"/?([a-z-]+)(?:\.el)?"', listed))
            named |= set(re.findall(r'library\(&root, "([a-z-]+)\.el"\)', source))
        self.assertGreater(len(named), 15)
        held = {Path(path).stem for path in impact.BOOTSTRAP_LISP}
        self.assertEqual({name for name in named if any((ROOT / 'lisp').rglob(f'{name}.el'))} - held, set())

    def test_frontier_filters_name_existing_tests(self):
        for target, test in test_modules.FRONTIERS['romacs-vm'].items():
            source = ROOT / 'crates/romacs-vm/tests' / (target + '.rs')
            self.assertRegex(source.read_text(), rf'(?m)^#\[test\]\n(?://.*\n)*fn {test}\(\)')

    def test_each_reader_is_a_test_of_its_package(self):
        for path, readers in impact.BOOTSTRAP_READERS.items():
            self.assertTrue((ROOT / path).is_file(), path)
            for package, test in readers:
                with self.subTest(test=test):
                    module, name = test.split('::')[0], test.split('::')[-1]
                    home = ROOT / 'crates' / package / 'src'
                    files = [home / f'{module}.rs', *(home / module).rglob('*.rs')]
                    self.assertTrue(any(re.search(rf'#\[test\]\s+fn {name}\(', file.read_text())
                                        for file in files if file.is_file()))


class LispOfOtherSources(unittest.TestCase):
    def test_each_source_adds_its_suites_and_keeps_its_rust_tests(self):
        for source, suites in impact.SOURCE_ERT.items():
            with self.subTest(source=source):
                for path in (source, *suites):
                    self.assertTrue((ROOT / path).is_file(), path)
                self.assertEqual(impact.quick_ert([source, 'README.md']), set(suites))
                if source.endswith('.rs'):
                    packages, _, _ = RUNNER['reached']([source], True)
                    self.assertTrue({'romacs-vm', 'romacs-vm-test-build'} <= packages)

    def test_the_reviewed_sources_are_listed(self):
        for source, suite in (('crates/romacs-vm/src/prims/backquote.rs', 'backquote-native'),
                              ('crates/romacs-vm/src/expand.rs', 'backquote-native'),
                              ('crates/romacs-vm/src/prims/word_motion.rs', 'word-motion'),
                              ('doc/themes.org', 'romacs-theme-author'),
                              ('etc/manual.org', 'romacs-manual'),
                              ('etc/tutorial.org', 'romacs-tutorial')):
            self.assertIn(f'test/romacs/lisp/{suite}-tests.el', impact.quick_ert([source]))


class Deleted(unittest.TestCase):
    def setUp(self):
        home = tempfile.TemporaryDirectory()
        self.addCleanup(home.cleanup)
        self.root = Path(home.name)
        for path, text in {'lisp/a/user.el': "(require 'my-lib)", 'lisp/a/other.el': "(require 'my-lib-more)\n;; not-my-lib.el",
                           'lisp/a/lazy.el': '(autoload \'f "my-lib")', 'test/romacs/lisp/my-lib-tests.el': '(f)',
                           'tools/caller': "run('tools/my-tool')", 'tools/near': 'my-tool-2 a-my-tool',
                           'tools/lib/reader.py': 'import os, my_module', 'README.md': 'my-tool my-lib.el',
                           'crates/p/tests/live.rs': 'load("p-test.el") // #[path = "shared.rs"]',
                           'tools/tests/test_user.py': 'import test_shared', 'tools/lib/map.py': "('test_named',)",
                           'crates/p/tests/all/standalone.txt': 'lone: owns its process',
                           impact.NONINCREMENTAL_TESTS: 'p::all folded::costs # why\np::lone wakes # why\nother::all gone::costs # why'}.items():
            (self.root / path).parent.mkdir(parents=True, exist_ok=True)
            (self.root / path).write_text(text + '\n')
        subprocess.run(['git', 'init', '-q', self.root], check=True)

    def test_a_deleted_path_gives_way_to_what_uses_it(self):
        for gone, users in (('lisp/a/my-lib.el', {'lisp/a/user.el', 'lisp/a/lazy.el', 'test/romacs/lisp/my-lib-tests.el'}),
                            ('tools/my-tool', {'tools/caller'}), ('tools/lib/my_module.py', {'tools/lib/reader.py'}),
                            ('crates/p/tests/p-test.el', {'crates/p/tests/live.rs'}),
                            ('crates/p/tests/shared.rs', {'crates/p/tests/live.rs'}),
                            ('tools/tests/test_shared.py', {'tools/tests/test_user.py'}),
                            ('tools/tests/test_named.py', {'tools/lib/map.py'}),
                            ('crates/p/tests/folded.rs', {impact.NONINCREMENTAL_TESTS}),
                            ('crates/p/tests/lone.rs', {'crates/p/tests/all/standalone.txt', impact.NONINCREMENTAL_TESTS})):
            with self.subTest(gone=gone):
                self.assertEqual(impact.settle_deleted([gone], self.root), (users, {gone}, []))

    def test_a_deleted_path_nothing_uses_is_named(self):
        gone = ['crates/p/tests/gone.rs', 'test/packages/x/x-test-gone.el', 'tools/tests/test_gone.py', 'tools/unused']
        self.assertEqual(impact.settle_deleted([*gone, 'tools/near'], self.root), ({'tools/near'}, set(gone), gone))

    def test_deleted_sources_and_data_keep_their_place_in_the_map(self):
        gone = {'crates/p/src/a.rs', 'Cargo.lock', 'etc/x.txt', 'lisp/x.json', 'doc/x.md', 'crates/p/tests/support/s.rs'}
        self.assertEqual(impact.settle_deleted(gone, self.root), (gone, gone, []))


class SourceRules(unittest.TestCase):
    def test_vm_edits_and_rule_helpers_select_all_six_rules(self):
        for path in (VM_SOURCE, 'crates/romacs-vm-test-build/tests/support/vm_root.rs',
                     'crates/romacs-vm-test-build/tests/no_remote_references.rs'):
            with self.subTest(path=path):
                self.assertIn('romacs-vm-test-build', RUNNER['reached']([path], True)[0])
        self.assertNotIn('romacs-vm-test-build', RUNNER['reached'](['crates/romacs-vm-gui/src/startup.rs'], True)[0])

    def test_the_rules_are_structural_and_need_no_vm(self):
        self.assertTrue(set(impact.SOURCE_RULES) <= set(impact.STRUCTURAL) - set(impact.SLOW_RULES))
        for name in impact.SOURCE_RULES:
            package, target = name.split('::')
            self.assertEqual(package, 'romacs-vm-test-build')
            text = (ROOT / 'crates' / package / 'tests' / f'{target}.rs').read_text()
            self.assertNotRegex(text, r'(?m)^\s*use romacs_vm\b', name)

    def test_check_source_rules_command_runs_every_rule_without_romacs_vm(self):
        out = subprocess.check_output([sys.executable, '-B', str(ROOT / 'tools/check-source-rules'), '--list'],
                                      cwd=ROOT, text=True).strip()
        self.assertIn('-p romacs-vm-test-build', out)
        self.assertNotIn('romacs-vm ', out)
        for name in impact.SOURCE_RULES:
            self.assertIn(f'--test {name.partition("::")[2]}', out)


if __name__ == '__main__':
    unittest.main()
