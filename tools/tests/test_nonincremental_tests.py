"""Each listed cost test must still exist in its named binary."""
from pathlib import Path
import sys
import unittest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / 'tools/lib'))
import impact  # noqa: E402
import rust_functions as rust  # noqa: E402
import test_modules  # noqa: E402
import unsafe_census  # noqa: E402


def declarations(path, module):
    code, _, _ = unsafe_census.lex(path.read_text())
    blocks = rust.containers(code)
    return {rust.qualified(fn[2], fn.start(), blocks, module) for fn in rust.FN.finditer(code)
            if '#[test]' in code[rust.head(code, fn.start()):fn.start()]}


def library_source(crate, scope):
    """The source file containing SCOPE, which may end in an inline module."""
    source = crate / 'src'
    # prim.rs mounts the generated prims module at src/prims/mod.rs.
    parts = scope.removeprefix('prim::') if scope.startswith('prim::prims::') else scope
    path = source.joinpath(*parts.split('::'))
    while path != source:
        for file in (path.with_suffix('.rs'), path / 'mod.rs'):
            if file.is_file():
                module = rust.module_path(file.relative_to(ROOT))
                if module and module[0] == 'prims':
                    module.insert(0, 'prim')
                return file, tuple(module)
        path = path.parent
    return source / 'lib.rs', ()


def sources(package, entries):
    crate = ROOT / 'crates' / package
    folded, apart = test_modules.package(ROOT, package)
    manifest = test_modules.manifest(ROOT, package)
    default = {test['name'] for test in manifest['test'] if not test.get('required-features')}
    for binary, name in entries:
        owner, _, target = binary.partition('::')
        if owner != package or (target and target not in default):
            continue
        if not target:
            yield binary, *library_source(crate, name.rpartition('::')[0])
        elif target in apart:
            yield binary, crate / 'tests' / f'{target}.rs', ()
        elif folded.get(module := name.partition('::')[0]) == target:
            yield binary, crate / 'tests' / f'{module}.rs', (module,)


class CostTests(unittest.TestCase):
    def test_exact_names_resolve_in_the_library_folded_and_standalone_targets(self):
        listed = impact.nonincremental_tests(ROOT)
        packages = {binary.split('::')[0] for binary, _ in listed}
        files = {entry for package in packages for entry in sources(package, listed)}
        existing = {(binary, name) for binary, file, module in files for name in declarations(file, module)}
        self.assertFalse(set(listed) - existing, impact.NONINCREMENTAL_TESTS)
