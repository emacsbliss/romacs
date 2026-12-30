#!/usr/bin/env python3
"""The functions Romacs's ERT files replace, and a ratchet on the private ones.

A test that replaces a function of lisp/ no longer runs it, and one that
replaces a private function (`--' in its name) also breaks when its module
is reorganized. A replacement (`replacements') puts another definition in the
function cell of a symbol the code names: `cl-letf' and `cl-letf*' of a
`symbol-function' place with a value, `setf' and `add-function' of that place,
`fset', `defalias' and `advice-add'. Strings and quoted data are not code, a
macro's backquoted template is. One whose symbol is computed is `dynamic': the
census counts it, and no check judges it.

A symbol belongs to the file of lisp/ that defines it (`owners', from
tools/lib/ert_index.py), as a function rather than a structure or variable, so a primitive or a test's own function belongs to
none. What a change adds since its merge-base with ROMACS_BASE (default beta)
is counted by symbol over the ERT files it touches: a test that moves adds
nothing. No record is kept in the tree.

  test_stubs         a new replacement of a private function of lisp/: a
                     warning, which fails no check
  strict_test_stubs  a new replacement of any function of lisp/ in a file of
                     STRICT_PATHS (or --strict-paths): it fails

A deliberate one is declared in the comment lines directly above its line:
`;; SMELL(test-stub): reason'.

usage: test_stub_ratchet.py check [--base REV] [--root ROOT] [--strict-paths PATH ...]
       test_stub_ratchet.py census [--root ROOT] [--owner PATH] [--private] [--json]
"""
import argparse
import json
import os
import re
import sys
from collections import Counter
from pathlib import Path
from typing import NamedTuple

sys.path.insert(0, str(Path(__file__).resolve().parent))
import ert_index  # noqa: E402
import git_changes  # noqa: E402
import lisp_functions  # noqa: E402
import lisp_layout  # noqa: E402

TESTS = 'test/romacs/lisp'
# The ERT files and directories, from the root, whose workflow no longer replaces functions of lisp/.
STRICT_PATHS: tuple[str, ...] = ()
WARNING, STRICT = 'test_stubs', 'strict_test_stubs'
MARK = re.compile(r'\bSMELL\(test-stub\):[ \t]*\S')
DECLARE = 'declare it with `;; SMELL(test-stub): reason` in the comment lines directly above it'
NAMING = frozenset(('fset', 'defalias', 'advice-add'))  # Their first argument is the symbol itself.
style = lisp_functions.style
# The definitions of a function itself. A method, structure or variable of the name is no owner before one.
FUNCTIONS = (style.DEFINERS - {'cl-defmethod'}) | {'defalias'}


class Stub(NamedTuple):
    """One replacement: its place, the top-level form around it, the form that makes it,
    the symbol replaced (None when computed) and whether it is declared."""
    path: str
    line: int
    within: str
    how: str
    target: str | None
    declared: bool


# Reading a test file.

def symbol(node):
    """The symbol NODE quotes, as 'NAME, #'NAME or their long forms, or None."""
    if node.kind == 'atom' and node.prefix in ("'", "#'"):
        return node.text
    if not node.prefix and style.head(node) in ('quote', 'function') and len(node.kids) == 2:
        inner = node.kids[1]
        return inner.text if inner.kind == 'atom' and not inner.prefix else None
    return None


def cells(places):
    """(PLACE, its symbol) of the `symbol-function' places among PLACES."""
    return [(place, symbol(place.kids[1])) for place in places
            if style.head(place) == 'symbol-function' and len(place.kids) == 2]


def replaced(form):
    """[(node, symbol or None)] of the function cells FORM, a list, replaces itself."""
    how, args = ert_index.call_head(form), form.kids[1:]
    if how in ('cl-letf', 'cl-letf*') and args:
        # A place alone only has its value put back at the end.
        return cells(binding.kids[0] for binding in args[0].kids if len(binding.kids) > 1)
    if how == 'setf':
        return cells(args[::2])
    if how == 'add-function':
        return cells(args[1:2])
    return [(form, symbol(args[0]))] if how in NAMING and len(args) > 1 else []


def data(node):
    """Whether NODE is quoted, and so not run where it stands."""
    return "'" in node.prefix.replace("#'", '').rpartition(',')[2] or ert_index.call_head(node) == 'quote'


def forms(node):
    """The lists of code in NODE, itself included, in their order in the text."""
    pending = [node]
    while pending:
        node = pending.pop()
        if node.kind == 'list' and not data(node):
            yield node
            pending.extend(reversed(node.kids))


def named(top):
    """What a reader calls the top-level form TOP: the name it defines, else its head."""
    if len(top.kids) > 1 and top.kids[1].kind == 'atom':
        return top.kids[1].text
    return style.head(top) or '?'


def replacements(path, text):
    """The Stubs of the Lisp TEXT at PATH; ReadError when it does not read."""
    line_of, lines = style.line_index(text), text.split('\n')
    return [Stub(path, line, named(top), style.head(form), target,
                 style.declared(lines, line, MARK))
            for top in style.read(text) for form in forms(top) for node, target in replaced(form)
            for line in [line_of(node.start)]]


def read_all(sources):
    """(the Stubs of SOURCES, (path, text) pairs; [PATH: why it does not read])."""
    found, errors = [], []
    for path, text in sorted(sources):
        try:
            found += replacements(path, text)
        except style.ReadError as error:
            errors.append(f'{path}: {error}')
    return found, errors


# Who owns a symbol, and what a change adds.

def private(name):
    return '--' in name


def functions(text):
    """The symbols the Lisp TEXT defines as functions."""
    found = (ert_index.definition(how, form.kids) for top in style.read(text) for form in forms(top)
             if (how := ert_index.call_head(form)) in FUNCTIONS)
    return {name.removeprefix("#'") for name in found if name}


def owners(root, names):
    """{symbol of NAMES: the file of lisp/, from ROOT, that defines it}, generated files aside. Of
    several files the first that defines it as a function has it, else the first."""
    generated, places = lisp_layout.generated_files(root), {}
    for path, info in ert_index.index_root(root / 'lisp', include_symbols=False).items():
        if (place := path.relative_to(root).as_posix()) not in generated:
            for name in names & {each.removeprefix("#'") for each in info.definitions}:
                places.setdefault(name, []).append(place)
    defined = {place: functions(lisp_functions.read_file(root / place))
               for place in {place for files in places.values() if len(files) > 1 for place in files}}
    return {name: min(files, key=lambda place: (name not in defined.get(place, ()), place))
            for name, files in places.items()}


def under(path, places):
    """Whether PATH is one of PLACES, files or directories, or in one."""
    return any(Path(path).is_relative_to(place) for place in places)


def added(base, tree):
    """{symbol: (how many more undeclared Stubs of it TREE has than BASE, those in the files that gained one)}."""
    def counts(stubs, key):
        return Counter(key(stub) for stub in stubs if stub.target and not stub.declared)

    def place(stub):
        return stub.path, stub.target

    more = counts(tree, lambda stub: stub.target) - counts(base, lambda stub: stub.target)
    gained = counts(tree, place) - counts(base, place)
    return {name: (n, [stub for stub in tree if not stub.declared and stub.target == name and place(stub) in gained])
            for name, n in sorted(more.items())}


def findings(kind, new, owner):
    """A line of KIND for each symbol of NEW, `added''s, with its OWNER."""
    return [f'{kind}: {", ".join(f"{stub.path}:{stub.line}" for stub in stubs)}: {n} new replacement'
            f'{"s" if n > 1 else ""} of {name} ({owner[name]}); '
            f'fix: test through what the module offers, or {DECLARE}'
            for name, (n, stubs) in new.items()]


def judged(base, tree, owned, strict=STRICT_PATHS):
    """The findings for the Stubs TREE adds to BASE, both of the ERT files a change touches. The STRICT
    files are counted by themselves, so a replacement moved into one is new there. OWNED gives the
    owners of a set of symbols."""
    blocked = added([s for s in base if under(s.path, strict)], [s for s in tree if under(s.path, strict)])
    warned = {name: gain for name, gain in added(base, tree).items() if private(name) and name not in blocked}
    names = {*blocked, *warned}
    owner = owned(names) if names else {}
    return [finding for kind, new in ((STRICT, blocked), (WARNING, warned))
            for finding in findings(kind, {name: gain for name, gain in new.items() if name in owner}, owner)]


# The working tree and its merge-base.

def is_test(path):
    return path.startswith(f'{TESTS}/') and path.endswith('.el')


def held_to_base(root, commit, strict=STRICT_PATHS):
    """The findings for the working tree at ROOT since COMMIT, its merge-base."""
    root = Path(root).resolve()
    changed = {path for path in git_changes.changed(root, commit) if is_test(path)}
    if not changed:
        return []
    now = [(path, lisp_functions.read_file(root / path)) for path in changed if (root / path).is_file()]
    tree, errors = read_all(now)
    base, _ = read_all(lisp_functions.blobs(root, commit, TESTS, changed.__contains__))
    unread = [f'{STRICT if under(error.split(":", 1)[0], strict) else WARNING}: {error}; fix: balance the file'
              for error in errors]
    return unread + judged(base, tree, lambda names: owners(root, names), strict)


# The census.

def census(root):
    """([(Stub, its owner or None)] of every ERT file at ROOT, [what did not read])."""
    root = Path(root).resolve()
    sources = [(path.relative_to(root).as_posix(), lisp_functions.read_file(path))
               for path in (root / TESTS).rglob('*.el') if path.is_file()]
    stubs, errors = read_all(sources)
    owner = owners(root, {stub.target for stub in stubs if stub.target})
    return [(stub, owner.get(stub.target)) for stub in stubs], errors


def document(rows):
    """The census of ROWS, (Stub, owner) pairs, as JSON keeps it."""
    def ranked(names):
        return dict(sorted(Counter(names).items(), key=lambda item: (-item[1], item[0])))

    owned = [(stub, owner) for stub, owner in rows if owner]
    return {'total': len(rows), 'dynamic': sum(stub.target is None for stub, _ in rows), 'owned': len(owned),
            'owned_private': sum(private(stub.target) for stub, _ in owned),
            'declared': sum(stub.declared for stub, _ in rows),
            'how': ranked(stub.how for stub, _ in rows),
            'owners': ranked(owner for _, owner in owned),
            'targets': ranked(f'{stub.target} ({owner})' for stub, owner in owned),
            'fixtures': ranked(f'{stub.path} {stub.within}' for stub, _ in owned),
            'stubs': [{**stub._asdict(), 'owner': owner} for stub, owner in rows]}


def table(told, top=20):
    """The census TOLD, a document, in lines: its totals and the TOP of each count."""
    lines = [f'{told["total"]} replacements ({told["dynamic"]} dynamic, {told["declared"]} declared), '
             f'{told["owned"]} of functions of lisp/, {told["owned_private"]} of them private']
    for title in ('how', 'owners', 'targets', 'fixtures'):
        lines += ['', f'{title} ({len(told[title])}):', *(f'{n:>6} {name}' for name, n in [*told[title].items()][:top])]
    return '\n'.join(lines)


def arguments():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('command', choices=['check', 'census'])
    parser.add_argument('--root', default='.')
    parser.add_argument('--base', default=os.environ.get('ROMACS_BASE') or 'beta',
                        help='check: the trunk whose merge-base the tree is held to')
    parser.add_argument('--strict-paths', nargs='+', default=[], metavar='PATH',
                        help='check: ERT files or directories, from the root, held as those of STRICT_PATHS')
    parser.add_argument('--owner', help='census: only functions of this file or directory')
    parser.add_argument('--private', action='store_true', help='census: only private functions of lisp/')
    parser.add_argument('--json', action='store_true', help='census: every replacement and count, as JSON')
    return parser.parse_args()


def main():
    args = arguments()
    if args.command == 'check':
        commit = git_changes.merge_base(args.root, args.base)
        found = held_to_base(args.root, commit, (*STRICT_PATHS, *args.strict_paths))
        for finding in found:
            print(f'test_stub_ratchet: {finding}', file=sys.stderr)
        return int(any(finding.startswith(f'{STRICT}:') for finding in found))
    rows, errors = census(args.root)
    kept = [(stub, owner) for stub, owner in rows
            if (not args.owner or owner and under(owner, [args.owner]))
            and (not args.private or owner and private(stub.target))]
    told = document(kept)
    print(json.dumps(told, indent=1) if args.json else table(told))
    for error in errors:
        print(f'test_stub_ratchet: {error}', file=sys.stderr)
    return int(bool(errors))


if __name__ == '__main__':
    sys.exit(main())
