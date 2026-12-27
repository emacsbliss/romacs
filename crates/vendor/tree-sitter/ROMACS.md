# tree-sitter 0.27.0, as Romacs carries it

This directory is the `tree-sitter` runtime crate exactly as crates.io
publishes version 0.27.0 (checksum `2038684e…`, from upstream's `lib/` at
6070dbfe), without the registry's `.cargo-ok` and `Cargo.lock`, plus the
patches listed below. The workspace's `[patch.crates-io]` points
`tree-sitter = "=0.27.0"` here; `exclude` keeps it out of the workspace,
and the unsafe census and smell counts leave `crates/vendor/` out.

## Why it exists

Romacs reparses after every key, and some of upstream's rules for reusing
the previous tree make a reparse redo far more than the edit needs. This
runtime is Romacs's own, tailored to that use (`AGENTS.md` here); each change
lands as its own commit, listed below with its reason and measurement.

## Patches

Each is its own commit in Romacs's history.

- `tree-sitter: Read a subtree's reference count atomically`
  (`src/atomic.h`, `src/subtree.c`, `src/parser.c`). Tree copies share
  subtrees and are how a tree is used on several threads (`ts_tree_copy`);
  Romacs's ahead parse drops its copies on the parse thread while the main
  thread edits its own. Retain and release were atomic, but the reads that
  decide a holder is the only one and may change a subtree in place
  (`ts_subtree_make_mut`, `ts_subtree_compress`, the parser's balancing) and
  the assertions were plain loads, and `ts_subtree_clone` copied the count
  with the node: C data races with a release on another thread. They are
  acquire loads now (`atomic_load_count`, a `mov` on x86) where the compiler
  has GCC's atomic builtins, as on every target Romacs builds; the Windows
  and TinyCC branches keep their plain loads, as their `atomic_load` does.
  A clone copies the node but its count. Instructions on 300 insert-and-delete reparses of
  GNU `search.c`: -0.106% (null pair +0.012%); query captures over it: +0.022%
  (null +0.017%). `tools/treesit-fuzz`: every check holds over 72 runs.
  Reported upstream separately.

- `perf(parser): enumerate viable missing terminals from the grammar row`
  (`src/parser.c`, `src/language.c`, `src/language.h`). Recovery scans
  the grammar's existing entries once to collect shifts whose destination
  can reduce the current lookahead. The parser still tries those candidates
  in ascending symbol order and scans scalar lookups for larger grammars
  and nonempty default actions. An edit in GNU's `xdisp.c` needed 40,154
  terminal lookups to try 277 candidates. The scratch row retains
  those same 277 attempts and carries no state across recoveries.

- `fix(parser): reuse a word token that can be no keyword` (`src/parser.c`).
  A node whose first leaf is the keyword-capture token (Python's
  `identifier`) was reused only when its recorded entry state, the state of
  the stack it was reduced on, equalled the current one. That state differs
  whenever the statements before it were grouped otherwise, as repetition
  balancing does, so every top-level statement after an edit was lexed
  again: 11% of a 279 KB Python file per key. Only a word the keyword lexer
  matches can lex differently in another state; any other lexes as the word
  token wherever the lex mode is the same, which the check already requires.
  Such nodes are now reused whatever their entry state. A typed character's
  reparse there re-lexes 570 bytes instead of 31 KB (6.7 to 1.4 ms); trees
  equal the published runtime's after every edit `tools/treesit-fuzz` makes.
- `perf(treesit): Switch query compilation and matching to Rust` moves
  compilation and matching into the VM's `treesit/query`
  module and removes the 4,880-line C query engine and its bindings.
  `src/query_adapter.c` copies grammar facts and hidden cursor state and
  returns both node byte offsets in one call until the tree moves to Rust.
  Progress polling is in the
  Rust walk, including walks that produce no matches. The prior C patch
  computed the progress offset only at callback time and saved 3% of a
  query's work.
  On the query-only C, Rust and Python corpus, cold compile took
  86–90% of the C engine's instructions and warm matching took 87–98%.
  Page-scroll evaluator instruction ratios against the C parent were
  0.9912 for C, 0.9896 for Rust and 1.0037 for Python over five Python
  pairs, with identical faces. The live Python fontification calls used
  0.03% fewer instructions. The focused Python replay used 0.10% more.
  The engine checks negated fields on wildcard roots, keeps every capture
  attached to a step and uses wide step indices. The differential records
  the three C defects in isolated probes. See VM2-TREESIT-QUERY.

- `build(treesit): Rebuild when api.h changes` (`binding_rust/build.rs`).
  Upstream watches `include/tree_sitter/api.h` only when it generates
  bindings, so an edit to the header the C sources include kept the old
  objects. The build script now always watches it.

### From upstream, after 0.27.0

The `lib/src` part of 14 commits, each with its upstream author and message,
which names the upstream commit. The two on repetitions need the change of
ours below them. Together they take the work of a typed letter down as
follows: million instructions of the reparse, the mean of 60 letters in the
text and at its lines' ends (16 at 4 MB), before and after, and the worst
letter's in brackets.

| | 50 KB | 1 MB | 4 MB |
|---|---|---|---|
| Bash | 7.5, 4.1 (9.5, 7.8) | 148, 75 (151, 151) | 594, 377 (594, 602) |
| Go | 3.1, 1.0 (7.4, 5.0) | 57, 16 (61, 59) | 228, 88 (228, 235) |
| Rust | 2.8, 1.2 (8.1, 6.6) | 38, 3.4 (44, 42) | 151, 10 (153, 158) |
| JavaScript | 2.0, 1.1 (12, 11) | 19, 0.5 (29, 11) | 73, 5.6 (83, 75) |
| Python | 3.1, 2.9 (36, 36) | 6.6, 3.2 (99, 78) | 24, 10 (230, 154) |
| C | 1.3, 0.9 (5.6, 5.3) | 7.3, 1.1 (13, 7.3) | 27, 2.2 (28, 27) |

A fresh parse takes 0.5% (C) to 2% (Rust, Python) more.

- `perf(lib): don't mark repetition reductions as fragile` (84cdfbcf) and
  `perf(lib): reuse rotated repetition nodes` (d3f46095): a reparse reuses
  whole stretches of a list instead of taking it apart item by item.
- `perf(lib): skip subtrees both trees share when finding changed ranges`
  (8da67ca1): the walk over both trees passes what they share in one step.
- `fix(lib): don't give a rotated node a reused leaf's parse state`
  (80e2aa24) repairs d3f46095.
- Reparses that differed from a fresh parse, each seen here on upstream's
  own example before its fix and equal after it: 26123e09 (lists whose items
  depend on the column), 6309a715 and d63dc4a6 (a comment after a reused
  node; in JavaScript, typing in `var a = b // c` moved the comment out of
  the declaration), 86aa6de5 (a node starting with a missing token),
  f68e192b (nodes made while a finished tree competes), 2ef426e1 (a token
  after an external scan that failed because of its column).
- 21dd10fc and 02eb1c2b, for grammars with `eof()` rules, which generators
  from 0.27.1 on make: no shipped grammar has one, but typing in one a user
  installed aborted the process.
- Changed ranges that left out a change: 0ee93ac8 (included ranges grow) and
  4d790343 (an error inside a rebuilt node).

Not taken: ac9e2f98, which orders repetitions that tie by their number of
items and so changes what a fresh parse keeps in 13 of 250 Bash scripts, both
ways; 0e2ff503, which changes fresh parses of texts with errors (Python's
`try:.w`) for a defect no shipped grammar showed; and b5c74b4d, which saves under 0.05 Mi a letter once 8da67ca1 is in. Nor
ac16d13a, which balances lists of over 65,535 items fully: that saves no
letter anything here, and a 16 MB JSON file then runs 3.5 s without looking
whether it should stop (38 ms today; Rust 130 ms against 28). 8a476cb8
corrects how often it looks in very long lists; without either, the longest
stretch is 41 ms.

- `fix(treesit): Begin a parse again where a reused repetition misleads it`
  (`src/parser.c`, `src/subtree.c`, `src/subtree.h`, `src/stack.c`,
  `src/tree.c`, `ParseState::again` in the API and the binding). Ours;
  84cdfbcf and d3f46095 above must not be taken without it.
  `ts_subtree_compress` regroups a finished repetition, and a reparse that
  reuses it can end otherwise than a fresh parse, in two ways. Two readings
  tie, and `ts_subtree_compare` decides by a grouping no fresh parse has. Or
  `ts_parser__breakdown_top_of_stack` leaves two parts of one repetition on
  the stack, a state no parse reaches. In long chains of edits in Bash, 127 of
  51,128 trees without errors were wrong with the changes from upstream alone,
  and none with this. In 21 grammars and two seeds each, no tree of a text
  without errors differs from a fresh parse where it did not before. What is
  left is in JavaScript, 16 of about 580,000, where 12,360 were wrong before.
  A parse that meets either begins again, once, and reuses nothing that
  touches a repetition, which is how every parse went before. For that a node
  says whether a repetition starts or ends it (`list_left`, `list_right`).
  The comparison itself is upstream's. A tree whose parse met such a tie says
  so (`has_list_tie`), and the next parse from it leaves the first try out.
  A letter that begins again costs what it did before and the first try:
  up to 6% more at 1 MB and 4 MB. Where a text is full of ties, their
  comparison itself costs more. Bash of plain lines with `a=$1 b=$2` and
  then an `if` in every 24 takes, for a letter and a fresh parse, 1% and 7%
  more at 50 KB, 9% and 16% at 200 KB, 16% and 29% at 1 MB, where that
  letter took 12 thousand million instructions before. In 40 real files a
  grammar, all below 60 KB, 173 of 42,840 letters took over 10% and a
  million instructions more, the worst 27.7 to 44.3 million in a C file (2 ms); the sum over all letters
  fell in each grammar. Giving the first try a limit made more letters begin
  again than it saved.
  The progress callback sees both tries as one parse, and
  `crates/romacs-vm/src/treesit/bound.rs` holds them to one limit.
  A cancelled parse must be reset before the parser is used again, as
  `Parser::parse_checked` in `crates/romacs-vm/src/treesit/native.rs` does.
  Resumed without `ts_parser_reset`, one cancelled at byte 0 of its second try
  leaks the old tree and does the first try over, in a grammar without an
  external scanner.
  **Known on text with errors**, where a reparse can differ from a fresh parse
  in any case: over 3,745 real files and 171,231 such states, 593 trees differ
  and 575 did before. 28 of those before are right now and 46 are new, from
  three edits: edit 24 of `HybridPdfView.kt` (Kotlin, t3code) and of musl's
  `strtol.c` (C), both right again after the next edit, and edit 17 of
  `ComposerPasteTest.kt` (Kotlin, t3code). That edit takes out one of two
  errors; the other, a stray word before a call, stays for the 44 states left,
  and so does the difference: the reparse still reads the class around it as a
  class, a fresh parse as a lambda. It went with the error in each of 28 ways
  to repair the text, typed letter by letter. All 46 come from the reuse of
  repetitions itself; beginning again on any error cures none of them and
  doubles the worst letter of a 50 KB Python file. No tree of the 64,354 states
  without errors is newly different. In the long chains, three states with
  errors are new, one each in Bash, CSS and TOML.
  **Known defect, the published runtime's too**: after `a⏎`, typing `e` on the
  last line of `b=1 c=2⏎ ` leaves two lines, as Bash runs them, but a fresh
  parse of the same text takes `e` as the command the assignments belong to.

### L0

- `refactor(treesit): remove wasm runtime support` removes the unused Wasm
  store, build paths and bindings.

- `refactor(treesit): remove parser logging and dot graphs` deletes unused
  diagnostics and their bindings. The scanner serialization buffer and
  grammar ABI logging callback remain.

- `refactor(treesit): remove non-UTF-8 parsing` deletes unused UTF-16 and
  custom decoding paths. The C input layout still carries the encoding and
  decode slots.

- `refactor(treesit): remove dead scanner error flow` deletes the flag and
  exits used by Wasm scanner failures.

- `docs(treesit): record the native UTF-8 boundary` documents the runtime
  after removing its unused paths.

- `docs(treesit): record L0 instruction counts` records the cost of the
  combined deletion slice.

- `refactor(treesit): remove the remaining UTF-16 binding helper` drops
  the unused slice accessor and describes only the supported text input.

- `refactor(treesit): remove empty lexer logging` drops the no-op macro
  and its calls. The grammar ABI keeps the callable logging slot.

- `perf(treesit): restore inlining of subtree size` keeps
  `ts_subtree_total_size` inline at the hot reuse and stack sites where
  GCC emitted calls after L0.

The cost rig at `7a80f952a` compared L0 `8b5eb2504` to `fa9115480`
using Callgrind. Runtime lexing used 7.1–11.2% fewer instructions and
per-key lexer lifecycle ranged from 4.4% fewer to 0.62% more. Per-key
whole-parse instructions rose 3.19% on T0 `clean-large` and 3.17% on
T0 `wide`, and 2.98% and 2.96% on the same rows in release. Lex dispatch
and parse call counts were unchanged on those rows. The profiles and
disassembly attribute the increase chiefly to GCC emitting out-of-line
calls to `ts_subtree_total_size`, `reusable_node_descend` and the
`ts_stack_push.constprop` clone at hot sites where the reference inlined
the work.

The cost rig at `3bfc984ab` compared the inlining fix `ee12843e3` to
`fa9115480`. With the rope reader, per-key whole-parse instructions fell
0.24–2.36% across both profiles. T0 `clean-large` fell from 2,737,505,260
to 2,715,967,148 instructions and T0 `wide` fell from 2,754,222,182 to
2,732,581,672. Runtime lexing used 7.04–10.78% fewer instructions and
per-key lexer lifecycle ranged from 2.46% fewer to 0.37% more. Both rig
gates passed. The whole-tail reader also used fewer whole-parse
instructions on every per-key row in both profiles.

- `treesit: Say when a parser balances its tree` (`include/tree_sitter/api.h`,
  `src/parser.c`, the binding's `ParseState::balancing`). The parse state a
  progress callback reads says whether the text is read to its end and the
  parser only balances its finished tree. Balancing stands at one byte for as
  long as the tree is large, as an error recovery that never ends does, and
  Romacs gives up the second and not the first
  (`crates/romacs-vm/src/treesit/bound.rs`). One store for each parse.

## Checking it

`tools/treesit-fuzz` builds this runtime and the published one with the
grammars Romacs ships, makes a few hundred seeded typing-like edits per file,
and after each one checks the two equalities `AGENTS.md` names, on every
state where either runtime's reparse or fresh parse has no error: E1, the
reparsed tree equals the published runtime's in the ranges that changed and
in every node and cursor getter Lisp can reach; E2, the reparsed tree
equals this runtime's own fresh parse. A difference in either fails it, as
does a worker that fails or whose output is missing or misnamed, a
self-test plant that produces anything but its own (check, cause) failure,
or, in a default run, a grammar of `crates/romacs-grammars` with no such
state after an edit. `tools/lib/treesit-fuzz/test_getters.py` holds the
worker's getters to the wrappers in `crates/romacs-vm/src/treesit/native.rs`,
and every other file of `crates/romacs-vm/src` but Q's query engine and
its differential test to not naming the runtime; it guards against honest omission, not against code
written to hide a call. On text with
errors this runtime, like the published one, does not hold E2 yet (a reparse
keeps some recovery a fresh parse makes otherwise, in GNU's C sources a few
nodes in some of the edits), so those are counted and fail only with
`--e2-everywhere`. Run it whenever this crate, its patches, or a grammar pin
in `crates/romacs-grammars` change.

A default run is 51 runs of 200 edits, one after the other, each compared in
four ways, and the longest files take over a quarter of an hour alone: give
it one file at a time, several at once, each with a limit on time and memory
(`tools/treesit-fuzz --edits 60 --seeds 1 FILE`).

Parse states are counted apart and do not fail it; GNU's `treesit` API does
not show them. One difference there is known: the word-token patch above
changes `ts_parser__can_reuse_first_leaf`, which the token cache also calls
(`src/parser.c`, `ts_parser__get_cached_token`), so a cached word keeps the
state it was lexed in. That gives other parse states than the published
runtime in the 11 grammars with a keyword-capture token (bash, C, C++, Go,
Java, JavaScript, Kotlin, Python, Rust, TypeScript, TSX); tree shape is the
same.

Licence: MIT, `LICENSE` here.
