# Testing Romacs

Run from the repository root in the prepared environment. The
[root instructions](../AGENTS.md) cover working on a branch and landing it.

Romacs owes GNU Emacs no match: a test states what Romacs, its packages and
agents need. No test starts GNU. Some older ones still compare with its
recorded answers. They are being removed, so add none and do not repair one to
keep the match.

## Choose a check

| Goal | Command | Make shortcut |
| --- | --- | --- |
| Check work in progress | `tools/test quick [BASE]` | `make quick` |
| Check what a clean commit affects | `tools/test changed [BASE]` | `make gate-small` |
| Run Rust, ERT and Python on a clean commit | `tools/test full` | `make gate-full` |
| Run a Lisp module on a prebuilt host | `tools/test ert --module MODULE` | `make check-MODULE` |
| Run the default ERT suites on that host | `tools/test ert` | `make check` |

For a stacked branch, give `quick` or `changed` the base revision, or pass
`BASE=REV` to the corresponding Make target. Both look at changes since the
merge base (default branch `beta`). Only `quick` includes uncommitted edits
in that comparison. Use `tools/test only` with a Nextest filter, ERT file or
Python test file to focus on one failure. Use `tools/test compile` to build
tests and programs without running them.

`changed` selects whole Rust crates and their dependents, related ERT suites
and Python tests. A build change can reach the whole workspace. `quick`
omits graphics and slow Rust tests and skips whole-VM Rust suites for
ordinary Lisp edits while keeping headless bootstrap and startup checks.
Read the run's notes for omissions.
See [how paths map to checks](../tools/lib/impact.py).

Check source rules with `tools/check-source-rules` and derived files, source
ratchets and Python tests with `python3 tools/check-derived`. For documentation
alone check links and examples. Run `python3 tools/lib/agents_md.py check`
for changes to instructions.

## Rust

Use `--lib` for library tests, `--bin NAME` for a binary's unit tests and
`--test FILE` for `crates/PACKAGE/tests/FILE.rs`. In romacs-vm,
romacs-vm-gui and any crate with a `tests/all.rs`, such as romacs-layout, use
`--test all -- FILE::` instead. These examples run one
layout test and check the heap boundary through Cargo or Nextest.

```sh
cargo test --profile gate --locked --offline -p romacs-layout --lib -- \
  differential_tests::a_rejected_header_cannot_erase_the_last_valid_header --exact
cargo test --profile gate --locked --offline -p romacs-vm --test all -- heap_boundary::
tools/test only -p romacs-vm 'test(heap_boundary)'
```

Cargo matches part of a name by default. From the [architecture map](../ARCHITECTURE.md),
take the crate and the test name. For example, to find the completion test
and then run it by its full name, use

```sh
cargo test --profile gate --locked --offline -p romacs-core --lib -- a_stale_pass_stops --list
cargo test --profile gate --locked --offline -p romacs-core --lib -- fzf::tests::a_stale_pass_stops --exact
```

Check the result says one test passed. A filter that matched nothing can
also exit successfully.

With `tools/test only`, repeat `-p PACKAGE` to limit the Rust test build
to those packages. The runner still builds the workspace programs that
tests launch. Use the `gate` profile for cases listed in
`tools/lib/nonincremental_tests.txt`.

Nextest overwrites `target/nextest/default/junit.xml` each run.
`python3 tools/slow-tests` ranks tests and lists those over 10 s without
a reason. Give a reason above the test as `// SLOW: reason`. To inspect
a saved run use `python3 tools/slow-tests DIR/rust.xml`. Wall time varies
with load, so a slow test alone does not fail this check.

In romacs-vm and romacs-vm-gui integration files build together
(`autotests = false`). A test from `tests/FILE.rs` is `FILE::TEST_NAME` in
`all`. In the VM it is in `counting` if it counts allocations, or in `gnu` if
it boots GNU Lisp. Each package's
`tests/all/standalone.txt` lists exceptions and reasons, and its `Cargo.toml`
declares a target for each. A self-invoking VM
test uses [own_test.rs](../crates/romacs-vm/tests/support/own_test.rs).
Other packages fold with a handwritten `tests/all.rs`, as romacs-layout does:
a new test file adds its `mod FILE;` there.
Run `python3 tools/lib/test_modules.py targets PACKAGE` for the Cargo flags.

`python3 tools/check-derived` rejects any rustc or Clippy warning across the
workspace. The root `Cargo.toml` turns on `clippy::pedantic` less a few lints,
and every package inherits that. This applies to tests, examples and
build scripts too. Run `python3 tools/lib/smells.py report` to see distinct
diagnostics by crate and lint.

Linux pull requests run Clippy twice. The first pass checks the programs
as built for use. The second includes tests, which enable the VM's
`test-hooks` feature and replace some of the first pass's code.
To run both locally, use

```sh
cargo clippy --locked --offline --workspace -- -D warnings
cargo clippy --locked --offline --workspace --all-targets -- -D warnings
```

## Lisp

`tools/test ert` and the Make ERT targets use a prebuilt host. Set
`ROMACS_TEST_BINARY`, pass `--binary FILE` to `ert` or use the default
`gate/romacs-vm-gui` under `CARGO_TARGET_DIR` (default `target`).
The runner uses this checkout's Lisp and runtime files. Reuse the host
for Lisp edits. The combined runs build their own programs.
Check new lint findings with
`python3 tools/romacs-lint FILE ...`. Use `--all` for existing findings or
`--binary` to choose a host.

- For the Lisp diff since the merge base with `beta`, use `make quick` or
  `tools/test ert --changed` for ERT alone. The latter accepts
  `--base REV`. Both include untracked files. To focus on one source, use
  `tools/test ert --related lisp/agents/chat/romacs-agent-log-attach.el`.
  Repeat `--related` to combine inputs. Add `--plan` to print the files without
  starting a host. The ERT diff covers `lisp/`, `test/packages/` and
  `test/romacs/lisp/`.
- A suite edit runs its tests and suites that load it as a fixture. For just
  one file, use `--file`. For libraries, focused ERT looks for matching
  suite names, literal requires and loads, test helpers and references to
  definition names. Add `--transitive` to follow literal requires and loads
  through other libraries. These are hints. Dynamic calls and removed
  definitions can be missed, and shared names can add matches.
- Focused plans reuse parsed test files across worktrees. The cache under
  `$XDG_CACHE_HOME/romacs/ert-index` (default `~/.cache/romacs/ert-index`)
  checks source contents on every run. Set `ROMACS_ERT_INDEX_CACHE=off` to
  bypass it or set the variable to a private cache directory.
- Focused runs require a non-skipped test in each edited suite and at least
  one in the related suites for each edited library or helper. Missing,
  unmatched and entirely skipped or filtered inputs make the run incomplete
  (runner exit 2). Other suites still run and failures take precedence (exit 1).
  Use `make check` for the default ERT suites. The combined `full` run
  uses the same default selector, excluding expensive and unstable cases.
- For a single ERT case, pass the file and test name to the runner, for example
  `tools/test ert --file test/romacs/lisp/process-read-tests.el --selector '(member process-read-carries-an-unfinished-character)'`.
- For a suite run `make check-list` to find modules. Run one with
  `make check-MODULE`. The selectors are `SELECTOR=` and `TEST_FILES=`.
  Set `JOBS=` and `EMACS_TEST_TIMEOUT=` (seconds per file) to bound work.
  Each file starts a fresh process with a private HOME. Pass `--logs DIR`
  to `tools/test ert` to keep individual logs. Its summary names each test
  that used over a second of CPU in its own process. The broader targets are
  `make check-expensive` (includes expensive tests) and `make check-all`
  (also includes unstable tests).
- Repeat `--module` to run a union of suites once. Explicit modules override
  `MODULE`. Files report and write logs as they finish. `--jobs` overrides
  `JOBS`, defaulting to the CPU count capped at 16. One job preserves input
  order. Parallel queues start longer suites first using whole-suite times
  from `--store DIR` in `DIR/timings.json`, then unseen files by size.
- `--fail-fast` stops starting files on failure, timeout or incomplete output.
  Running files finish and the summary counts unstarted files. `--quiet`
  keeps failures, slow tests and the summary. `--json` writes one object
  with the verdict, exit code, partial flag, selected and completed file
  counts, unstarted paths, module membership, per-file results, failures
  and slow tests. Diagnostics go to stderr. With `--list` or `--plan`,
  JSON output is an array of names or paths.
- From a live Romacs session, agents can run suites through the
  `romacs_live_test` MCP tool without running tests in-session. It invokes
  `tools/test ert --json` once in the target `worktree` (defaulting to the
  last live update's worktree), accepts one selection among `modules`
  (defaulting to the live ledger), `changed` (with optional `base`),
  `related`, or `files`, plus `transitive`, `selector`, `failFast`, `jobs`
  (omitted uses the runner default), and `binary`, and returns a bounded
  structured summary with counts, per-file statuses, failure details, and
  log paths while rendering cards into `*romacs-live-tests*`.
- Check the runner with `make check-runner`, which needs a built Romacs as the
  ERT command does. `tools/test full` runs that suite through
  `crates/romacs-vm-gui/tests/module_ert.rs`. Check the ERT report parser with
  `python3 -m unittest discover -s tools/tests -p test_ert_report.py`.

## Branch preflight

`tools/test preflight` checks the branch against its trunk and runs selected
Python and Rust tests. Use `--trunk BASE` to change the base, `--binary FILE`
to select a host for lint and `--threads N` to bound test workers.
`--no-tests` omits the test stages. Affected source rules and the macOS
type check still run and can invoke Cargo. If preflight reports that the
change reaches everything, run `tools/test full` on the clean commit.
Complete any missing checks before landing. Run required live harnesses
separately.

`tools/check-macos` checks macOS code from Linux when Rust or its build
changes. It downloads the pinned macOS library once per toolchain. Only a
Mac runs that code. Use `tools/ci/browser-session HOST` on either system
for browser session tests, with `ROMACS_TEST_CEF` to choose CEF.

## Resources and evidence

For `quick`, `changed`, `full`, `only` and `compile`, set `ROMACS_TEST_JOBS`
to bound workers and `CARGO_BUILD_JOBS` to override that count for Cargo.
Budget workers inside each test too. [Nextest](../.config/nextest.toml)
limits concurrent graphics and browser tests. Use `ROMACS_TEST_JOBS=1`
to run one test at a time. On Linux the runner keeps an existing memory cap
or requests a scope with `--mem` (default 14G) and no swap where available.
Check the reported limit.

Use `--result DIR` to keep logs, the Rust report (`rust.xml` when run)
and `result.json` together. The default is `target/test`. Exit 0 means
passed, 1 failed and 2 incomplete. Check the stage results and omissions.
Keep a clean checkout fixed for `changed` and `full`. For promotion follow
the [frozen beta checks](../AGENTS.md#landing) with a fresh result directory.

## Live harnesses

For scaling run
`python3 crates/romacs-vm-gui/harness/scaling_live.py --binary BINARY --output OUTPUT`.
Choose `--mode batch` or `--mode gui` and `--only NAME ...`. With a frame-pointer
build, `--record` captures call graphs for overruns. The Rust `scaling`
test runs the batch probes.

For the keys of a layout that writes no Latin letters run
`python3 crates/romacs-vm-gui/harness/layout_keys_live.py --binary BINARY --output OUTPUT`
and again with `--display x11`. It types a real `us,gr` keyboard and needs
`xkbcli` and `Xwayland`.

Lisp that reads state, waits and then writes it can lose what another turn
wrote meanwhile. Add its two operations as a pair to
`crates/romacs-vm-gui/harness/turn_stress/pairs.el` and run
`python3 crates/romacs-vm-gui/harness/turn_stress_live.py --pair NAME`. It lets
the second in at each wait of the first and wants the result of running them
one after the other. `--load FILE` plants the defect the pair must catch.
Better, leave no wait between the read and the write and mark the pair
`atomic`: `romacs-mcp-write-private` replaces a file without one,
`make-temp-file` does not.

A small state machine with pure transitions is better searched than sampled:
`crates/romacs-core/src/claims/model.rs` visits every state a few turns can
reach and compares each call with a plain description of its meaning.

Report selected, started and terminal results separately, including setup
refusals, assertion failures, timeouts and abnormal exits. SIGKILL alone
does not establish OOM. Record the source, binary, environment, check inputs
and boundary exercised. A deliberate behavior change or better test can replace
an old test or reference answer. Record the reason and any remaining
compatibility limit. Fix missing dependencies and runtime failures first.
Never pin a source line number in a test. Identify declarations and forms
by their file and text.
