# crates/romacs-vm-gui
The GUI host: the native window's keys and display, and the command loop's
host side.

## Contracts
- A host key reaches Lisp as `crates/romacs-vm-gui/src/native.rs` makes it.
  Ctrl+m, Ctrl+i and Ctrl+[ are the symbols `C-m`, `C-i` and `C-[`, which
  `function-key-map` makes RET, TAB and ESC where unbound.

## Tests
- `crates/romacs-vm-gui/tests/lisp_tree_compile_failures.txt` holds stable
  compiler diagnostics on trunk. The tree check reports recovered files
  and fails new or changed errors. The recorder runs the same test with
  ROMACS_RECORD_LISP_COMPILE_FAILURES=1 on beta or under ROMACS_TRUNK_JOB=1.
- No test covers `CommandLoop::run` answering a launch closed while the GPU
  started before its first pass. Reaching that takes a debugger or a race.

## Traps
- Derive clicks from measured layout and check a second face height.
  Probe the fixture filesystem for case folding. For locale replay, clear
  `TERM_PROGRAM` and use alias-free locales (`C`, `en_US.UTF-8`, `UTF-8`).
- A key a test types is the event `native::translate` makes of a host key,
  not one written by hand: Return is `return`, Tab `tab`, Ctrl+m `C-m`, so
  `Character(13)` or `Character(9)` is no key a user can press.
- A keymap with a default (`[t]`) binding takes `C-m`, `C-i`, `C-[`, `tab`
  and `return` before `function-key-map` makes them RET, TAB or ESC.
