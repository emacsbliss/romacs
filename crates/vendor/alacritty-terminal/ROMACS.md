# Alacritty terminal backend

The library sources are from Alacritty revision
`29dc55375da817d53540f4caefbe708703c57b07`, under Apache-2.0. The
manifest names the same dependencies and packages the library independently.
Alacritty's large reference recordings remain at the upstream revision.

Romacs follows row identity when it publishes a terminal buffer. The grid
carries identity with the row, and a row's cell revision changes on a
mutable access. In-place erase keeps the identity. Scroll-created and
reactivated rows take fresh IDs. Storage swaps entire rows through safe Rust.
The rest of the upstream unsafe code is unchanged.

Width changes report old cell spans from the actual reflow operations,
including spans that move to a new row, and track hard line breaks separately
from cells. The terminal reports the primary
and alternate grids separately even when the primary grid is inactive.

An optional `PtyTap` advances the processor to each sideband OSC or Kitty
graphics APC, so marks and image placements read the cursor at that point.
VTE recognizes the start of mode 2026. The tap immediately takes over its
empty buffer and deadline, then replays held bytes through the same parser
on end, overflow, timeout or child exit. Repeated starts extend the deadline.
Without a tap the processor still owns synchronization. The event loop
checks the actual deadline after polling, including when input is ready.
This removes the need to peek at the receiver to infer a timeout from an
empty event list. The channel now drains directly with `try_recv`.

The tap can track row IDs cleared by ED 2 and ED 3 before scrolling or
recycling, and whole-grid invalidations on alternate entry and reset.
Only grids with placements track clears, up to the newest placed row ID.
It also counts resets, so an upload that was open at one is dropped.
The terminal remembers that it wrote an image placeholder, U+10EEEE, until
a reset. Only then does the helper read the text for images.
To lay an image out the tap starts a pending line as the next character
would, feeds lines one by one and sets the cursor's column directly,
since `goto` follows origin mode and `newline` the linefeed mode.
Placements live outside grid cells. A row with pending column moves has
ambiguous resize provenance, so the helper drops its placements.
The helper uses one comparable `WindowSize` for grid dimensions and the
PTY, with saturating pixel products for the 16-bit kernel fields.
The 14t report computes both products in 32 bits.

Primary device attributes are `62;22`, a VT220 with ANSI colour, and never
4, which claims sixel. kitten icat takes a shorter answer for none.

The event loop keeps the last output of a child that exits. When reading fails
after bytes that wait for the terminal's lock, as the `EIO` of a hangup does,
it parses those bytes first. At the exit it ends an open synchronized update.
