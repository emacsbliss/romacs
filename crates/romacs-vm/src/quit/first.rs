//! The first `C-g` in a call the display makes into Lisp (`host_lisp.rs`).
//!
//! It stays a key, as in any work between commands: the user may mean the
//! minibuffer. But a user who sees the session stand still types it once, so
//! it also ends a call that still runs [`PATIENCE`] after the press, as a
//! second one would. It counts from the press until its key is read, whichever
//! call runs then, and ends one call at most. `inhibit-quit` holds it off:
//! only a second press is stronger than that.
use super::{DEADLINE, PRESSES, Quit, QuitSignal, clock};
use crate::{Value, Vm};
use std::sync::atomic::Ordering;

/// The evaluator runs a call of the display's, no timer or process callback.
pub(super) const HOST_LISP: u32 = 1 << 21;
/// A `C-g` waits as a key. No command has begun since, and none has read it.
pub(super) const FIRST: u32 = 1 << 20;

/// How long a call may go on after the press, in nanoseconds: long enough
/// for one that is only slow, short enough to seem at once.
const PATIENCE: u64 = 250_000_000;

impl QuitSignal {
    /// WORD with a press at NOW queued as a key. One that waits already counts.
    pub(super) fn first(&self, word: u32, now: u64) -> u32 {
        // Before the word that shows it is published.
        if word & FIRST == 0 { self.first_at.store(now, Ordering::Relaxed); }
        word | FIRST
    }

    /// Whether WORD has something for a safepoint: a press, a deadline, or a
    /// first press that has waited its time. One test where none came.
    #[inline]
    pub(super) fn due_in(&self, word: u32) -> bool {
        word & (PRESSES | DEADLINE | FIRST) != 0 && (word & (PRESSES | DEADLINE) != 0 || self.ripe(word))
    }

    /// Whether WORD's first press has waited its time in a call it can end.
    #[cold]
    fn ripe(&self, word: u32) -> bool {
        word & (FIRST | HOST_LISP) == FIRST | HOST_LISP
            && clock().saturating_sub(self.first_at.load(Ordering::Relaxed)) >= PATIENCE
    }

    /// Whether a press ends a loop that no `inhibit-quit` holds.
    #[inline]
    pub(crate) fn quits(&self) -> bool {
        let word = self.poll_word();
        word & (PRESSES | FIRST) != 0 && (word & PRESSES != 0 || self.ripe(word))
    }

    /// Whether a wait ends for QUIT. One that `inhibit-quit` protects
    /// (INHIBITED) goes on through a first press, which its caller would not
    /// take either.
    pub(super) fn ends_wait(&self, quit: Quit, inhibited: bool) -> bool {
        let pressed = || if inhibited { self.pressed() } else { self.quits() };
        match quit {
            Quit::Never => false,
            Quit::Pressed => pressed() || self.terminal_closed(),
            Quit::Due => pressed() || self.poll_word() & DEADLINE != 0 || self.terminal_closed(),
        }
    }

    /// The key was read, or dropped: it ends no call from here on.
    pub(crate) fn first_read(&self) {
        if self.poll_word() & FIRST != 0 { self.word.fetch_and(!FIRST, Ordering::AcqRel); }
    }
}

impl Vm {
    /// The presses to act on now, taken by TAKE: those the host counted, else
    /// a first one that has waited its time. Either way none ends a second call.
    pub(super) fn take_presses(&mut self, take: fn(&QuitSignal) -> u32) -> u32 {
        let signal = &self.mutator.quit;
        let taken = take(signal);
        let presses = if taken == 0 && self.quit_variables()[1] == Value::NIL && signal.quits() { 1 } else { taken };
        if presses != 0 { signal.first_read(); }
        presses
    }
}

#[cfg(test)]
#[path = "first_tests.rs"]
mod tests;
