//! The first `C-g` in a call the display makes into Lisp (`host_lisp.rs`).
//!
//! It stays a key, as in any work between commands: the user may mean the
//! minibuffer. But a user who sees the session stand still types it once, so
//! it also ends a call that still runs [`PATIENCE`] after the press, as a
//! second one would. It counts from the press until its key is read, whichever
//! call runs then, and ends one call at most. `inhibit-quit` holds it off:
//! only a second press is stronger than that.
//!
//! Whoever takes the key off its queue, to read or to drop it, thereby marks
//! its receipt taken (`InputDelivery`), and need not know of this. A press
//! without a receipt is only a key: nobody could tell when it was read.
use super::{DEADLINE, DEFER_FIRST_QUIT, PRESSES, Quit, QuitSignal, clock};
use crate::{Value, Vm};
use romacs_display_protocol::input_progress::InputReceipt;
use std::sync::atomic::Ordering;

/// The evaluator runs a call of the display's, no timer or process callback.
pub(super) const HOST_LISP: u32 = 1 << 21;
/// A `C-g` was queued as a key, and is not known to be read ([`First`]).
pub(super) const FIRST: u32 = 1 << 20;

/// How long a call may go on after the press, in nanoseconds: long enough
/// for one that is only slow, short enough to seem at once.
const PATIENCE: u64 = 250_000_000;

/// What [`FIRST`] stands for: when the oldest press that waits was made, and
/// the newest one's receipt. The input thread locks it too, so it is held
/// only to look at it or to set it.
#[derive(Debug, romacs_snapshot::Snapshot)]
pub(super) struct First {
    at: u64,
    key: InputReceipt,
}

impl QuitSignal {
    fn first(&self) -> std::sync::MutexGuard<'_, Option<First>> {
        self.first.lock().unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    /// WORD with a press at NOW queued as a key, whose receipt is KEY.
    pub(super) fn queued(&self, word: u32, now: u64, key: Option<&InputReceipt>) -> u32 {
        let Some(key) = key else { return word };
        let mut first = self.first();
        // Set before the word that shows it is published.
        let waits = first.as_ref().filter(|first| word & FIRST != 0 && !first.key.taken());
        *first = Some(First { at: waits.map_or(now, |first| first.at), key: key.clone() });
        word | FIRST
    }

    /// Whether WORD has something for a safepoint: a press, a deadline, or a
    /// first press that has waited its time. One test where none came.
    #[inline]
    pub(super) fn due_in(&self, word: u32) -> bool {
        word & (PRESSES | DEADLINE | FIRST) != 0 && (word & (PRESSES | DEADLINE) != 0 || self.ripe(word))
    }

    /// Whether WORD's first press has waited its time in a call it can end.
    #[inline]
    fn ripe(&self, word: u32) -> bool {
        word & (FIRST | HOST_LISP) == FIRST | HOST_LISP && self.waited()
    }

    #[cold]
    fn waited(&self) -> bool { self.waited_by(clock()) }

    /// Whether the first press has waited its time at NOW. One whose key was
    /// read is forgotten, under the lock, or a new one could be.
    fn waited_by(&self, now: u64) -> bool {
        let first = self.first();
        let Some(waits) = first.as_ref().filter(|first| !first.key.taken()) else {
            self.word.fetch_and(!FIRST, Ordering::AcqRel);
            return false;
        };
        now.saturating_sub(waits.at) >= PATIENCE
    }

    /// Whether a press ends a loop that no `inhibit-quit` holds.
    #[inline]
    pub(crate) fn quits(&self) -> bool {
        let word = self.poll_word();
        word & (PRESSES | FIRST) != 0 && (word & PRESSES != 0 || self.ripe(word))
    }

    /// Whether a press ends a wait, `inhibit-quit` being INHIBITED. A first
    /// press does not end one that it protects, whose caller would not take
    /// it either.
    pub(crate) fn quits_wait(&self, inhibited: bool) -> bool {
        if inhibited { self.pressed() } else { self.quits() }
    }

    /// Whether a wait ends for QUIT, `inhibit-quit` being INHIBITED.
    pub(super) fn ends_wait(&self, quit: Quit, inhibited: bool) -> bool {
        let pressed = || self.quits_wait(inhibited);
        match quit {
            Quit::Never => false,
            Quit::Pressed => pressed() || self.terminal_closed(),
            Quit::Due => pressed() || self.poll_word() & DEADLINE != 0 || self.terminal_closed(),
        }
    }
}

impl Vm {
    /// The presses to act on now, taken by TAKE: those the host counted, else
    /// a first one that has waited its time. Either way none ends a second call,
    /// and the next one in this call counts at once. One counted since TAKE
    /// waits for the next look, or it would end this call and the next.
    pub(crate) fn take_presses(&mut self, take: fn(&QuitSignal) -> u32) -> u32 {
        let signal = &self.mutator.quit;
        let taken = take(signal);
        let presses = if taken == 0 && self.quit_variables()[1] == Value::NIL && signal.ripe(signal.poll_word()) { 1 } else { taken };
        if presses != 0 && signal.poll_word() & FIRST != 0 { signal.word.fetch_and(!(FIRST | DEFER_FIRST_QUIT), Ordering::AcqRel); }
        presses
    }
}

#[cfg(test)]
#[path = "first_tests.rs"]
mod tests;
