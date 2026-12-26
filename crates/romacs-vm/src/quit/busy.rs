//! What the evaluator runs, as its quit word says it.
use super::{BUSY, DEFER_FIRST_QUIT, NON_COMMAND, first::HOST_LISP};

/// Whether the evaluator is waiting for input, running a command (quits on
/// the first `C-g`), or running non-command work such as timers or hooks
/// (`defer_first: true` queues the first `C-g` as key 7; `false` arms the
/// next `C-g` to force-quit). A call the display makes into Lisp is such work,
/// but its first `C-g` ends it too, a moment later (`first.rs`).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum BusyState {
    Idle,
    Command,
    NonCommand { defer_first: bool },
    HostLisp { defer_first: bool },
}

impl BusyState {
    pub(crate) const fn as_u8(self) -> u8 {
        match self {
            Self::Idle => 0,
            Self::Command => 1,
            Self::NonCommand { defer_first: true } => 2,
            Self::NonCommand { defer_first: false } => 3,
            Self::HostLisp { defer_first: true } => 4,
            Self::HostLisp { defer_first: false } => 5,
        }
    }

    pub(crate) const fn from_u8(raw: u8) -> Self {
        match raw {
            1 => Self::Command,
            2 => Self::NonCommand { defer_first: true },
            3 => Self::NonCommand { defer_first: false },
            4 => Self::HostLisp { defer_first: true },
            5 => Self::HostLisp { defer_first: false },
            _ => Self::Idle,
        }
    }

    pub(super) const fn to_bits(self) -> u32 {
        match self {
            Self::Idle => 0,
            Self::Command => BUSY,
            Self::NonCommand { defer_first: true } => BUSY | NON_COMMAND | DEFER_FIRST_QUIT,
            Self::NonCommand { defer_first: false } => BUSY | NON_COMMAND,
            Self::HostLisp { defer_first } => HOST_LISP | Self::NonCommand { defer_first }.to_bits(),
        }
    }

    pub(super) const fn from_bits(word: u32) -> Self {
        let defer_first = word & DEFER_FIRST_QUIT != 0;
        if word & BUSY == 0 {
            Self::Idle
        } else if word & HOST_LISP != 0 {
            Self::HostLisp { defer_first }
        } else if word & NON_COMMAND != 0 {
            Self::NonCommand { defer_first }
        } else {
            Self::Command
        }
    }
}
