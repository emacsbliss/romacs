//! Searches a client no longer waits for, as with every key of one being
//! typed: the writer stops at them, or never starts them.

use crate::model::MailError;
use rusqlite::Connection;
use serde_json::Value;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

/// Set once nobody waits for the answer.
pub(super) type GivenUp = Arc<AtomicBool>;

/// How many steps of `SQLite` go between two looks at that: some 10 us.
const STEPS: i32 = 1000;

/// The searches of one client that are not answered yet, by request id.
#[derive(Default)]
pub(super) struct Searches(Vec<(Value, GivenUp)>);

impl Searches {
    pub(super) fn begin(&mut self, id: &Value) -> GivenUp {
        // An answered one is held here alone.
        self.0.retain(|(_, given_up)| Arc::strong_count(given_up) > 1);
        let given_up = GivenUp::default();
        self.0.push((id.clone(), Arc::clone(&given_up)));
        given_up
    }

    pub(super) fn give_up(&self, id: &Value) {
        for (_, given_up) in self.0.iter().filter(|(asked, _)| asked == id) {
            given_up.store(true, Ordering::Relaxed);
        }
    }
}

/// What `search` does with `conn`, or `MailError::GivenUp` as soon as that is so.
pub(super) fn unless<T>(
    given_up: &GivenUp,
    conn: &mut Connection,
    search: impl FnOnce(&mut Connection) -> Result<T, MailError>,
) -> Result<T, MailError> {
    if given_up.load(Ordering::Relaxed) {
        return Err(MailError::GivenUp);
    }
    let seen = Arc::clone(given_up);
    conn.progress_handler(STEPS, Some(move || seen.load(Ordering::Relaxed)))?;
    let result = search(conn);
    // The writer's next command is not this client's to stop.
    conn.progress_handler(0, None::<fn() -> bool>)?;
    result.map_err(|err| if given_up.load(Ordering::Relaxed) { MailError::GivenUp } else { err })
}
