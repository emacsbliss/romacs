//! A client's searches, and those it no longer waits for, as with every key of
//! one being typed: the writer stops at them, or never starts them.

use super::{Answer, Client, SearchCmd, WriteCmd, answer, clock, limit, reply};
use crate::db::search::seen_by;
use crate::lock;
use crate::model::{MailError, SearchReply};
use crate::proto::RpcRequest;
use crate::query::compiler::direct_search;
use crate::query::parser::parse_query;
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

impl Client {
    /// The writer has the search before the next request is read, which can
    /// be to `cancel` it: only the wait is in the background.
    pub(super) fn search(&self, req: &RpcRequest) -> bool {
        let params = &req.params;
        let asked = self.query(&req.method, params).and_then(|query| match direct_search(&parse_query(query)?) {
            Some(reply) => self.list(reply, query, params).map(Err),
            None => self.materialize(&req.id, query, params).map(Ok),
        });
        match asked {
            Ok(Ok(wait)) => self.answer_later(req.id.clone(), move || Ok(serde_json::to_value(answer(&wait)?)?)),
            Ok(Err(list)) => reply(&self.out, &req.id, Ok(list)),
            Err(err) => reply(&self.out, &req.id, Err(err)),
        }
    }

    /// `reply`, a list the index has of its own.
    fn list(&self, mut reply: SearchReply, query: &str, params: &Value) -> Result<Value, MailError> {
        if let Some(old) = params["replace"].as_i64() {
            let _ = self.shared.writer_tx.send(WriteCmd::DropSearch(old));
        }
        let index = lock::read(&self.shared.fast_index)?;
        reply.seen = Some(self.with_reader(|conn| seen_by(conn, &index, query, clock(params)))?);
        Ok(serde_json::to_value(reply)?)
    }

    fn materialize(&self, id: &Value, query: &str, params: &Value) -> Result<Answer<SearchReply>, MailError> {
        let given_up = self.searches.borrow_mut().begin(id);
        self.shared.queue(|reply| {
            WriteCmd::MaterializeSearch(SearchCmd {
                query: query.to_owned(),
                clock: clock(params),
                replace: params["replace"].as_i64(),
                limit: limit(params),
                given_up,
                reply,
            })
        })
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

#[cfg(test)]
mod tests {
    use super::*;

    /// The writer's connection goes on to other work, which no client may stop.
    #[test]
    fn a_search_given_up_stops_and_nothing_after_it_does() {
        let mut conn = Connection::open_in_memory().unwrap();
        let endless = "WITH RECURSIVE n(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n) SELECT count(*) FROM n WHERE ?1 < 0";
        let given_up = GivenUp::default();
        let result = unless(&given_up, &mut conn, |conn| {
            given_up.store(true, Ordering::Relaxed);
            Ok(conn.query_row(endless, [1], |row| row.get::<_, i64>(0))?)
        });
        assert!(matches!(result, Err(MailError::GivenUp)), "{result:?}");
        let long = "WITH RECURSIVE n(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n LIMIT 9999) SELECT count(*) FROM n";
        assert_eq!(conn.query_row(long, [], |row| row.get::<_, i64>(0)).unwrap(), 9999);
    }
}
