//! Requests that show why mail matched: `hits` (a list row's hit line),
//! `filter` (a thread narrowed by words as they are typed), `addresses`
//! (people for `from:`/`to:`), and a `tree`'s query matches.  What they
//! keep between requests: the last threads' words and the address book.

use super::{Client, RpcRequest, SharedState, TREE_PAYLOAD, clock, identity, limit, reply, req_str};
use crate::db::addresses::{Address, Book};
use crate::db::hits::{thread_hits, thread_matches};
use crate::db::schema::open_reader;
use crate::db::search::parse_for;
use crate::db::thread_text::{self, ThreadText};
use crate::db::tree::{Files, fit_reply, thread_tree};
use crate::lock::{hold, read};
use crate::model::MailError;
use rusqlite::Connection;
use serde_json::{Value, json};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Condvar, Mutex};
use std::time::Duration;

/// Threads whose words are kept for `filter`.
const KEPT_THREADS: usize = 4;

/// Most people an `addresses` reply holds.
const MAX_ADDRESSES: usize = 50;

/// Limit background work per client while the first book loads.
const MAX_COLD_JOBS: usize = 32;

#[derive(Default)]
struct ThreadCache {
    revision: u64,
    entries: Vec<Arc<ThreadText>>,
}

/// What the find requests keep.
#[derive(Default)]
pub(super) struct FindState {
    texts: Mutex<ThreadCache>,
    book: Arc<BookSlot>,
}

#[derive(Default)]
struct BookSlot {
    state: Mutex<BookState>,
    ready: Condvar,
}

#[derive(Default)]
struct BookState {
    current: Option<Arc<Book>>,
    read: Read,
}

#[derive(Default)]
enum Read {
    #[default]
    Idle,
    Loading,
    Changed,
    Failed(String),
}

impl BookSlot {
    fn wait(&self) -> Result<Arc<Book>, MailError> {
        let (state, _) = self.ready
            .wait_timeout_while(hold(&self.state), Duration::from_secs(30), |s| {
                s.current.is_none() && matches!(s.read, Read::Loading | Read::Changed)
            })
            .map_err(|_| MailError::Internal("address book lock poisoned".into()))?;
        state.current.clone().ok_or_else(|| MailError::Internal(match &state.read {
            Read::Failed(error) => error.clone(),
            _ => "timed out loading the address book".into(),
        }))
    }

    fn publish(&self, result: Result<Arc<Book>, MailError>) -> bool {
        let mut state = hold(&self.state);
        let again = matches!(state.read, Read::Changed);
        let old = match result {
            Ok(book) => {
                state.read = Read::Idle;
                state.current.replace(book)
            }
            Err(error) => {
                state.read = Read::Failed(error.to_string());
                None
            }
        };
        if again {
            state.read = Read::Loading;
        }
        drop(state);
        self.ready.notify_all();
        drop(old);
        again
    }
}

impl FindState {
    /// Keep serving the last book while new people are read in the background.
    pub(super) fn refresh_book(&self, index: &Path) {
        self.load_book(index, true);
    }

    /// Retry after a failed refresh at the writer's regular interval.
    /// Keystrokes keep using the previous book without retrying a failed disk.
    pub(super) fn retry_book(&self, index: &Path) {
        if matches!(hold(&self.book.state).read, Read::Failed(_)) {
            self.load_book(index, false);
        }
    }

    fn load_book(&self, index: &Path, changed: bool) {
        {
            let mut state = hold(&self.book.state);
            if matches!(state.read, Read::Loading | Read::Changed) {
                // A writer needs another pass. Polls during startup do not.
                if changed {
                    state.read = Read::Changed;
                }
                return;
            }
            if !changed && state.current.is_some() && !matches!(state.read, Read::Failed(_)) {
                return;
            }
            state.read = Read::Loading;
        }
        let (slot, index) = (Arc::clone(&self.book), PathBuf::from(index));
        std::thread::spawn(move || {
            loop {
                let loaded = open_reader(&index).and_then(|conn| Book::load(&*conn.unchecked_transaction()?));
                if !slot.publish(loaded.map(Arc::new)) {
                    return;
                }
            }
        });
    }

    /// Replacing a copy can change the body without changing any mail names.
    /// A load in progress must not put the old body back.
    pub(super) fn invalidate_words(&self, changed: Option<&[i64]>) {
        if changed == Some(&[]) {
            return;
        }
        let mut cache = hold(&self.texts);
        cache.revision = cache.revision.wrapping_add(1);
        cache.entries.retain(|t| changed.is_some_and(|ids| !ids.contains(&t.thread)));
    }

    /// `thread`'s words, read now unless kept and its messages unchanged.
    pub(super) fn thread_words(&self, conn: &Connection, thread: i64) -> Result<Arc<ThreadText>, MailError> {
        let mails = thread_text::mails(conn, thread)?;
        let revision = {
            let cache = hold(&self.texts);
            if let Some(text) = cache.entries.iter().find(|t| t.thread == thread && t.mails == mails) {
                return Ok(Arc::clone(text));
            }
            cache.revision
        };
        let text = Arc::new(thread_text::load(conn, thread)?);
        let mut texts = hold(&self.texts);
        if texts.revision == revision {
            texts.entries.retain(|t| t.thread != thread);
            texts.entries.insert(0, Arc::clone(&text));
            texts.entries.truncate(KEPT_THREADS);
        }
        drop(texts);
        Ok(text)
    }
}

fn ids(params: &Value, key: &str) -> Result<Vec<i64>, MailError> {
    params
        .get(key)
        .and_then(Value::as_array)
        .map(|a| a.iter().filter_map(Value::as_i64).collect())
        .ok_or_else(|| MailError::Invalid(format!("missing or invalid '{key}'")))
}

/// `hits {query, threads, utc_offset?}`: each thread's newest matching
/// message and its hit line.
pub(super) fn handle_hits(params: &Value, shared: &SharedState) -> Result<Value, MailError> {
    let query = req_str(params, "query")?;
    let threads = ids(params, "threads")?;
    let conn = open_reader(&shared.paths.index_path)?;
    let expr = parse_for(&conn, query, clock(params))?;
    let hits = thread_hits(&shared.fast_index, &conn, &expr, clock(params), &threads)?;
    Ok(json!({ "hits": hits }))
}

/// Rows come from the index. The client reads their files only after replying.
pub(super) fn tree(params: &Value, client: &Client) -> Result<(i64, Value, Files), MailError> {
    client.with_reader(|conn| {
        let thread = identity::thread(conn, params)?;
        let mut tree = thread_tree(conn, thread)?;
        let query = params["query"].as_str().filter(|q| !q.trim().is_empty());
        let found = if let Some(query) = query {
            let expr = parse_for(conn, query, clock(params))?;
            let ids: Vec<_> = tree.rows.iter().map(|row| row.id).collect();
            let index = read(&client.shared.fast_index)?;
            let matches = thread_matches(&index, conn, &expr, clock(params), &ids)?;
            drop(index);
            Some((matches, expr.text_terms()))
        } else {
            None
        };
        // Leave room for the reply envelope and matches.
        let budget = TREE_PAYLOAD - tree.rows.len() * 12;
        let truncated = fit_reply(&mut tree.rows, budget);
        tree.files.truncate(tree.rows.len());
        let mut result = json!({ "thread": thread, "rows": tree.rows, "truncated": truncated });
        if let Some((matches, terms)) = found {
            result["matches"] = matches.into();
            result["terms"] = terms.into();
        }
        Ok((thread, result, tree.files))
    })
}

/// `filter {thread, words}`: the thread's messages holding every word.
pub(super) fn handle_filter(params: &Value, shared: &SharedState) -> Result<Value, MailError> {
    let words: Vec<String> = params
        .get("words")
        .and_then(Value::as_array)
        .map(|a| a.iter().filter_map(Value::as_str).map(str::to_owned).collect())
        .unwrap_or_default();
    let conn = open_reader(&shared.paths.index_path)?;
    let thread = identity::thread(&conn, params)?;
    let text = shared.find.thread_words(&conn, thread)?;
    Ok(json!({ "thread": thread, "matches": thread_text::filter(&text, &words) }))
}

/// `addresses {text, field?, limit?}`: the most used people whose name or address holds `text`.
pub(super) fn handle_addresses(req: RpcRequest, client: &Client) -> bool {
    let cached = hold(&client.shared.find.book.state).current.clone();
    if let Some(book) = cached {
        return reply(&client.out, &req.id, Ok(json!({ "addresses": addresses(&req.params, &book) })));
    }
    if client.jobs.borrow().iter().filter(|job| !job.is_finished()).count() >= MAX_COLD_JOBS {
        return reply(&client.out, &req.id, Err(MailError::Internal("address book busy".into())));
    }
    client.background(req, |params, shared| {
        shared.find.load_book(&shared.paths.index_path, false);
        let book = shared.find.book.wait()?;
        Ok(json!({ "addresses": addresses(params, &book) }))
    })
}

fn addresses(params: &Value, book: &Book) -> Vec<Address> {
    let text = params.get("text").and_then(Value::as_str).unwrap_or("");
    let limit = limit(params).unwrap_or(MAX_ADDRESSES).min(MAX_ADDRESSES);
    book.lookup_field(params["field"].as_str(), text, limit)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cold_addresses_wait_for_the_book_without_blocking_status() {
        use crate::server::tests::{call, connect, line, serve};
        use std::io::Write;
        let tmp = tempfile::tempdir().unwrap();
        let handle = serve(tmp.path());
        let mut socket = connect(&handle);
        let slot = &handle.shared.find.book;
        let book = slot.wait().unwrap();
        {
            let mut state = hold(&slot.state);
            state.current = None;
            state.read = Read::Loading;
        }
        let query = json!({"method":"addresses","id":1,"params":{"field":"from"}});
        writeln!(socket.get_mut(), "{query}").unwrap();
        let status = call(&mut socket, &json!({"method":"status","id":2}));
        assert_eq!(serde_json::from_str::<Value>(&status).unwrap()["id"], 2);
        slot.publish(Ok(book));
        let reply: Value = serde_json::from_str(&line(&mut socket)).unwrap();
        assert_eq!(reply["id"], 1);
        assert_eq!(reply["result"]["addresses"][0]["address"], "a@example.test");
        handle.stop();
    }

    #[test]
    fn failed_refresh_serves_previous_contacts_until_retry() {
        let tmp = tempfile::tempdir().unwrap();
        let db = tmp.path().join("index.sqlite");
        let find = FindState::default();
        let slot = &find.book;
        let old = Arc::new(Book::default());
        slot.publish(Ok(Arc::clone(&old)));
        slot.publish(Err(MailError::Internal("unavailable index".into())));
        assert!(Arc::ptr_eq(&slot.wait().unwrap(), &old));
        drop(crate::db::schema::open_writer(&db).unwrap());
        find.retry_book(&db);
        let (state, _) = slot.ready.wait_timeout_while(hold(&slot.state), Duration::from_secs(5), |s| {
            matches!(s.read, Read::Loading)
        }).unwrap();
        assert!(!Arc::ptr_eq(state.current.as_ref().unwrap(), &old));
    }

    #[test]
    fn addresses_follow_the_search_field_without_changing_compose_contacts() {
        let conn = Connection::open_in_memory().unwrap();
        conn.execute_batch(crate::db::mailbox::SCHEMA).unwrap();
        conn.execute_batch(
            "CREATE TABLE tags (message_id INTEGER, tag TEXT);
             INSERT INTO mailboxes VALUES
             ('a@example.org', 0, 1, '', 'a@example.org'),
             ('a@example.org', 0, 2, '', 'a@example.org'),
             ('b@example.org', 1, 1, '', 'b@example.org'),
             ('b@example.org', 1, 2, '', 'b@example.org'),
             ('b@example.org', 0, 3, '', 'b@example.org'),
             ('c@example.org', 1, 1, 'José', 'c@example.org'),
             ('c@example.org', 1, 2, 'José', 'c@example.org'),
             ('d@example.org', 1, 3, '', 'd@example.org');
             INSERT INTO tags VALUES (3, 'sent');",
        )
        .unwrap();
        let book = Book::load(&conn).unwrap();
        let found = |params| addresses(&params, &book).into_iter()
            .map(|a| (a.address, a.count)).collect::<Vec<_>>();
        let a = ("a@example.org".to_owned(), 2);
        let b = ("b@example.org".to_owned(), 1);
        let c = ("c@example.org".to_owned(), 2);
        let d = ("d@example.org".to_owned(), 1);
        assert_eq!(found(json!({})), [a.clone(), b.clone(), d.clone()]);
        assert_eq!(found(json!({"field": "from"})), [a, b.clone()]);
        assert_eq!(found(json!({"field": "to"})), [b, d, c.clone()]);
        assert_eq!(found(json!({"field": "to", "text": "jose", "limit": 1})), [c]);
    }
}
