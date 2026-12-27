//! A request that panics costs its own answer alone.

use super::tests::serve;
use super::unfinished::{self, PLANTED};
use super::{ServerHandle, WriteCmd};
use crate::client::MailClient;
use serde_json::json;
use std::sync::Arc;
use std::time::Duration;

fn connect(handle: &ServerHandle) -> MailClient {
    MailClient::connect(&handle.shared.paths.socket_path).unwrap()
}

fn count(client: &mut MailClient, query: &str) -> serde_json::Value {
    client.call("count", &json!({ "query": query })).unwrap()["count"].clone()
}

#[test]
fn a_panic_is_answered_and_the_next_request_works() {
    let tmp = tempfile::tempdir().unwrap();
    let handle = serve(tmp.path());
    let mut client = connect(&handle);
    for (method, params) in [
        // On the client's own thread, a job's and the writer's.
        ("count", json!({"query": PLANTED})),
        ("hits", json!({"query": PLANTED, "threads": [1]})),
        ("search", json!({"query": PLANTED})),
        // In the writer's transaction, the mail changed in it and on disk.
        ("tag", json!({"query": "*", "add": ["flagged"], "remove": [PLANTED]})),
    ] {
        let error = client.call(method, &params).unwrap_err();
        assert_eq!((error.kind(), error.to_string()), ("internal", unfinished::error("").to_string()), "{method}");
        assert_eq!(count(&mut client, "blue"), 1, "after {method}");
        assert_eq!(client.call("search", &json!({"query": "blue"})).unwrap()["total"], 1, "after {method}");
    }
    let mail = tmp.path().join("Inbox/cur/1:2,");
    assert!(mail.exists(), "renamed for a change that was not kept");
    assert_eq!(client.call("tag", &json!({"query": "*", "add": ["kept"]})).unwrap(), json!({"messages": 1}));
    assert_eq!((count(&mut client, "tag:kept"), count(&mut client, "tag:flagged")), (json!(1), json!(0)));
    // The server may have what `send` was to send.
    assert_eq!(unfinished::error("send").kind(), "unconfirmed");
    drop(client);
    handle.stop();
}

/// The change is in the database, and the index in memory lacks it.
#[test]
fn a_panic_after_the_commit_has_the_next_pass_read_the_index_anew() {
    let tmp = tempfile::tempdir().unwrap();
    let handle = serve(tmp.path());
    let mut client = connect(&handle);
    let config = json!({"root": tmp.path(), "ignore": [], "readonly": false, "accounts": []});
    client.call("configure", &config).unwrap();
    let tagged = || crate::lock::read(&handle.shared.fast_index).unwrap().tagged(PLANTED).count();
    client.call("tag", &json!({"query": "*", "add": [PLANTED]})).unwrap_err();
    assert_eq!(tagged(), 0);
    handle.shared.writer_tx.send(WriteCmd::TriggerIndex).unwrap();
    // The writer takes this after the pass, and it reads no thread anew.
    client.call("search", &json!({"query": "blue"})).unwrap();
    assert_eq!(tagged(), 1);
    drop(client);
    handle.stop();
}

#[test]
fn a_broken_index_in_memory_ends_the_daemon() {
    let tmp = tempfile::tempdir().unwrap();
    let handle = serve(tmp.path());
    let mut client = connect(&handle);
    let shared = Arc::clone(&handle.shared);
    let broken = std::thread::spawn(move || {
        let _index = shared.fast_index.write().unwrap();
        panic!("planted");
    });
    broken.join().unwrap_err();
    client.call("tag", &json!({"query": "*", "add": ["test"]})).unwrap_err();
    let (ended, wait) = crossbeam_channel::bounded(1);
    std::thread::spawn(move || ended.send(handle.serve()));
    wait.recv_timeout(Duration::from_secs(20)).expect("still serving");
}
