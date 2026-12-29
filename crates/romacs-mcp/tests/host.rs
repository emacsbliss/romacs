//! Exercise the real supervisor with a socket outside its session directory.
#![forbid(unsafe_code)]

use serde_json::{Value as Json, json};
use std::fs;
use std::io::{BufRead, BufReader, Write};
use std::os::fd::OwnedFd;
use std::os::unix::net::UnixStream;
use std::path::PathBuf;
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

const DEADLINE: Duration = Duration::from_secs(5);

struct Host {
    root: PathBuf,
    child: Child,
    errors: BufReader<UnixStream>,
}

impl Drop for Host {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
        let _ = fs::remove_dir_all(&self.root);
    }
}

impl Host {
    fn start(name: &str) -> Self {
        Self::with_args(name, &["--ring", "--", "cat"])
    }

    fn with_args(name: &str, args: &[&str]) -> Self {
        let root = std::env::temp_dir().join(format!("rh-{name}-{}", std::process::id()));
        fs::create_dir(&root).unwrap();
        let (errors, stderr) = UnixStream::pair().unwrap();
        errors.set_read_timeout(Some(DEADLINE)).unwrap();
        let child = Command::new(env!("CARGO_BIN_EXE_romacs-agent-host"))
            .arg("--dir")
            .arg(root.join("session"))
            .arg("--socket")
            .arg(root.join("s"))
            .args(args)
            .current_dir(&root)
            .stderr(Stdio::from(OwnedFd::from(stderr)))
            .spawn()
            .unwrap();
        Self {
            root,
            child,
            errors: BufReader::new(errors),
        }
    }

    fn attach(&mut self) -> BufReader<UnixStream> {
        let mut peer = self.connect();
        assert_eq!(receive(&mut peer)["ring"], true);
        peer
    }

    fn connect(&mut self) -> BufReader<UnixStream> {
        let until = Instant::now() + DEADLINE;
        let mut socket = loop {
            match UnixStream::connect(self.root.join("s")) {
                Ok(stream) => break stream,
                Err(err) => {
                    assert!(
                        Instant::now() < until && self.child.try_wait().unwrap().is_none(),
                        "{err}"
                    );
                    std::thread::yield_now();
                }
            }
        };
        socket.set_read_timeout(Some(DEADLINE)).unwrap();
        writeln!(socket, "{}", json!({"attach":{"from":0}})).unwrap();
        BufReader::new(socket)
    }

    fn expect_shutdown(&mut self, mut peer: BufReader<UnixStream>) {
        assert!(peer.fill_buf().unwrap().is_empty(), "sent an unkept record");
        let until = Instant::now() + DEADLINE;
        loop {
            if let Some(status) = self.child.try_wait().unwrap() {
                assert!(status.success(), "{status}");
                break;
            }
            assert!(
                Instant::now() < until,
                "supervisor still running after session removal"
            );
            std::thread::yield_now();
        }
        assert!(!self.root.join("session").try_exists().unwrap());
        assert!(!self.root.join("s").try_exists().unwrap());
    }

    fn fail_status(&mut self, peer: &mut BufReader<UnixStream>, line: &Json) {
        // ENOENT on the temporary file, with the session itself still present.
        std::os::unix::fs::symlink("missing/file", self.root.join("session/status.tmp")).unwrap();
        writeln!(peer.get_mut(), "{}", json!({"write":line.to_string()})).unwrap();
        let mut diagnostic = String::new();
        self.errors.read_line(&mut diagnostic).unwrap();
        assert!(diagnostic.contains("status.json"), "{diagnostic}");
    }
}

fn receive(peer: &mut BufReader<UnixStream>) -> Json {
    let mut line = String::new();
    peer.read_line(&mut line).unwrap();
    serde_json::from_str(&line).unwrap()
}

#[test]
fn removed_session_ends_supervisor_and_closes_socket() {
    let mut host = Host::start("idle");
    let peer = host.attach();
    fs::remove_dir_all(host.root.join("session")).unwrap();
    host.expect_shutdown(peer);
}

#[test]
fn removal_during_input_retry_never_sends_unkept_input() {
    let mut host = Host::start("input");
    let mut peer = host.attach();
    host.fail_status(&mut peer, &json!({"type":"user"}));
    // Remove the directory entry atomically so the retry never sees an
    // intact session with the obstruction already removed.
    fs::rename(host.root.join("session"), host.root.join("gone")).unwrap();
    host.expect_shutdown(peer);
}

#[test]
fn transient_status_failure_publishes_the_turn_once() {
    let mut host = Host::start("retry");
    let mut peer = host.attach();
    let result = json!({"type":"result","subtype":"success"});
    host.fail_status(&mut peer, &result);
    fs::remove_file(host.root.join("session/status.tmp")).unwrap();
    // The echo can race the written acknowledgement.
    let records = [receive(&mut peer), receive(&mut peer), receive(&mut peer)];
    assert_eq!(records[0]["in"], result);
    let output = records.iter().find(|r| r["out"] == result).unwrap();
    let status: Json =
        serde_json::from_slice(&fs::read(host.root.join("session/status.json")).unwrap()).unwrap();
    assert_eq!(status["doneSeq"], output["seq"]);
    assert_eq!(status["turns"], 1);
    fs::remove_dir_all(host.root.join("session")).unwrap();
    host.expect_shutdown(peer);
}

#[test]
fn reattach_replays_steer_rejected_after_completion() {
    check_rejected_steer(false);
    check_rejected_steer(true);
}

fn check_rejected_steer(completed_first: bool) {
    let mut host = Host::start("steer");
    let mut peer = host.attach();
    let steer = json!({"method":"turn/steer","id":"turn/steer:2","params":{"input":[]}});
    let refusal = json!({"id":"turn/steer:2","error":{"message":"turn ended"}});
    // cat returns the wire line. Journal the corresponding Codex request.
    let (before, after) = if completed_first {
        (json!({}), steer.clone())
    } else {
        (steer.clone(), json!({}))
    };
    for (input, output) in [
        (
            json!({"method":"turn/start","id":"turn/start:1"}),
            json!({"method":"turn/started"}),
        ),
        (before, json!({"method":"turn/completed"})),
        (after, refusal.clone()),
    ] {
        writeln!(
            peer.get_mut(),
            "{}",
            json!({"write":output.to_string(),"journal":input.to_string()})
        )
        .unwrap();
        while receive(&mut peer)["out"] != output {}
    }
    let mut socket = UnixStream::connect(host.root.join("s")).unwrap();
    socket.set_read_timeout(Some(DEADLINE)).unwrap();
    writeln!(socket, "{}", json!({"attach":{"from":0,"steal":true}})).unwrap();
    let mut replay = BufReader::new(socket);
    let records: Vec<_> = std::iter::from_fn(|| Some(receive(&mut replay)))
        .take_while(|r| r.get("attached").is_none())
        .collect();
    assert!(records.iter().any(|r| r["in"] == steer));
    assert!(records.iter().any(|r| r["out"] == refusal));
}

fn stalled_attachment(name: &str) -> (Host, BufReader<UnixStream>) {
    // The first output fills the editor socket. Send the last batch only once
    // the editor sees the first bytes, then exit without waiting for it.
    let script = r#"
import socket
gate = socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM)
gate.bind("gate")
gate.settimeout(8)
input()
print('"' + 'x' * 2097152 + '"', flush=True)
gate.recv(1)
print('{}\n' * 2000 + '{"type":"result","result":"finished"}', flush=True)
"#;
    let mut host = Host::with_args(name, &["--", "python3", "-c", script]);
    let mut peer = host.connect();
    assert!(receive(&mut peer)["attached"].is_number());
    writeln!(peer.get_mut(), "{}", json!({"write":"{}"})).unwrap();
    assert!(receive(&mut peer).get("in").is_some());
    assert!(receive(&mut peer).get("written").is_some());
    assert!(!peer.fill_buf().unwrap().is_empty());
    (host, peer)
}

fn release_harness(host: &Host) {
    let signal = std::os::unix::net::UnixDatagram::unbound().unwrap();
    signal.send_to(b"x", host.root.join("gate")).unwrap();
}

#[test]
fn lock_lives_only_as_long_as_the_host() {
    let (mut host, _peer) = stalled_attachment("lock");
    let writer = fs::File::options()
        .write(true)
        .open(host.root.join("session/host.lock"))
        .unwrap();
    assert!(matches!(
        writer.try_lock(),
        Err(fs::TryLockError::WouldBlock)
    ));
    host.child.kill().unwrap();
    host.child.wait().unwrap();
    let acquired = writer.try_lock();
    // Only the harness owns the receiving socket. It was still alive at try_lock.
    release_harness(&host);
    acquired.expect("the harness inherited the host lock");
}

#[test]
fn exit_drains_the_reply_behind_a_stalled_attachment() {
    let (mut host, _peer) = stalled_attachment("drain");
    release_harness(&host);
    assert!(host.child.wait().unwrap().success());
    let journal = fs::read_to_string(host.root.join("session/journal.jsonl")).unwrap();
    assert!(journal.lines().next_back().unwrap().contains("\"exit\":0"));
    assert!(journal.contains("\"result\":\"finished\""));
}
