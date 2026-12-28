//! A speculative page edge must not count a record twice.
use romacs_agent_log::{Budget, Direction, Format, Log, Transcript};
use serde_json::json;

#[test]
fn unread_only_counts_committed_records() {
    let dir = tempfile::tempdir().unwrap();
    let mut records = vec![
        json!({"type":"session_meta"}),
        json!({"type":"response_item","payload":{"type":"message","role":"assistant","id":"a"}}),
        json!({"type":"event_msg","payload":{"type":"item_completed","item":{"type":"NewItem"}}}),
        json!({"type":"response_item","payload":{"type":"message","role":"assistant","id":"b"}}),
        json!({"type":"unsafe.name","text":"private"}),
    ];
    records.extend((0..210).map(|i| json!({"type":format!("future{i}")})));
    let path = dir.path().join("sample");
    let text: String = records.iter().map(|r| r.to_string() + "\n").collect();
    std::fs::write(&path, text).unwrap();
    let budget = Budget { lines: 1, bytes: 1, scan: 65536 };
    for direction in [Direction::Up, Direction::Down] {
        let log = Log { path: path.clone(), end: None };
        let (mut transcript, _) = Transcript::open_with(&[log], 1, Format::Codex).unwrap();
        let (mut total, mut invalid, mut overflow) = (0, 0, 0);
        while transcript.hole().is_some() {
            let page = transcript.fill(1, direction, budget).unwrap();
            assert!(page.unread.len() <= 200);
            assert!(!format!("{:?}", page.unread).contains("unsafe.name"));
            invalid += page.unread.get("invalid").copied().unwrap_or_default();
            overflow += page.unread.get("overflow").copied().unwrap_or_default();
            total += page.unread.values().sum::<usize>();
        }
        assert_eq!((invalid, total), (1, 212));
        assert!(overflow > 0);
    }
}

#[test]
fn names_only_at_the_unread_boundary() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("sample");
    let records = [
        json!({"type":"event_msg","payload":{"type":"future_event"}}),
        json!({"type":"response_item","payload":{"type":"future_response"}}),
        json!({"type":"event_msg","payload":{"type":"agent_message"}}),
        json!({"type":"segment/private"}),
        json!({"type":"01010101-1010-1010-1010-1010101010AB"}),
    ];
    let text: String = records.iter().map(|r| r.to_string() + "\n").collect();
    std::fs::write(&path, text).unwrap();
    for direction in [Direction::Up, Direction::Down] {
        let log = Log { path: path.clone(), end: None };
        let (mut transcript, _) = Transcript::open_with(&[log], 1, Format::Codex).unwrap();
        let page = transcript.fill(1, direction, Budget { lines: 10, bytes: 1024, scan: 65536 }).unwrap();
        for key in ["future_event", "future_response", "agent_message"] {
            assert_eq!(page.unread.get(key), Some(&1), "{key}");
        }
        assert_eq!(page.unread.get("invalid"), Some(&2));
    }
}

#[test]
fn metadata_is_silent_and_queued_messages_are_not() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("metadata");
    for format in [Format::Claude, Format::Codex] {
        let records: Vec<_> = if format == Format::Claude {
            ["prompt_snapshot", "model", "credential_org", "mcp_instructions_delta", "instructions",
             "advisor_tool", "silent_turn_reminder", "critical_system_reminder", "thinking_drop", "queued_command"]
                .map(|name| json!({"type":"attachment","attachment":{"type":name}})).to_vec()
        } else {
            vec![json!({"type":"world_state"}), json!({"type":"token_usage_record"})]
        };
        let text: String = records.iter().map(|r| r.to_string() + "\n").collect();
        std::fs::write(&path, text).unwrap();
        let log = Log { path: path.clone(), end: None };
        let (mut transcript, _) = Transcript::open_with(&[log], 1, format).unwrap();
        let mut page = transcript.fill(1, Direction::Down, Budget { lines: 10, bytes: 1024, scan: 65536 }).unwrap();
        if format == Format::Claude {
            assert_eq!(page.unread.remove("queued_command"), Some(1));
        }
        assert!(page.unread.is_empty(), "{:?}", page.unread);
    }
}

#[test]
fn queued_steers_are_visible_and_only_rejected_shapes_stay_unread() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("steers");
    let prompt = json!({"type":"queued_command", "commandMode":"prompt", "source_uuid":"id", "prompt":"go"});
    let mut records = vec![prompt.clone()];
    for body in [json!([{"type":"image"}]), json!([{"type":"text", "text":"go"}])] {
        let mut blocks = prompt.clone();
        blocks["prompt"] = body;
        records.push(blocks);
    }
    for (field, value) in [
        ("source_uuid", json!(false)),
        ("source_uuid", json!("")),
        ("prompt", json!([])),
        ("prompt", json!([42])),
        ("prompt", json!([{"type":"text", "text":42}])),
        ("commandMode", json!("task-notification")),
        ("origin", json!({"kind":"task-notification"})),
    ] {
        let mut rejected = prompt.clone();
        rejected[field] = value;
        records.push(rejected);
    }
    let text: String = records.iter().map(|a| json!({"type":"attachment","attachment":a}).to_string() + "\n").collect();
    std::fs::write(&path, text).unwrap();
    for direction in [Direction::Up, Direction::Down] {
        let log = Log { path: path.clone(), end: None };
        let (mut transcript, _) = Transcript::open_with(&[log], 1, Format::Claude).unwrap();
        let page = transcript.fill(1, direction, Budget { lines: 20, bytes: 8192, scan: 65536 }).unwrap();
        assert_eq!(page.items.len(), 3);
        assert_eq!(page.unread.get("queued_command"), Some(&7));
    }
}
