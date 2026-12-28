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
