use romacs_agent_log::transcripts::{Rollouts, TranscriptHarness, TranscriptPlace, Walk, describe_file};
use std::collections::HashMap;
use std::fs;
use std::path::Path;
use tempfile::TempDir;

fn place(dir: &Path, harness: TranscriptHarness) -> TranscriptPlace {
    TranscriptPlace {
        dir: dir.to_path_buf(),
        rollouts: Rollouts::Sessions,
        harness,
        provider: harness.as_str().to_owned(),
        config_dir: Some(dir.to_string_lossy().into_owned()),
    }
}

#[test]
fn scans_claude_codex_cache_late_head_and_unreadable() {
    let tmp = TempDir::new().unwrap();
    let cproj = tmp.path().join("claude/projects/-p");
    fs::create_dir_all(&cproj).unwrap();
    let cid = "c1c1c1c1-2222-4333-8444-555566667777";
    let cpath = cproj.join(format!("{cid}.jsonl"));
    fs::write(
        &cpath,
        concat!(
            "{\"type\":\"user\",\"isMeta\":true,\"cwd\":\"/p/one\",\"message\":{\"content\":\"<sys>\"}}\n",
            "{\"type\":\"user\",\"cwd\":\"/p/one\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"[Attached image saved at: /x.png]\"},{\"type\":\"text\",\"text\":\"real claude\"}]}}\n",
        ),
    )
    .unwrap();
    let xday = tmp.path().join("codex/sessions/2026/11/02");
    fs::create_dir_all(&xday).unwrap();
    let xid = "01234567-89ab-4cde-8012-3456789abcde";
    let xpath = xday.join(format!("rollout-2026-11-02-{xid}.jsonl"));
    fs::write(
        &xpath,
        format!(
            "{{\"type\":\"session_meta\",\"payload\":{{\"cwd\":\"/p/two\"}}}}\n\
             {{\"type\":\"response_item\",\"payload\":{{\"content\":\"{}\"}}}}\n\
             {{\"type\":\"event_msg\",\"payload\":{{\"type\":\"item_completed\",\"item\":{{\"type\":\"UserMessage\",\"content\":[{{\"type\":\"text\",\"text\":\"late codex\"}}]}}}}}}\n",
            "a".repeat(150_000)
        ),
    )
    .unwrap();

    let places = [
        place(&tmp.path().join("claude"), TranscriptHarness::Claude),
        place(&tmp.path().join("codex"), TranscriptHarness::Codex),
    ];
    let scan = |cache: &HashMap<_, _>| places.iter().flat_map(|place| {
        Walk::rank(place.clone(), cache, &|| false).batch(50, &|| false)
    }).collect::<Vec<_>>();
    let res = scan(&HashMap::new());
    assert_eq!(res.len(), 2);
    assert!(res[0].head.record.as_deref().unwrap().contains("real claude"));
    assert_eq!(res[1].head.id, None);
    assert_eq!(res[1].head.reason, Some("no-identity"));
    assert!(res[1].head.record.as_deref().unwrap().contains("late codex"));
    let cache: HashMap<_, _> = res.iter().map(|r| (r.path.clone(), (r.size, r.mtime))).collect();
    assert!(scan(&cache).iter().all(|r| r.cached));
    assert_eq!(describe_file(&tmp.path().join("missing.jsonl"), 10, TranscriptHarness::Claude, 0).reason, Some("unreadable"));
}

#[test]
fn archived_candidates_share_one_bounded_head() {
    let tmp = TempDir::new().unwrap();
    let id = "11111111-2222-4333-8444-555555555555";
    let path = tmp.path().join(format!("rollout-x-{id}.jsonl.zst"));
    let header = format!("{{\"type\":\"session_meta\",\"payload\":{{\"id\":\"{id}\",\"cwd\":\"/\"}}}}\n");
    let opening = |message| format!("{{\"type\":\"event_msg\",\"payload\":{{\"type\":\"user_message\",\"message\":\"{message}\"}}}}\n");
    let mut plain = format!("{header}{}{}", opening("first"), opening("next")).into_bytes();
    plain.resize(1 << 20, b' ');
    plain.extend(opening("outside").as_bytes());
    let frame = zstd::encode_all(plain.as_slice(), 1).unwrap();
    let read = |bytes: &[u8]| {
        fs::write(&path, bytes).unwrap();
        describe_file(&path, bytes.len() as u64, TranscriptHarness::Codex, 0)
    };
    let head = read(&frame);
    assert_eq!(head.id.as_deref(), Some(id));
    assert_eq!(head.scanned, 1 << 20);
    assert!(head.record.unwrap().contains("first"));
    let following = head.following.unwrap();
    assert_eq!(following.len(), 1);
    assert!(following[0].contains("next"));

    // A skippable frame consumes input but no decoded bytes.
    let mut padded = 0x184D_2A50_u32.to_le_bytes().to_vec();
    padded.extend((2_u32 << 20).to_le_bytes());
    padded.resize((2 << 20) + 8, 0);
    padded.extend(frame);
    let limited = read(&padded);
    assert!(limited.record.is_none());
    assert_eq!(limited.reason, Some("truncated"));
}
