//! Direct filesystem scanner and single-pass bounded head reader for Claude
//! Code and Codex CLI harness transcripts (`romacs-agent-history`), without
//! `SQLite` or a batch subprocess.

use serde_json::Value as Json;
use std::collections::HashMap;
use std::fs::File;
use std::hash::BuildHasher;
use std::io::{BufRead, BufReader, Read, Seek, SeekFrom};
use std::path::{Path, PathBuf};

/// Maximum bytes read from a transcript's head (1 MiB).
const MAX_HEAD_BYTES: u64 = 1_048_576;
/// Incremental read chunk size (16 KiB).
const CHUNK_BYTES: usize = 16_384;

/// Harness kinds supported by the native transcript scanner.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TranscriptHarness {
    Claude,
    Codex,
}

impl TranscriptHarness {
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Claude => "claude",
            Self::Codex => "codex",
        }
    }
}

/// One configured harness history directory to scan.
#[derive(Clone, Debug)]
pub struct TranscriptPlace {
    pub dir: PathBuf,
    pub harness: TranscriptHarness,
    pub provider: String,
    pub config_dir: Option<String>,
}

/// Outcome of reading a single transcript head.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct HeadResult {
    pub reason: Option<&'static str>,
    pub id: Option<String>,
    pub cwd: Option<String>,
    pub record: Option<String>,
    pub end: u64,
    pub scanned: u64,
}

/// One transcript entry returned by `scan_transcripts`.
#[derive(Clone, Debug, PartialEq)]
pub struct ScannedTranscript {
    pub cached: bool,
    pub head: HeadResult,
    pub path: String,
    pub size: u64,
    pub mtime: f64,
    pub harness: TranscriptHarness,
    pub provider: String,
    pub config_dir: Option<String>,
}

struct UncachedFile {
    slot: usize,
    path: PathBuf,
    path_str: String,
    size: u64,
    mtime: f64,
    harness: TranscriptHarness,
    provider: String,
    config_dir: Option<String>,
}

fn statx_size_mtime(path: &Path) -> Option<(u64, f64)> {
    let st = super::stat::at(rustix::fs::CWD, path, super::stat::Want::SizeMtime)?;
    Some((st.size, st.mtime.0 as f64 + st.mtime.1 as f64 * 1e-9))
}

fn is_claude_name(name: &str) -> bool {
    name.strip_suffix(".jsonl").is_some_and(|stem| {
        stem.len() == 36 && stem.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f' | b'-'))
    })
}

fn is_uuid(s: &str) -> bool {
    let b = s.as_bytes();
    b.len() == 36
        && b[8] == b'-' && b[13] == b'-' && b[18] == b'-' && b[23] == b'-'
        && b.iter().enumerate().all(|(i, &c)| matches!(i, 8 | 13 | 18 | 23) || matches!(c, b'0'..=b'9' | b'a'..=b'f'))
}

fn read_dir_entries(dir: &Path) -> impl Iterator<Item = (String, PathBuf)> + use<> {
    // HOST(std::fs, read_dir, pure): list directory entries for transcript discovery
    std::fs::read_dir(dir).into_iter().flatten().flatten()
        .filter_map(|e| e.file_name().to_str().map(|n| (n.to_owned(), e.path())))
}

fn discover_claude(dir: &Path, limit: usize) -> Vec<(PathBuf, u64, f64)> {
    let mut found = Vec::new();
    for (proj_name, proj_path) in read_dir_entries(&dir.join("projects")) {
        // HOST(Path::is_dir, pure): check whether project entry under Claude projects is a directory
        if proj_name.starts_with('.') || !proj_path.is_dir() { continue; }
        for (name, path) in read_dir_entries(&proj_path) {
            if is_claude_name(&name) && let Some((size, mtime)) = statx_size_mtime(&path) {
                found.push((path, size, mtime));
            }
        }
    }
    found.sort_by(|a, b| b.2.total_cmp(&a.2).then_with(|| a.0.cmp(&b.0)));
    found.truncate(limit);
    found
}

fn numeric_subdirs(parent: &Path) -> impl Iterator<Item = PathBuf> + use<> {
    read_dir_entries(parent)
        .filter(|(n, _)| !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()))
        .map(|(_, p)| p)
}

fn discover_codex(dir: &Path, limit: usize, stop: super::Stop<'_>) -> Vec<(PathBuf, u64, f64)> {
    let mut found = Vec::new();
    let newest = |a: &(PathBuf, u64, f64), b: &(PathBuf, u64, f64)| b.2.total_cmp(&a.2).then_with(|| a.0.cmp(&b.0));
    // The folder dates the first turn. A resumed conversation can be anywhere.
    for year in numeric_subdirs(&dir.join("sessions")).take_while(|_| !stop()) {
        for month in numeric_subdirs(&year).take_while(|_| !stop()) {
            for day in numeric_subdirs(&month).take_while(|_| !stop()) {
                for (name, path) in read_dir_entries(&day).take_while(|_| !stop()) {
                    if name.starts_with("rollout-") && name.strip_suffix(".jsonl").is_some()
                        && let Some((size, mtime)) = statx_size_mtime(&path)
                    {
                        found.push((path, size, mtime));
                        if found.len() == limit.saturating_mul(2) {
                            found.select_nth_unstable_by(limit, newest);
                            found.truncate(limit);
                        }
                    }
                }
            }
        }
    }
    found.sort_by(newest);
    found.truncate(limit);
    found
}

fn directory(rec: &Json) -> Option<String> {
    rec["cwd"].as_str().filter(|s| !s.trim().is_empty()).map(str::to_owned)
}

// Only these two record types can supply a Codex identity or opening.
// Escaped field values and unterminated lines always take the full parser.
fn codex_candidate(line: &[u8]) -> bool {
    use memchr::memmem::find;
    find(line, br#""event_msg""#).is_some() || find(line, br#""session_meta""#).is_some() || find(line, br"\u").is_some()
}

fn codex_header(head: &mut HeadResult, stem: Option<&str>, payload: &Json) {
    head.id = payload["id"].as_str().filter(|id| is_uuid(id)
        && stem.is_some_and(|s| s.strip_suffix(*id).is_some_and(|p| p.ends_with('-')))).map(str::to_owned);
    head.cwd = directory(payload);
    if payload["thread_source"] == "subagent" { head.reason = Some("child"); }
}

/// Return the first candidate after START, always within the original head.
#[must_use]
pub fn describe_file(path: &Path, size: u64, harness: TranscriptHarness, start: u64) -> HeadResult {
    let unreadable = || HeadResult { reason: Some("unreadable"), ..HeadResult::default() };
    // HOST(File::open, acquisition): open transcript file for bounded head scan
    let Ok(mut file) = File::open(path) else { return unreadable() };
    // HOST(File::seek, pure): continue at the end of the last candidate.
    if start > 0 && file.seek(SeekFrom::Start(start)).is_err() { return unreadable() }
    let limit = size.min(MAX_HEAD_BYTES).saturating_sub(start);
    let mut reader = BufReader::with_capacity(CHUNK_BYTES, file.take(limit));
    let mut head = HeadResult { end: start, ..HeadResult::default() };
    let stem = path.file_stem().and_then(|s| s.to_str());
    if harness == TranscriptHarness::Claude { head.id = stem.filter(|id| is_uuid(id)).map(str::to_owned); }
    let (mut header, mut spoken) = (start != 0, false);
    let mut line = Vec::new();
    let mut deferred = Vec::new();
    while head.end < size {
        line.clear();
        let Ok(n) = reader.read_until(b'\n', &mut line) else { return unreadable() };
        head.end += n as u64;
        let complete = line.last() == Some(&b'\n');
        if complete { line.pop(); } else if head.end < size { head.reason = Some("truncated"); break }
        // Decode bulky rollout context only if needed to distinguish an
        // assistant-only transcript from an empty one.
        if complete && harness == TranscriptHarness::Codex && !codex_candidate(&line) {
            if !spoken { deferred.push(std::mem::take(&mut line)); }
            continue;
        }
        let Ok(obj) = serde_json::from_slice::<Json>(&line) else {
            if complete { continue }
            head.reason = Some("truncated");
            break;
        };
        if harness == TranscriptHarness::Codex && !header && obj["type"] == "session_meta" {
            header = true;
            codex_header(&mut head, stem, &obj["payload"]);
            if head.reason.is_some() { break }
        }
        let Some(record) = (match harness {
            TranscriptHarness::Claude => super::claude::Record::claude(&obj),
            TranscriptHarness::Codex => super::claude::Record::codex(&obj),
        }) else { continue };
        if harness == TranscriptHarness::Claude && head.cwd.is_none() && !record.sidechain && record.kind == super::claude::Kind::User {
            head.cwd = directory(&obj);
        }
        spoken |= record.shown();
        if record.prompt { head.record = String::from_utf8(line).ok(); break }
    }
    head.scanned = limit - reader.get_ref().limit();
    if head.reason.is_none() && !spoken
        && !deferred.iter().any(|bytes| super::claude::Record::parse_codex(bytes).is_some_and(|r| r.shown()))
    {
        head.reason = Some("empty");
    }
    if start == 0 && head.id.is_none() && !matches!(head.reason, Some("empty" | "child")) { head.reason = Some("no-identity"); }
    head
}

/// Scan `places` for up to `limit` newest Claude/Codex transcripts per place.
#[must_use]
pub fn scan_transcripts<S: BuildHasher>(
    places: &[TranscriptPlace],
    limit: usize,
    cache: &HashMap<String, (u64, f64), S>,
    stop: super::Stop<'_>,
) -> Vec<ScannedTranscript> {
    if limit == 0 { return Vec::new(); }
    let (mut slots, mut uncached) = (Vec::new(), Vec::new());
    for place in places.iter().take_while(|_| !stop()) {
        let files = match place.harness {
            TranscriptHarness::Claude => discover_claude(&place.dir, limit),
            TranscriptHarness::Codex => discover_codex(&place.dir, limit, stop),
        };
        for (path, size, mtime) in files {
            let path_str = path.to_string_lossy().into_owned();
            let slot = slots.len();
            if cache.get(&path_str).is_some_and(|&(cs, cm)| cs == size && cm.to_bits() == mtime.to_bits()) {
                slots.push(Some(ScannedTranscript {
                    cached: true, head: HeadResult::default(), path: path_str, size, mtime, harness: place.harness,
                    provider: place.provider.clone(), config_dir: place.config_dir.clone(),
                }));
            } else {
                slots.push(None);
                uncached.push(UncachedFile {
                    slot, path, path_str, size, mtime, harness: place.harness,
                    provider: place.provider.clone(), config_dir: place.config_dir.clone(),
                });
            }
        }
    }
    for part in super::par_map_chunks(&uncached, 16, |chunk| {
        chunk.iter().take_while(|_| !stop()).map(|c| {
            let h = describe_file(&c.path, c.size, c.harness, 0);
            (c.slot, ScannedTranscript {
                cached: false, head: h, path: c.path_str.clone(), size: c.size, mtime: c.mtime,
                harness: c.harness, provider: c.provider.clone(), config_dir: c.config_dir.clone(),
            })
        }).collect::<Vec<_>>()
    }) {
        for (slot, item) in part { slots[slot] = Some(item); }
    }
    slots.into_iter().flatten().collect()
}
