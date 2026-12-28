//! Direct filesystem scanner and single-pass bounded head reader for Claude
//! Code and Codex CLI harness transcripts (`romacs-agent-history`), without
//! `SQLite` or a batch subprocess.

use serde_json::Value as Json;
use std::collections::HashMap;
use std::fs::File;
use std::hash::BuildHasher;
use std::io::{BufRead, BufReader, Read};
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
    pub records: Vec<String>,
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

/// Opening candidates, in order. Only the adapter can decide which is a
/// request, so include alternatives after a command or notice.
const OPENINGS: usize = 4;

#[derive(Default)]
struct Opening {
    head: HeadResult,
    header: bool,
    spoken: bool,
}

impl Opening {
    fn feed(&mut self, harness: TranscriptHarness, line: &[u8]) {
        let format = match harness {
            TranscriptHarness::Claude => super::Format::Claude,
            TranscriptHarness::Codex => super::Format::Codex,
        };
        let Some(record) = super::claude::Record::parse_for(format, line) else {
            self.head.reason = Some("malformed");
            return;
        };
        if !self.header && harness == TranscriptHarness::Codex
            && let Ok(rec) = serde_json::from_slice::<Json>(line)
            && rec["type"] == "session_meta"
        {
            self.header = true;
            let payload = &rec["payload"];
            self.head.id = payload["id"].as_str().map(str::to_owned);
            self.head.cwd = directory(payload);
            if payload["thread_source"] == "subagent" {
                self.head.reason = Some("child");
            }
        }
        if harness == TranscriptHarness::Claude && self.head.cwd.is_none()
            && !record.sidechain && record.kind == super::claude::Kind::User
            && let Ok(rec) = serde_json::from_slice::<Json>(line)
        {
            self.head.cwd = directory(&rec);
        }
        self.spoken |= record.shown();
        if record.prompt && let Ok(text) = std::str::from_utf8(line) {
            self.head.records.push(text.to_owned());
        }
    }

    fn finish(mut self, path: &Path, harness: TranscriptHarness, truncated: bool) -> HeadResult {
        let head = &mut self.head;
        let stem = path.file_stem().and_then(|s| s.to_str());
        head.id = match harness {
            TranscriptHarness::Claude => stem.filter(|id| is_uuid(id)).map(str::to_owned),
            TranscriptHarness::Codex => head.id.take().filter(|id| {
                is_uuid(id) && stem.is_some_and(|s| s.strip_suffix(id).is_some_and(|p| p.ends_with('-')))
            }),
        };
        head.reason = if head.reason == Some("child") {
            head.id = None;
            Some("child")
        } else if truncated {
            Some("truncated")
        } else if let Some(reason) = head.reason {
            Some(reason)
        } else if !self.spoken {
            Some("empty")
        } else if head.id.is_none() {
            Some("no-identity")
        } else if head.cwd.is_none() {
            Some("no-cwd")
        } else if head.records.is_empty() {
            Some("no-input")
        } else {
            None
        };
        self.head
    }
}

fn directory(rec: &Json) -> Option<String> {
    rec["cwd"].as_str().filter(|s| !s.trim().is_empty()).map(str::to_owned)
}

/// Return complete opening records from a bounded snapshot of PATH.
#[must_use]
pub fn describe_file(path: &Path, size: u64, harness: TranscriptHarness) -> HeadResult {
    let unreadable = || HeadResult { reason: Some("unreadable"), ..HeadResult::default() };
    // HOST(File::open, acquisition): open transcript file for bounded head scan
    let Ok(file) = File::open(path) else { return unreadable() };
    let mut reader = BufReader::with_capacity(CHUNK_BYTES, file.take(size.min(MAX_HEAD_BYTES)));
    let mut opening = Opening::default();
    let mut line = Vec::new();
    let mut read = 0;
    while read < size && opening.head.records.len() < OPENINGS && opening.head.reason != Some("child") {
        line.clear();
        let Ok(n) = reader.read_until(b'\n', &mut line) else { return unreadable() };
        if line.pop() != Some(b'\n') { break; }
        read += n as u64;
        opening.feed(harness, &line);
    }
    opening.finish(path, harness, read < size)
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
            let h = describe_file(&c.path, c.size, c.harness);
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
