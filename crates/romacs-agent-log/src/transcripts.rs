//! Direct filesystem scanner and single-pass bounded head reader for Claude
//! Code and Codex CLI harness transcripts (`romacs-agent-history`), without
//! `SQLite` or a batch subprocess.

use serde_json::Value as Json;
use std::collections::{HashMap, VecDeque};
use std::fs::File;
use std::hash::BuildHasher;
use std::io::{self, BufRead, BufReader, Read, Seek, SeekFrom};
use std::path::{Path, PathBuf};

/// Maximum bytes read from a transcript's head (1 MiB).
const MAX_HEAD_BYTES: u64 = 1_048_576;
/// Limit even frames that produce little or no output.
const MAX_COMPRESSED_BYTES: u64 = 2 * MAX_HEAD_BYTES;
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

/// Which Codex rollouts a caller wants to discover.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Rollouts {
    Plain,
    Sessions,
    Audit,
}

/// One configured harness history directory to scan.
#[derive(Clone, Debug)]
pub struct TranscriptPlace {
    pub dir: PathBuf,
    pub harness: TranscriptHarness,
    pub provider: String,
    pub config_dir: Option<String>,
    pub rollouts: Rollouts,
}

/// Outcome of reading a single transcript head.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct HeadResult {
    pub reason: Option<&'static str>,
    pub id: Option<String>,
    pub cwd: Option<String>,
    pub record: Option<String>,
    /// On a non-seekable stream, give Lisp subsequent candidates from
    /// the same bounded pass instead of seeking to a decoded offset.
    pub following: Option<Vec<String>>,
    pub end: u64,
    pub scanned: u64,
}

/// One transcript entry returned by `Walk::batch`.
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

fn statx_size_mtime(path: &Path) -> Option<(u64, f64)> {
    let st = super::stat::at(rustix::fs::CWD, path, super::stat::Want::SizeMtime)?;
    Some((st.size, st.mtime.0 as f64 + st.mtime.1 as f64 * 1e-9))
}

fn is_claude_name(name: &str) -> bool {
    name.strip_suffix(".jsonl").is_some_and(|stem| {
        stem.len() == 36 && stem.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f' | b'-'))
    })
}

pub(crate) fn is_uuid(s: &str) -> bool {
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

fn discover_claude(dir: &Path, stop: super::Stop<'_>) -> Vec<(PathBuf, u64, f64)> {
    let mut found = Vec::new();
    for (proj_name, proj_path) in read_dir_entries(&dir.join("projects")).take_while(|_| !stop()) {
        // HOST(Path::is_dir, pure): check whether project entry under Claude projects is a directory
        if proj_name.starts_with('.') || !proj_path.is_dir() { continue; }
        for (name, path) in read_dir_entries(&proj_path).take_while(|_| !stop()) {
            if is_claude_name(&name) && let Some((size, mtime)) = statx_size_mtime(&path) {
                found.push((path, size, mtime));
            }
        }
    }
    found
}

fn numeric_subdirs(parent: &Path) -> impl Iterator<Item = PathBuf> + use<> {
    read_dir_entries(parent)
        .filter(|(n, _)| !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()))
        .map(|(_, p)| p)
}

fn plain_sibling(path: &Path) -> bool {
    // HOST(Path::is_file, pure): an unpacked rollout takes precedence
    path.with_extension("").is_file()
}

fn discover_codex(dir: &Path, rollouts: Rollouts, stop: super::Stop<'_>) -> Vec<(PathBuf, u64, f64)> {
    // The folder dates the first turn. A resumed conversation can be anywhere.
    let days = numeric_subdirs(&dir.join("sessions"))
        .take_while(|_| !stop())
        .flat_map(|year| numeric_subdirs(&year))
        .take_while(|_| !stop())
        .flat_map(|month| numeric_subdirs(&month));
    let archived = (rollouts == Rollouts::Audit).then(|| dir.join("archived_sessions"));
    let mut found = Vec::new();
    for folder in days.chain(archived).take_while(|_| !stop()) {
        for (name, path) in read_dir_entries(&folder).take_while(|_| !stop()) {
            if !name.starts_with("rollout-") { continue; }
            // Prefer a plain sibling before ranking by date.
            let archive = rollouts != Rollouts::Plain && name.ends_with(".jsonl.zst") && !plain_sibling(&path);
            if (name.strip_suffix(".jsonl").is_some() || archive)
                && let Some((size, mtime)) = statx_size_mtime(&path)
            {
                found.push((path, size, mtime));
            }
        }
    }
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

/// The host can reject a known oversize frame before evicting any cache
/// entries. Discovery only needs a prefix, regardless of the total size.
///
/// # Errors
/// Returns an error if reading the header or setting up the decoder fails,
/// or if the frame advertises a size above the supplied limit.
pub fn rollout_decoder<R: BufRead>(mut input: R, limit: Option<u64>) -> io::Result<zstd::Decoder<'static, R>> {
    if let Some(limit) = limit
        && let Ok(Some(size)) = zstd::zstd_safe::get_frame_content_size(input.fill_buf()?)
        && size > limit
    {
        return Err(io::Error::other("rollout exceeds cache limit"));
    }
    let mut decoder = zstd::Decoder::with_buffer(input)?;
    decoder.window_log_max(27)?; // Reject frames requiring more than 128 MiB of history.
    Ok(decoder)
}

/// Read candidates within the first MiB. Only a plain file can resume at START.
#[must_use]
pub fn describe_file(path: &Path, size: u64, harness: TranscriptHarness, start: u64) -> HeadResult {
    let open = || -> io::Result<HeadResult> {
        // HOST(File::open, acquisition): open transcript file for bounded head scan
        let mut file = File::open(path)?;
        if harness == TranscriptHarness::Codex && path.extension().is_some_and(|s| s == "zst") {
            let input = BufReader::with_capacity(CHUNK_BYTES, file.take(MAX_COMPRESSED_BYTES));
            let mut decoder = rollout_decoder(input, None)?;
            let plain = path.with_extension("");
            let result = read_head(&mut decoder, &plain, harness, None, 0);
            if result.is_err() && decoder.finish().get_ref().limit() == 0 && size > MAX_COMPRESSED_BYTES {
                return Ok(HeadResult { reason: Some("truncated"), ..HeadResult::default() });
            }
            return result;
        }
        if start > 0 { file.seek(SeekFrom::Start(start))?; }
        read_head(file, path, harness, Some(size), start)
    };
    open().unwrap_or_else(|_| HeadResult { reason: Some("unreadable"), ..HeadResult::default() })
}

impl HeadResult {
    /// A final line may lack a newline, but never accept one cut by our limit.
    fn next_line(
        &mut self, reader: &mut BufReader<io::Take<impl Read>>, size: Option<u64>, line: &mut Vec<u8>,
    ) -> io::Result<Option<bool>> {
        if size.is_some_and(|len| self.end >= len) { return Ok(None); }
        line.clear();
        let n = reader.read_until(b'\n', line)?;
        self.end += n as u64;
        if line.last() == Some(&b'\n') {
            line.pop();
            return Ok(Some(true));
        }
        let cut = size.map_or_else(|| reader.get_ref().limit() == 0, |len| self.end < len);
        if cut && self.record.is_none() { self.reason = Some("truncated"); }
        Ok((!cut && n > 0).then_some(false))
    }

    /// Stop at the first candidate if we can seek back for more.
    fn candidate(&mut self, line: Vec<u8>) -> bool {
        let Ok(text) = String::from_utf8(line) else { return false; };
        if let (Some(_), Some(rest)) = (&self.record, &mut self.following) {
            rest.push(text);
        } else {
            self.record = Some(text);
        }
        self.following.is_none()
    }
}

fn read_head(input: impl Read, path: &Path, harness: TranscriptHarness, size: Option<u64>, start: u64) -> io::Result<HeadResult> {
    let limit = size.unwrap_or(MAX_HEAD_BYTES).min(MAX_HEAD_BYTES).saturating_sub(start);
    let mut reader = BufReader::with_capacity(CHUNK_BYTES, input.take(limit));
    let mut head = HeadResult { end: start, following: size.is_none().then(Vec::new), ..HeadResult::default() };
    let stem = path.file_stem().and_then(|s| s.to_str());
    if harness == TranscriptHarness::Claude { head.id = stem.filter(|id| is_uuid(id)).map(str::to_owned); }
    let (mut header, mut spoken) = (start != 0, false);
    let mut line = Vec::new();
    let mut deferred = Vec::new();
    while let Some(complete) = head.next_line(&mut reader, size, &mut line)? {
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
        if record.prompt && head.candidate(std::mem::take(&mut line)) { break; }
    }
    head.scanned = limit - reader.get_ref().limit();
    if head.reason.is_none() && !spoken
        && !deferred.iter().any(|bytes| super::claude::Record::parse_codex(bytes).is_some_and(|r| r.shown()))
    {
        head.reason = Some("empty");
    }
    if start == 0 && head.id.is_none() && !matches!(head.reason, Some("empty" | "child")) { head.reason = Some("no-identity"); }
    Ok(head)
}

/// A single generation of directory metadata, newest first. Keep only
/// names and attributes between batches, never file handles or heads.
pub struct Walk {
    place: TranscriptPlace,
    files: VecDeque<(PathBuf, u64, f64, bool)>,
}

impl Walk {
    #[must_use]
    pub fn rank<S: BuildHasher>(
        place: TranscriptPlace, cache: &HashMap<String, (u64, f64), S>, stop: super::Stop<'_>,
    ) -> Self {
        let mut found = match place.harness {
            TranscriptHarness::Claude => discover_claude(&place.dir, stop),
            TranscriptHarness::Codex => discover_codex(&place.dir, place.rollouts, stop),
        };
        found.sort_by(|a, b| b.2.total_cmp(&a.2).then_with(|| a.0.cmp(&b.0)));
        let files = found.into_iter().map(|(path, size, mtime)| {
            let cached = cache.get(path.to_string_lossy().as_ref())
                .is_some_and(|&(cs, cm)| cs == size && cm.to_bits() == mtime.to_bits());
            (path, size, mtime, cached)
        }).collect();
        Self { place, files }
    }

    #[must_use]
    pub fn more(&self) -> bool { !self.files.is_empty() }

    pub fn batch(&mut self, limit: usize, stop: super::Stop<'_>) -> Vec<ScannedTranscript> {
        let files: Vec<_> = self.files.drain(..limit.min(self.files.len())).collect();
        let threshold = if files.iter().filter(|f| !f.3).count() < 16 { usize::MAX } else { 16 };
        let place = &self.place;
        super::par_map_chunks(&files, threshold, |part| {
            part.iter().take_while(|_| !stop()).map(|(path, size, mtime, cached)| {
                let head = if *cached { HeadResult::default() } else { describe_file(path, *size, place.harness, 0) };
                ScannedTranscript {
                    cached: *cached, head, path: path.to_string_lossy().into_owned(), size: *size,
                    mtime: *mtime, harness: place.harness, provider: place.provider.clone(),
                    config_dir: place.config_dir.clone(),
                }
            }).collect::<Vec<_>>()
        }).into_iter().flatten().collect()
    }
}
