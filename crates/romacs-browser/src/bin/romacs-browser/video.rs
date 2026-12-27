//! Per-document video evidence. UI callbacks replace frame entries at commit.
//! IO requests keep weak references, so late responses cannot reach a new document.

use std::collections::{BTreeMap, BTreeSet};
use std::sync::{Arc, Mutex, OnceLock, Weak};

use cef::*;
use romacs_browser_proto::Push;
use serde_json::json;

use crate::state::{self, Life, Profile};

mod playlist;

const MAX_URL: usize = 8192;
const MAX_FRAMES: usize = 64;
const MAX_ITEMS: usize = 32;

#[derive(Default)]
pub struct Documents {
    pub epoch: u64,
    pub frames: Frames,
}

#[derive(Clone, Default)]
pub struct Frames(Arc<Mutex<BTreeMap<String, FrameEvidence>>>);

// On IO the parser can request a resource before UI has seen OnLoadStart.
// Keep it invisible until that frame's first commit.
#[derive(Default)]
struct FrameEvidence {
    committed: bool,
    data: Arc<Mutex<Evidence>>,
}

#[derive(Default)]
struct Evidence {
    sources: BTreeMap<String, &'static str>,
    variants: BTreeSet<String>,
    playing: BTreeMap<i32, String>,
    overflow: bool,
}

#[derive(Clone)]
pub struct Capture {
    evidence: Weak<Mutex<Evidence>>,
    manifest: OnceLock<Manifest>,
}

#[derive(Clone)]
struct Manifest {
    url: String,
    hls: Option<playlist::Body>,
}

fn identifier(frame: &Frame) -> String {
    CefString::from(&frame.identifier()).to_string()
}

impl Frames {
    pub fn clear(&self) {
        if let Ok(mut frames) = self.0.lock() { frames.clear(); }
    }

    pub fn start(&self, frame: &Frame) {
        let main = frame.is_main() != 0;
        let id = identifier(frame);
        let mut frames = self.0.lock().unwrap_or_else(std::sync::PoisonError::into_inner);
        let pending = frames.remove(&id).filter(|frame| !frame.committed).unwrap_or_default();
        if main { frames.clear(); }
        if !id.is_empty() && frames.len() < MAX_FRAMES {
            frames.insert(id, FrameEvidence { committed: true, ..pending });
        }
    }

    pub fn capture(&self, frame: &Frame) -> Option<Capture> {
        let id = identifier(frame);
        let mut frames = self.0.lock().ok()?;
        if id.is_empty() || (frames.len() == MAX_FRAMES && !frames.contains_key(&id)) { return None }
        let frame = frames.entry(id).or_default();
        Some(Capture { evidence: Arc::downgrade(&frame.data), manifest: OnceLock::new() })
    }

    pub fn playback(&self, frame: &Frame, args: &ListValue) {
        let id = identifier(frame);
        let player = args.int(0);
        let url = CefString::from(&args.string(1)).to_string();
        let Some(evidence) = self.0.lock().ok().and_then(|frames| frames.get(&id).map(|frame| Arc::clone(&frame.data))) else { return };
        let Ok(mut evidence) = evidence.lock() else { return };
        evidence.playing.remove(&player);
        if web(&url) || url.strip_prefix("blob:").is_some_and(web) {
            if evidence.playing.len() == MAX_ITEMS {
                evidence.overflow = true;
            } else {
                evidence.playing.insert(player, url);
            }
        }
    }

    fn snapshot(&self, url: &str, document: u64) -> Option<String> {
        let mut sources = Vec::new();
        let mut playing = Vec::new();
        let frames = self.0.lock().ok()?;
        for (frame, evidence) in frames.iter() {
            if !evidence.committed { continue }
            let evidence = evidence.data.lock().ok()?;
            if evidence.overflow { return None }
            for (url, kind) in &evidence.sources {
                if *kind != "hls" || !evidence.variants.contains(url) {
                    sources.push(json!({ "frame": frame, "url": url, "kind": kind }));
                }
            }
            for url in evidence.playing.values().collect::<BTreeSet<_>>() {
                playing.push(json!({ "frame": frame, "url": url }));
            }
            if sources.len() + playing.len() > MAX_ITEMS * 2 { return None }
        }
        drop(frames);
        Some(json!({ "url": url, "document": document, "sources": sources, "playing": playing }).to_string())
    }
}

pub fn reply(page: u64, request: u64) {
    state::with(|helper| {
        let result = helper.pages.get(&page)
            .filter(|entry| matches!(entry.life, Life::Open(Profile::Normal)) && web(&entry.state.url))
            .and_then(|entry| entry.video.frames.snapshot(&entry.state.url, entry.video.epoch));
        helper.push(&Push::Reply {
            request, ok: result.is_some(), result: result.unwrap_or_else(|| "Video sources unavailable".into()),
        });
    });
}

wrap_frame_handler! {
    pub struct Lifetime { frames: Frames }
    impl FrameHandler {
        fn on_frame_detached(&self, _browser: Option<&mut Browser>, frame: Option<&mut Frame>) {
            if let Some(frame) = frame {
                let id = identifier(frame);
                if let Ok(mut frames) = self.frames.0.lock() { frames.remove(&id); }
            }
        }
    }
}

// Chromium supplies canonical URLs. Never return userinfo or arbitrary schemes.
fn web(url: &str) -> bool {
    url.len() <= MAX_URL && url.strip_prefix("https://").or_else(|| url.strip_prefix("http://"))
        .and_then(|rest| rest.split(['/', '?', '#']).next())
        .is_some_and(|authority| !authority.is_empty() && !authority.contains('@'))
}

fn candidate(request: &Request, response: &Response) -> Option<(String, &'static str)> {
    if !(200..300).contains(&response.status()) { return None }
    let url = CefString::from(&request.url()).to_string();
    if !web(&url) || CefString::from(&request.method()).to_string() != "GET" { return None }
    let ext = url.split(['?', '#']).next()?.rsplit('.').next()?.to_ascii_lowercase();
    let mime = CefString::from(&response.mime_type()).to_string().to_ascii_lowercase();
    let kind = match mime.as_str() {
        "application/vnd.apple.mpegurl" | "application/x-mpegurl" | "audio/mpegurl" | "audio/x-mpegurl" => "hls",
        "application/dash+xml" => "dash",
        _ if ext == "m3u8" => "hls",
        _ if ext == "mpd" => "dash",
        _ if request.resource_type() == ResourceType::MEDIA
            && !matches!(ext.as_str(), "m4s" | "ts" | "m4a" | "cmfv" | "cmfa")
            && (mime.starts_with("video/") && mime != "video/mp2t" || matches!(ext.as_str(), "mp4" | "webm" | "mov" | "ogv")) => "video",
        _ => return None,
    };
    Some((url, kind))
}

impl Capture {
    pub fn filter(&self, request: &Request, response: &Response) -> Option<ResponseFilter> {
        let (url, kind) = candidate(request, response)?;
        // A seek can cancel a successful media range before completion.
        if kind == "video" {
            self.record(url, kind, Vec::new());
            return None;
        }
        let manifest = self.manifest.get_or_init(|| Manifest {
            url, hls: (kind == "hls").then(playlist::Body::default),
        });
        manifest.hls.as_ref().map(playlist::Body::filter)
    }

    pub fn complete(&self) {
        let Some(Manifest { url, hls }) = self.manifest.get() else { return };
        match hls {
            Some(body) => self.record(url.clone(), "hls", body.variants(url)),
            None => self.record(url.clone(), "dash", Vec::new()),
        }
    }

    fn record(&self, url: String, kind: &'static str, variants: Vec<String>) {
        let Some(target) = self.evidence.upgrade() else { return };
        let Ok(mut evidence) = target.lock() else { return };
        if evidence.sources.len() == MAX_ITEMS && !evidence.sources.contains_key(&url) {
            evidence.overflow = true;
            return;
        }
        evidence.sources.insert(url, kind);
        for variant in variants {
            if evidence.variants.len() == MAX_ITEMS { break }
            evidence.variants.insert(variant);
        }
    }
}
