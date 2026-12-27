//! Pass HLS responses through unchanged, retaining only enough to identify
//! explicitly linked playlists. A segment URI never identifies a variant.

use std::collections::BTreeSet;
use std::sync::{Arc, Mutex};

use cef::*;

const LIMIT: usize = 64 * 1024;
pub const MAX_LINKS: usize = 128;

// Independent budgets keep long media playlists from hiding master links.
#[derive(Default)]
pub struct Links {
    pub variants: BTreeSet<String>,
    pub segments: BTreeSet<String>,
}

#[derive(Clone, Default)]
pub struct Body(Arc<Mutex<Vec<u8>>>);

impl Body {
    pub fn filter(&self) -> ResponseFilter { Playlist::new(self.clone()) }

    pub fn links(&self, url: &str) -> Links {
        let mut links = Links::default();
        let Ok(bytes) = self.0.lock() else { return links };
        let Ok(text) = std::str::from_utf8(&bytes) else { return links };
        if !text.trim_start_matches('\u{feff}').starts_with("#EXTM3U") || bytes.len() == LIMIT { return links }
        let mut stream = false;
        for line in text.lines().map(str::trim) {
            if line.is_empty() || (line.starts_with('#') && !line.starts_with("#EXT")) {
                continue;
            }
            let variant = std::mem::take(&mut stream);
            let (target, uri) = match line.split_once(':') {
                Some(("#EXT-X-STREAM-INF", _)) => {
                    stream = true;
                    continue;
                }
                Some(("#EXT-X-MEDIA" | "#EXT-X-I-FRAME-STREAM-INF", attrs)) => (&mut links.variants, attribute(attrs)),
                Some(("#EXT-X-MAP", attrs)) => (&mut links.segments, attribute(attrs)),
                _ if line.starts_with('#') => continue,
                _ if variant => (&mut links.variants, Some(line)),
                _ if line.split(['?', '#']).next().is_some_and(super::media_file) => (&mut links.segments, Some(line)),
                _ => continue,
            };
            if target.len() < MAX_LINKS && let Some(url) = uri.and_then(|uri| resolve(url, uri)) {
                target.insert(url);
            }
        }
        links
    }
}

fn attribute(attrs: &str) -> Option<&str> {
    let uri = attrs.strip_prefix("URI=\"").or_else(|| attrs.split_once(",URI=\"").map(|(_, uri)| uri))?;
    uri.split_once('"').map(|(uri, _)| uri)
}

fn resolve(base: &str, uri: &str) -> Option<String> {
    if uri.is_empty() || uri.len() > super::MAX_URL { return None }
    let mut resolved = CefString::from("");
    let ok = cef::resolve_url(Some(&CefString::from(base)), Some(&CefString::from(uri)), Some(&mut resolved));
    let url = resolved.to_string();
    (ok != 0 && url != base && super::web(&url)).then_some(url)
}

wrap_response_filter! {
    struct Playlist { body: Body }
    impl ResponseFilter {
        fn init_filter(&self) -> i32 { 1 }
        fn filter(&self, input: Option<&mut Vec<u8>>, read: Option<&mut usize>,
                  output: Option<&mut Vec<u8>>, written: Option<&mut usize>) -> ResponseFilterStatus {
            let (Some(read), Some(written)) = (read, written) else { return ResponseFilterStatus::ERROR };
            *read = 0;
            *written = 0;
            let Some(input) = input else { return ResponseFilterStatus::DONE };
            let Some(output) = output else { return ResponseFilterStatus::ERROR };
            let n = input.len().min(output.len());
            output[..n].copy_from_slice(&input[..n]);
            *read = n;
            *written = n;
            if let Ok(mut bytes) = self.body.0.lock() {
                let keep = n.min(LIMIT - bytes.len());
                bytes.extend_from_slice(&input[..keep]);
            }
            if n < input.len() { ResponseFilterStatus::NEED_MORE_DATA } else { ResponseFilterStatus::DONE }
        }
    }
}
