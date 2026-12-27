//! Pass HLS responses through unchanged, retaining only enough to identify
//! explicitly linked playlists. A segment URI never identifies a variant.

use std::sync::{Arc, Mutex};

use cef::*;

const LIMIT: usize = 64 * 1024;
pub const MAX_VARIANTS: usize = 128;

#[derive(Clone, Default)]
pub struct Body(Arc<Mutex<Vec<u8>>>);

impl Body {
    pub fn filter(&self) -> ResponseFilter { Playlist::new(self.clone()) }

    pub fn variants(&self, url: &str) -> Vec<String> {
        let Ok(bytes) = self.0.lock() else { return Vec::new() };
        let Ok(text) = std::str::from_utf8(&bytes) else { return Vec::new() };
        if !text.trim_start_matches('\u{feff}').starts_with("#EXTM3U") || bytes.len() == LIMIT { return Vec::new() }
        let mut stream = false;
        text.lines().filter_map(|line| {
            let line = line.trim();
            if line.is_empty() || (line.starts_with('#') && !line.starts_with("#EXT")) {
                return None;
            }
            if line.starts_with("#EXT-X-STREAM-INF:") {
                stream = true;
                return None;
            }
            if std::mem::take(&mut stream) && !line.starts_with('#') {
                return Some(line);
            }
            let attrs = line.strip_prefix("#EXT-X-MEDIA:")
                .or_else(|| line.strip_prefix("#EXT-X-I-FRAME-STREAM-INF:"))?;
            let uri = attrs.strip_prefix("URI=\"").or_else(|| attrs.split_once(",URI=\"").map(|(_, uri)| uri))?;
            uri.split_once('"').map(|(uri, _)| uri)
        }).take(MAX_VARIANTS).filter_map(|uri| resolve(url, uri)).collect()
    }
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
