//! Pass HLS responses through unchanged, retaining only enough to identify
//! explicitly linked playlists. A segment URI never identifies a variant.

use std::sync::{Arc, Mutex};

use cef::*;

const LIMIT: usize = 64 * 1024;

#[derive(Clone, Default)]
pub struct Body(Arc<Mutex<Vec<u8>>>);

impl Body {
    pub fn filter(&self) -> ResponseFilter { Playlist::new(self.clone()) }

    pub fn variants(&self, url: &str) -> Vec<String> {
        let Ok(bytes) = self.0.lock() else { return Vec::new() };
        let Ok(text) = std::str::from_utf8(&bytes) else { return Vec::new() };
        if !text.starts_with("#EXTM3U") || bytes.len() == LIMIT { return Vec::new() }
        let mut stream = false;
        text.lines().filter_map(|line| {
            let line = line.trim();
            if line.starts_with("#EXT-X-STREAM-INF:") {
                stream = true;
                return None;
            }
            if std::mem::take(&mut stream) && !line.starts_with('#') {
                return Some(line);
            }
            if line.starts_with("#EXT-X-MEDIA:") || line.starts_with("#EXT-X-I-FRAME-STREAM-INF:") {
                return line.split_once(",URI=\"")?.1.split_once('"').map(|(uri, _)| uri);
            }
            None
        }).take(super::MAX_ITEMS).filter_map(|uri| resolve(url, uri)).collect()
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
            let (Some(input), Some(read), Some(output), Some(written)) = (input, read, output, written) else {
                return ResponseFilterStatus::DONE;
            };
            let n = input.len().min(output.len());
            output[..n].copy_from_slice(&input[..n]);
            *read = n;
            *written = n;
            if let Ok(mut bytes) = self.body.0.lock() {
                let keep = n.min(LIMIT - bytes.len());
                bytes.extend_from_slice(&input[..keep]);
            }
            ResponseFilterStatus::DONE
        }
    }
}
