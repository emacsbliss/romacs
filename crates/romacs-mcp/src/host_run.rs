//! What a host's run is called: its own id, and the harness it runs.

use super::{Config, Json};
use std::time::{SystemTime, UNIX_EPOCH};

pub(super) fn host_run_id() -> String {
    let nanos = SystemTime::now().duration_since(UNIX_EPOCH).map_or(0, |d| d.as_nanos());
    format!("{}-{nanos}", std::process::id())
}

pub(super) fn resolve_harness(config: &Config) -> String {
    if let Some(h) = config.note.as_ref().and_then(|n| n.get("harness")).and_then(Json::as_str) {
        return h.to_owned();
    }
    if let Ok(text) = std::fs::read_to_string(config.dir.join("manifest.json"))
        && let Ok(doc) = serde_json::from_str::<Json>(&text)
        && let Some(h) = doc.get("harness").and_then(Json::as_str)
    {
        return h.to_owned();
    }
    "claude".to_owned()
}
