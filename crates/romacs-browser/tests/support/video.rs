//! Loopback playback and document lifetime, including a manifest fetched by an embed.

use std::sync::atomic::Ordering;
use std::time::Instant;

use romacs_browser_proto::{Push, Request};
use serde_json::{Value, json};

use super::http::{http_response, http_serve};
use super::session::{BOUND, Session, scratch, shut, spawn, staged, viewport};
use super::{private, runtime};

const PLAYER: &str = r#"<video muted loop id="v"></video><script>
async function prepare() {
    await top.preload;
    await Promise.all(['list', 'child.m3u8', 'missing.mpd', 'chunk.webm']
        .map(url => fetch(url).then(r => r.text())));
    const canvas = document.createElement('canvas');
    const recorder = new MediaRecorder(canvas.captureStream(), {mimeType:'video/webm;codecs=vp8'});
    recorder.ondataavailable = e => {
        v.src = URL.createObjectURL(e.data);
        v.onloadeddata = () => {
            v.dispatchEvent(new Event('playing'));
            top.document.title = 'ready';
        };
    };
    recorder.start();
    canvas.getContext('2d').fillRect(0,0,50,50);
    recorder.stream.getVideoTracks()[0].requestFrame();
    recorder.onstart = () => recorder.stop();
}
prepare();
</script>"#;

fn respond(head: &str) -> String {
    let (mime, body) = match head.split_whitespace().nth(1) {
        Some("/") => ("text/html", "<script>window.preload = fetch('top.mpd').then(r => r.text())</script><iframe src=/player></iframe>"),
        Some("/player") => ("text/html", PLAYER),
        Some("/top.mpd") => ("application/dash+xml", "<MPD/>"),
        Some("/list") => ("application/vnd.apple.mpegurl", "#EXTM3U\n#EXT-X-STREAM-INF:BANDWIDTH=200000\nchild.m3u8\n"),
        Some("/child.m3u8") => ("text/plain", "#EXTM3U\n#EXTINF:2,\nchunk.webm\n"),
        Some("/chunk.webm") => ("video/webm", "segment"),
        Some("/blank") => ("text/html", "<p>done"),
        _ => return http_response("404 Not Found", "", ""),
    };
    http_response("200 OK", &format!("Content-Type: {mime}\r\n"), body)
}

fn snapshot(session: &mut Session, page: u64) -> Option<Value> {
    session.send(&Request::Call { page, request: 91, method: "Romacs.video.sources".into(), params: "{}".into() });
    let deadline = Instant::now() + BOUND;
    loop {
        let record = session.record(deadline).expect("snapshot reply");
        if let Ok(Some(Push::Reply { request: 91, ok, result })) = Push::decode(record.kind, &record.payload) {
            return ok.then(|| serde_json::from_str(&result).expect("video JSON"));
        }
    }
}

fn wait_for(session: &mut Session, predicate: impl Fn(&Value) -> bool) -> Value {
    let deadline = Instant::now() + BOUND;
    loop {
        let value = snapshot(session, 1).expect("video snapshot supported");
        if predicate(&value) { return value }
        assert!(Instant::now() < deadline, "video state transition");
    }
}

#[test]
fn video_snapshot_tracks_embed_playback_only_in_the_current_document() {
    let Some(runtime) = runtime::cef() else { return };
    let dir = scratch("video");
    let (child, mut session) = spawn(&staged(&runtime, &dir.join("staged")), &dir.join("profile"));
    let (url, stop) = http_serve(respond);
    session.send(&Request::Open { page: 1, url: url.clone(), viewport: viewport(), hidden: false, load: 1 });
    session.until("generated video", |push| matches!(push, Push::State { state, .. } if state.title == "ready"));
    let preload = snapshot(&mut session, 1).expect("video snapshot supported");
    assert!(preload["url"] == url);
    assert_eq!(preload["playing"], json!([]));
    let sources = preload["sources"].as_array().expect("sources");
    assert_eq!(sources.len(), 2);
    let sources: Vec<_> = sources.iter().filter(|s| s["kind"] == "hls").collect();
    assert_eq!(sources.len(), 1);
    assert!(sources[0]["url"] == format!("{url}list") && sources[0]["kind"] == "hls");
    session.evaluate(2, "frames[0].v.play(); true");
    let playing = wait_for(&mut session, |v| v["playing"][0]["url"].as_str().is_some_and(|s| s.starts_with("blob:")));
    assert!(playing["playing"][0]["frame"] == sources[0]["frame"] && sources[0]["frame"].is_string());
    session.evaluate(3, "((v) => { v.remove(); v.pause() })(frames[0].v); true");
    wait_for(&mut session, |v| v["playing"] == json!([]));
    session.evaluate(4, "document.querySelector('iframe').remove(); true");
    wait_for(&mut session, |v| v["sources"].as_array().is_some_and(|s| s.len() == 1));
    session.send(&Request::Navigate { page: 1, url: format!("{url}blank"), load: 2 });
    session.wait_for_load(1, 2);
    let next = snapshot(&mut session, 1).expect("next document");
    assert_ne!(next["document"], preload["document"]);
    assert!(next["playing"] == json!([]) && next["sources"] == json!([]));
    private::open_private(&mut session, 2, &url);
    assert!(snapshot(&mut session, 2).is_none());
    stop.store(true, Ordering::Release);
    shut(child, session);
}
