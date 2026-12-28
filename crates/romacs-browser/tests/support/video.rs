//! Loopback playback and document lifetime, including a manifest fetched by an embed.

use std::fmt::Write;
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
    const text = await (await fetch('list')).text();
    if (!text.endsWith('child.m3u8\n')) throw Error('truncated playlist');
    await Promise.all(['audio.m3u8', 'child.m3u8', 'missing.mpd', 'chunk.webm']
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
    let (mime, body) = match head.split_whitespace().nth(1).and_then(|path| path.split('?').next()) {
        Some("/") => ("text/html", "<script>window.preload = fetch('top.mpd').then(r => r.text())</script><iframe src=/player></iframe>"),
        Some("/player") => ("text/html", PLAYER),
        Some("/top.mpd") => ("application/dash+xml", "<MPD/>"),
        Some("/list") => {
            let body = format!("#EXTM3U\n#EXT-X-MEDIA:URI=\"audio.m3u8\",TYPE=AUDIO\n#EXT-X-STREAM-INF:BANDWIDTH=200000\n\n#{}\nchild.m3u8\n", "x".repeat(48000));
            return http_response("200 OK", "Content-Type: application/vnd.apple.mpegurl\r\n", &body);
        }
        Some("/audio.m3u8") => ("text/plain", "#EXTM3U\n"),
        Some("/child.m3u8") => ("text/plain", "#EXTM3U\n#EXT-X-MAP:URI=\"header.mp4\"\n#EXTINF:2,\nvideo_0001.mp4\n"),
        Some("/late.m3u8") => {
            let mut body = String::from("#EXTM3U\n#EXT-X-TARGETDURATION:4\n");
            for i in 1..=150 {
                writeln!(body, "#EXTINF:4,\nvideo_{i:04}.mp4").expect("playlist");
            }
            return http_response("200 OK", "Content-Type: application/vnd.apple.mpegurl\r\n", &body);
        }
        Some("/large.m3u8") => {
            let body = format!("#EXTM3U\n{}#EXTINF:4,\nvideo_0150.mp4\n", "#padding\n".repeat(8192));
            return http_response("200 OK", "Content-Type: application/vnd.apple.mpegurl\r\n", &body);
        }
        Some("/empty.m3u8") => ("application/vnd.apple.mpegurl", ""),
        Some("/header.mp4" | "/video_0001.mp4" | "/video_0150.mp4") => ("video/mp4", "segment"),
        Some("/file.webm" | "/chunk.webm") => ("video/webm", "segment"),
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
    assert!(preload["players"] == json!([]));
    let sources = preload["sources"].as_array().expect("sources");
    assert_eq!(sources.len(), 2);
    let sources: Vec<_> = sources.iter().filter(|s| s["kind"] == "hls").collect();
    assert_eq!(sources.len(), 1);
    assert!(sources[0]["url"] == format!("{url}list") && sources[0]["kind"] == "hls");
    session.evaluate(2, "frames[0].v.play(); true");
    let playing = wait_for(&mut session, |v| v["playing"][0]["url"].as_str().is_some_and(|s| s.starts_with("blob:")));
    assert!(playing["playing"][0]["frame"] == sources[0]["frame"] && sources[0]["frame"].is_string());
    let video = &playing["playing"][0];
    assert!(video["main"] == false && video["frameUrl"] == format!("{url}player"));
    assert!(video["locationChanged"] != true);
    session.evaluate(5, "frames[0].history.replaceState(null, '', '/watch'); true");
    let changed = snapshot(&mut session, 1).expect("same-document navigation");
    assert!(changed["playing"][0]["frameUrl"] == format!("{url}watch"));
    assert!(changed["playing"][0]["locationChanged"] == true);
    session.evaluate(6, "frames[0].v.pause(); true");
    wait_for(&mut session, |v| v["playing"] == json!([]));
    session.evaluate(7, "frames[0].v.play(); true");
    let resumed = wait_for(&mut session, |v| v["playing"][0]["url"] == video["url"]);
    assert!(resumed["playing"][0]["locationChanged"] == true);
    session.evaluate(3, "((v) => { v.remove(); v.pause() })(frames[0].v); true");
    let paused = wait_for(&mut session, |v| v["playing"] == json!([]));
    assert!(paused["players"] == json!([{ "frame": video["frame"], "frameUrl": format!("{url}watch") }]));
    session.evaluate(4, "document.querySelector('iframe').remove(); true");
    let removed = wait_for(&mut session, |v| v["sources"].as_array().is_some_and(|s| s.len() == 1));
    assert!(removed["players"] == json!([]));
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

#[test]
fn video_snapshot_isolates_a_player_from_a_noisy_iframe() {
    let Some(runtime) = runtime::cef() else { return };
    let dir = scratch("video-frames");
    let (child, mut session) = spawn(&staged(&runtime, &dir.join("staged")), &dir.join("profile"));
    let (url, stop) = http_serve(respond);
    session.send(&Request::Open { page: 1, url: format!("{url}blank"), viewport: viewport(), hidden: false, load: 1 });
    session.wait_for_load(1, 1);
    session.evaluate(1, r"
        const noisy = document.createElement('iframe');
        noisy.src = 'blank';
        noisy.onload = async () => {
            for (const name of ['header.mp4', 'child.m3u8', 'video_0001.mp4', 'file.webm'])
                await (await fetch(name)).text();
            document.title = 'ready';
        };
        document.body.appendChild(noisy); true");
    session.until("player fetch", |push| matches!(push, Push::State { state, .. } if state.title == "ready"));
    // The renderer can set the title before CEF reports the last completed request.
    let first = wait_for(&mut session, |v| v["sources"].as_array().is_some_and(|s| s.len() == 2));
    for list in ["late", "large", "empty"] {
        session.evaluate(3, &format!(r"
            noisy.onload = () => noisy.contentWindow.eval(`(async () => {{
                for (const name of ['file.webm', '{list}.m3u8', 'video_0150.mp4'])
                    await (await fetch(name)).text();
                top.document.title = '{list}';
            }})()`);
            noisy.src = 'blank?{list}'; true"));
        session.until("late segment", |push| matches!(push, Push::State { state, .. } if state.title == list));
        let late = snapshot(&mut session, 1).expect("late playlist");
        let rows = late["sources"].as_array().expect("sources");
        assert_eq!(rows.len(), 3, "{list}");
        assert!(rows.iter().any(|s| s["url"] == format!("{url}{list}.m3u8") && s["kind"] == "hls"));
        assert!(rows.iter().any(|s| s["url"] == format!("{url}file.webm") && s["kind"] == "video"));
    }
    session.evaluate(2, r"
        noisy.contentWindow.eval(`Promise.all(Array.from({length: 35}, (_, i) => fetch('top.mpd?' + i).then(r=>r.text())))
            .then(()=>top.document.title='done')`); true");
    session.until("noisy frame", |push| matches!(push, Push::State { state, .. } if state.title == "done"));
    let next = snapshot(&mut session, 1).expect("healthy player still available");
    let sources = first["sources"].as_array().expect("sources");
    assert_eq!(sources.len(), 2);
    assert!(sources.iter().any(|s| s["url"] == format!("{url}child.m3u8") && s["kind"] == "hls"));
    assert!(sources.iter().any(|s| s["url"] == format!("{url}file.webm") && s["kind"] == "video"));
    assert!(next == first);
    stop.store(true, Ordering::Release);
    shut(child, session);
}
