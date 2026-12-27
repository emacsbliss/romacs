//! A private session lasts through its last page, including popups.

use std::cell::Cell;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use romacs_browser_proto::{PageEvent, PopupDisposition, Push, Request};
use serde_json::json;

use super::POPUP;
use super::http::{answer, http_response, serve};
use super::runtime::cef;
use super::session::{Session, evaluate_on, scratch, shut, spawn, staged, value_of, viewport};

/// Each fetch of the script gets a new number. Only a cache hit repeats it.
fn site() -> (String, Arc<AtomicBool>) {
    let hits = Cell::new(0);
    let (port, stop) = serve(move |stream| answer(stream, |head| {
        if head.starts_with("GET /stamp.js ") {
            hits.set(hits.get() + 1);
            let headers = "Content-Type: text/javascript\r\nCache-Control: public, max-age=3600\r\n";
            http_response("200 OK", headers, &format!("window.stamp = {}", hits.get()))
        } else {
            let headers = "Content-Type: text/html\r\nCache-Control: no-store\r\n";
            http_response("200 OK", headers, "<!doctype html><script src=/stamp.js></script>")
        }
    }));
    (format!("http://127.0.0.1:{port}/"), stop)
}

fn write(session: &mut Session, page: u64, name: &str) {
    let script = format!("document.cookie = 'id={name}; Path=/'; localStorage.setItem('id', '{name}'); true");
    evaluate_on(session, page, 10, &script);
    assert_eq!(value_of(session, 10), json!(true), "write on page {page}");
}

fn check(session: &mut Session, page: u64, name: Option<&str>, stamp: u32) {
    evaluate_on(session, page, 11, "[document.cookie, localStorage.getItem('id'), window.stamp]");
    let cookie = name.map_or_else(String::new, |id| format!("id={id}"));
    assert_eq!(value_of(session, 11), json!([cookie, name, stamp]), "cookie, storage and cached script on page {page}");
}

fn open_normal(session: &mut Session, page: u64, url: &str) {
    session.send(&Request::Open { page, url: url.into(), viewport: viewport(), hidden: false, load: 1 });
    session.wait_for_load(page, 1);
}

fn private_request(page: u64, url: &str) -> Request {
    Request::OpenPrivate { page, url: url.into(), viewport: viewport(), hidden: false, load: 1 }
}

pub(super) fn open_private(session: &mut Session, page: u64, url: &str) {
    session.send(&private_request(page, url));
    session.wait_for_load(page, 1);
}

fn close_popup_and_reopen(session: &mut Session, page: u64, url: &str) {
    session.send(&Request::Close { page: POPUP });
    session.send(&private_request(page, url));
    let (mut closed, mut loaded) = (false, false);
    session.until("popup closed and new private page loaded", |push| {
        match push {
            Push::Closed { page: POPUP, itself } => {
                assert!(!itself, "{push:?}");
                closed = true;
            }
            Push::Event { page: p, load: 1, event, .. } if *p == page => {
                assert_eq!(*event, PageEvent::LoadFinished, "{push:?}");
                loaded = true;
            }
            _ => {}
        }
        closed && loaded
    });
}

fn close(session: &mut Session, page: u64) {
    session.send(&Request::Close { page });
    session.until("page closed", |push| matches!(push, Push::Closed { page: p, itself: false } if *p == page));
}

fn popup(session: &mut Session, opener: u64, url: &str) {
    evaluate_on(session, opener, 12, "window.open('/', 'child', 'width=400,height=300') !== null");
    let announcement = session.until("popup", |push| matches!(push, Push::PrivatePopupOpened { .. } | Push::PopupOpened { .. }));
    assert_eq!(announcement, Push::PrivatePopupOpened { opener, page: POPUP, url: url.into(), disposition: PopupDisposition::Popup });
    session.wait_for_load(POPUP, 1);
}

#[test]
fn private_session_is_shared_only_until_the_last_popup_closes() {
    let Some(runtime) = cef() else { return };
    let dir = scratch("private-session");
    let (url, stop) = site();
    let (child, mut session) = spawn(&staged(&runtime, &dir.join("staged")), &dir.join("profile"));
    session.until("Ready", |push| matches!(push, Push::Ready { .. }));
    open_normal(&mut session, 1, &url);
    write(&mut session, 1, "normal");
    open_normal(&mut session, 2, &url);
    check(&mut session, 2, Some("normal"), 1);

    open_private(&mut session, 3, &url);
    check(&mut session, 3, None, 2);
    write(&mut session, 3, "private");
    open_private(&mut session, 4, &url);
    check(&mut session, 4, Some("private"), 2);
    check(&mut session, 1, Some("normal"), 1);
    popup(&mut session, 3, &url);
    close(&mut session, 4);
    close(&mut session, 3);
    check(&mut session, POPUP, Some("private"), 2);
    write(&mut session, POPUP, "popup");
    open_private(&mut session, 5, &url);
    check(&mut session, 5, Some("popup"), 2);
    close(&mut session, 5);

    close_popup_and_reopen(&mut session, 6, &url);
    check(&mut session, 6, None, 3);
    check(&mut session, 1, Some("normal"), 1);
    open_normal(&mut session, 7, &url);
    check(&mut session, 7, Some("normal"), 1);
    stop.store(true, Ordering::Release);
    shut(child, session);
}
