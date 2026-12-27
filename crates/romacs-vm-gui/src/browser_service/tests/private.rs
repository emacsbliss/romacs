//! Private browsing must never fall back to an ordinary page on older helpers.
use super::*;

fn waiting() -> (Service, Receiver<Job>) {
    let mut service = Service::new(Arc::new(|| {}));
    let (jobs, queue) = std::sync::mpsc::channel();
    service.jobs = Some(Arc::new(jobs));
    (service, queue)
}

fn negotiate(shared: &Shared, owned: &Mutex<Owned>, version: u16) {
    let mut owned = lock(owned);
    let Link::Starting(queued) = &mut owned.link else { panic!("expected a starting helper") };
    admit(shared, queued, version);
}

#[test]
fn legacy_start_refuses_only_private_pages_and_wakes_their_waiters() {
    let (mut service, _jobs) = waiting();
    let private = BrowserOpen { private: true, ..open() };
    let page = service.open(&private).unwrap();
    let configure = service.call(page, "Romacs.adblock.configure", "{}").unwrap();
    let normal = service.open(&open()).unwrap();
    let closed = service.open(&private).unwrap();
    service.close(closed).unwrap();
    service.navigate(page, "https://private.example/").unwrap();
    let watch = service.watch(page).unwrap();
    let call = service.call(page, "Runtime.enable", "{}").unwrap();
    let other = service.call(normal, "Runtime.enable", "{}").unwrap();

    negotiate(&service.shared, &service.owned, proto::WATCHED_VERSION);
    let sent = watched::queued(&service.owned);
    assert!(matches!(&sent[..], [Request::Call { request, .. }, Request::Open { page: 2, .. }, Request::Call { page: 2, .. }]
                     if *request == configure.id), "{sent:?}");
    assert_eq!(service.take_reply(configure.id), None);
    service.shared.mirror().apply(proto::Push::Reply { request: configure.id, ok: true, result: "{}".into() });
    assert_eq!(service.take_reply(configure.id), Some(Ok("{}".into())));
    assert!(service.pending_flag().load(Ordering::Acquire));
    let events = service.take_events();
    assert!(events.iter().any(|e| e.page == page && e.kind == BrowserEventKind::StartFailed && e.message.as_deref().is_some_and(|s| s.contains("private"))));
    assert!(events.iter().all(|e| e.page != normal));
    assert!(service.page_state(closed).is_err());
    assert_eq!(service.settled(page), Ok(true));
    let state = service.page_state(page).unwrap();
    assert!(state.dead && !state.loading);
    for fd in [&watch.ready, &call.ready] { assert!(rustix::io::read(fd, &mut [0_u8; 8]).is_ok()); }
    assert!(matches!(service.take_reply(call.id), Some(Err(BrowserCallError::Failed(_)))));
    assert_eq!(service.take_reply(other.id), None);
    assert_eq!(service.settled(normal), Ok(false));
    assert!(service.call(page, "Runtime.enable", "{}").is_err());
    assert!(service.navigate(page, "about:blank").is_err());
    service.close(page).unwrap();
    assert!(service.page_state(page).is_err());
}

#[test]
fn private_open_refused_on_an_existing_v8_connection_keeps_regular_pages_working() {
    let (_temp, dir, cef) = scratch("private-v8");
    std::fs::write(cef.join("STUB-VERSION"), "8").unwrap();
    let mut svc = service(&dir, None);
    let private = BrowserOpen { private: true, cef_path: vec![cef], helper: Some(STUB.into()), ..open() };
    let refused = svc.open(&private).unwrap();
    let first = svc.open(&open()).unwrap();
    let events = events_until(&mut svc, |e| e.page == first && e.kind == BrowserEventKind::LoadFinished);
    let status = svc.status();
    assert!(status.running && svc.settled(first) == Ok(true), "{status:?}");
    assert!(events.iter().any(|e| e.page == refused && e.kind == BrowserEventKind::StartFailed), "{events:?}");
    // The opening hook may run after the refusal. Only the helper itself
    // can return the stub's unknown-method reply.
    let response = answered(&mut svc, refused, "Romacs.adblock.configure", "{}").unwrap_err();
    assert!(response.contains("Romacs.adblock.configure' wasn't found"), "{response}");
    svc.close(refused).unwrap();
    let error = svc.open(&private).expect_err("v8 lacks private contexts");
    assert!(error.contains("private") && error.contains("v8"), "{error}");
    assert_eq!(svc.status().pages, 1);
    let next = svc.open(&open()).unwrap();
    for page in [first, next] {
        assert!(answered(&mut svc, page, "Runtime.evaluate", r#"{"expression":"1+1"}"#).is_ok());
    }
    assert_eq!(svc.status().generation, status.generation);
}

#[test]
fn private_open_and_popup_cross_the_lisp_boundary() {
    let (service, _jobs) = waiting();
    let (shared, owned) = (service.shared.clone(), service.owned.clone());
    let mut vm = romacs_vm::Vm::new();
    vm.set_browser_host(Some(Box::new(service)));
    vm.eval_source(r#"(romacs-browser--open "about:blank" 20 30 1 nil nil)"#).unwrap();
    vm.eval_source(r#"(romacs-browser--open "about:blank" 20 30 1 t nil t)"#).unwrap();
    negotiate(&shared, &owned, proto::PRIVATE_VERSION);
    assert!(matches!(&watched::queued(&owned)[..], [Request::Open { page: 1, .. }, Request::OpenPrivate { page: 2, hidden: true, .. }]));
    shared.mirror().apply(proto::Push::PrivatePopupOpened {
        opener: 2, page: proto::POPUP_BASE + 1, url: "about:blank".into(), disposition: proto::PopupDisposition::BackgroundTab,
    });
    let event = "(let ((e (car (romacs-browser--take-events))))
                   (and (= (car e) 2) (eq (car (cdr e)) 'popup)
                        (eq (plist-get (cdr (cdr e)) :disposition) 'background-tab)
                        (eq (plist-get (cdr (cdr e)) :private) t)))";
    assert!(vm.eval_source(event).unwrap().is_t());
}
