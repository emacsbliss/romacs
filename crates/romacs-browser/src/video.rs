//! Video evidence belongs to a document. IO captures hold weak references
//! so responses that outlive their document cannot write into its successor.

use std::collections::BTreeMap;
use std::sync::{Arc, Mutex, Weak};

const MAX_FRAMES: usize = 64;

/// Tuple origin as serialized by CEF (`scheme://host[:port]`).
/// Opaque origins (`"null"`, `data:`, `file:`) cannot match a document.
fn origin(url: &str) -> Option<String> {
    let origin = url::Url::parse(url).ok()?.origin();
    origin.is_tuple().then(|| origin.ascii_serialization())
}

#[derive(Default)]
pub struct Documents<T> {
    main: String,
    bootstrap: Bootstrap<T>,
    entries: BTreeMap<String, Frame<T>>,
}

// While the helper's temporary blank stands, IO can run the first parser's
// main-frame requests before UI sees OnLoadStart (under either the blank's or
// the new main frame's ID). Keep them hidden by initiator origin until the
// first real main document starts, then hand over only its own origin.
#[derive(Default)]
enum Bootstrap<T> {
    #[default]
    Initial,
    Active(BTreeMap<String, Arc<Mutex<T>>>),
    Finished,
}

// The parser can request a resource before UI sees OnLoadStart.
// Keep it invisible until that frame's first commit.
#[derive(Default)]
struct Frame<T> {
    committed: bool,
    data: Arc<Mutex<T>>,
}

impl<T: Default> Documents<T> {
    fn entry(&mut self, id: String) -> Option<&mut Frame<T>> {
        if id.is_empty() || (self.entries.len() >= MAX_FRAMES && !self.entries.contains_key(&id)) {
            return None;
        }
        Some(self.entries.entry(id).or_default())
    }

    /// Only the helper's temporary blank, never a document the user opened.
    pub fn bootstrap(&mut self) {
        if matches!(self.bootstrap, Bootstrap::Initial) {
            self.entries.clear();
            self.bootstrap = Bootstrap::Active(BTreeMap::new());
        }
    }

    pub fn capture(&mut self, id: String, main: bool, initiator: &str) -> Option<Weak<Mutex<T>>> {
        if id.is_empty() { return None }
        if main && let Bootstrap::Active(by_origin) = &mut self.bootstrap {
            // An opaque-origin page (sandboxed, data:) sends "null" as its
            // initiator; its early source is dropped because nothing ties it
            // to the page, even if CEF already names the new main frame.
            let key = origin(initiator)?;
            if by_origin.len() >= MAX_FRAMES && !by_origin.contains_key(&key) {
                return None;
            }
            return Some(Arc::downgrade(by_origin.entry(key).or_default()));
        }
        Some(Arc::downgrade(&self.entry(id)?.data))
    }

    pub fn data(&mut self, id: String) -> Option<&Mutex<T>> {
        Some(&self.entry(id)?.data)
    }

    pub fn commit(&mut self, id: String) -> Option<&Mutex<T>> {
        let entry = self.entry(id)?;
        entry.committed = true;
        Some(&entry.data)
    }

    pub fn start(&mut self, id: String, main: bool, url: &str) {
        let mut pending = self.entries.remove(&id).filter(|frame| !frame.committed).unwrap_or_default();
        if main {
            if let Bootstrap::Active(mut by_origin) = std::mem::replace(&mut self.bootstrap, Bootstrap::Finished) {
                pending.data = origin(url).and_then(|key| by_origin.remove(&key)).unwrap_or_default();
            }
            self.entries.clear();
            self.main.clone_from(&id);
        }
        if let Some(entry) = self.entry(id) {
            *entry = Frame { committed: true, ..pending };
        }
    }

    pub fn detach(&mut self, id: &str) -> Option<impl Iterator<Item = (String, Arc<Mutex<T>>)>> {
        if id != self.main {
            self.entries.remove(id);
            return None;
        }
        self.main.clear();
        Some(self.entries.extract_if(.., |_, entry| entry.committed).map(|(id, entry)| (id, entry.data)))
    }

    #[must_use]
    pub fn current(&self, id: &str) -> bool { !id.is_empty() && id == self.main }

    pub fn visible(&self) -> impl Iterator<Item = (&String, &Mutex<T>)> {
        self.entries.iter().filter(|(_, entry)| entry.committed).map(|(id, entry)| (id, entry.data.as_ref()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const ORIGIN: &str = "https://player.test";

    #[test]
    fn early_request_through_the_temporary_main_frame() {
        let mut pages = Documents::<Vec<&str>>::default();
        let prior = pages.capture("blank".into(), true, ORIGIN).unwrap();
        pages.bootstrap();
        assert!(prior.upgrade().is_none());
        assert!(pages.capture("blank".into(), true, "null").is_none());
        assert!(pages.capture(String::new(), true, ORIGIN).is_none());
        let early = pages.capture("blank".into(), true, ORIGIN).unwrap();
        let child = pages.capture("child".into(), false, ORIGIN).unwrap();
        assert!(!early.ptr_eq(&child));
        let foreign = pages.capture("blank".into(), true, "https://player.test:8443").unwrap();
        let incoming = pages.capture("first".into(), true, ORIGIN).unwrap();
        drop(pages.detach("blank"));
        // IO can also arrive carrying the outgoing ID after detach.
        let racing = pages.capture("blank".into(), true, ORIGIN).unwrap();
        assert_eq!(pages.visible().count(), 0);
        pages.start("first".into(), true, "https://player.test:443/watch");
        assert!(foreign.upgrade().is_none());
        assert!(child.upgrade().is_none());
        early.upgrade().expect("response after commit").lock().unwrap().push("dash");
        assert!(early.ptr_eq(&racing));
        assert!(early.ptr_eq(&incoming));
        let (id, data) = pages.visible().next().unwrap();
        assert_eq!(id, "first");
        assert_eq!(*data.lock().unwrap(), ["dash"]);

        let stale = pages.capture("blank".into(), true, ORIGIN).unwrap();
        assert!(!early.ptr_eq(&stale));
        stale.upgrade().unwrap().lock().unwrap().push("stale");
        pages.bootstrap();
        assert_eq!(pages.visible().count(), 1);
        let late = pages.capture("first".into(), true, ORIGIN).unwrap();
        assert!(late.ptr_eq(&early));
        drop(pages.detach("first"));
        pages.bootstrap();
        let between = pages.capture("first".into(), true, ORIGIN).unwrap();
        between.upgrade().unwrap().lock().unwrap().push("between");
        pages.start("second".into(), true, ORIGIN);
        assert!(late.upgrade().is_none());
        assert!(stale.upgrade().is_none());
        assert!(between.upgrade().is_none());
        assert!(pages.visible().all(|(_, data)| data.lock().unwrap().is_empty()));
    }

    #[test]
    fn opaque_and_bounded_bootstrap_captures() {
        let mut opaque = Documents::<()>::default();
        opaque.bootstrap();
        assert!(opaque.capture("blank".into(), true, "null").is_none());
        assert!(opaque.capture("blank".into(), true, "data:text/html,").is_none());
        let early = opaque.capture("blank".into(), true, ORIGIN).unwrap();
        opaque.start("first".into(), true, "data:text/html,");
        assert!(early.upgrade().is_none());

        let mut bounded = Documents::<Vec<&str>>::default();
        bounded.bootstrap();
        let kept: Vec<_> = (0..MAX_FRAMES)
            .map(|i| bounded.capture("blank".into(), true, &format!("https://host-{i}.test")).unwrap())
            .collect();
        let same = bounded.capture("blank".into(), true, "https://host-0.test:443").unwrap();
        assert!(kept[0].ptr_eq(&same));
        assert!(bounded.capture("blank".into(), true, "https://overflow.test").is_none());
        bounded.start("first".into(), true, "https://host-0.test/watch");
        assert!(kept[0].upgrade().is_some());
        assert!(kept[1..].iter().all(|w| w.upgrade().is_none()));
    }
}
