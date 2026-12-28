//! Video evidence belongs to a document. IO captures hold weak references
//! so responses that outlive their document cannot write into its successor.

use std::collections::BTreeMap;
use std::sync::{Arc, Mutex, Weak};

const MAX_FRAMES: usize = 64;

#[derive(Default)]
pub struct Documents<T> {
    main: String,
    bootstrap: Option<Bootstrap>,
    entries: BTreeMap<String, Frame<T>>,
}

struct Bootstrap {
    blank: String,
    incoming: Option<String>,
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
    pub fn bootstrap(&mut self, id: String) {
        if self.main.is_empty() && !id.is_empty() {
            self.entries.remove(&id);
            self.bootstrap = Some(Bootstrap { blank: id, incoming: None });
        }
    }

    /// The new parser can start on IO while CEF still supplies the blank's
    /// frame ID. On UI, CEF detaches that frame before naming its successor.
    pub fn replace(&mut self, old: &str, new: String) {
        let Some(bootstrap) = self.bootstrap.take() else { return };
        if bootstrap.blank != old || bootstrap.incoming.is_some_and(|id| id != new) {
            self.entries.remove(&bootstrap.blank);
            return;
        }
        // Keep both IDs until start drops the blank. An IO callback may
        // still be carrying its ID when this UI callback returns.
        if let Some(pending) = self.entry(bootstrap.blank).map(|frame| Arc::clone(&frame.data))
            && let Some(target) = self.entry(new)
        {
            target.data = pending;
        }
    }

    pub fn capture(&mut self, mut id: String, main: bool) -> Option<Weak<Mutex<T>>> {
        // IO can see both IDs before OnMainFrameChanged. Keep those requests
        // together but invisible until CEF confirms the exact pair above.
        if main && !id.is_empty() && let Some(boot) = &mut self.bootstrap
            && id != boot.blank && *boot.incoming.get_or_insert_with(|| id.clone()) == id
        {
            id.clone_from(&boot.blank);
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

    pub fn start(&mut self, id: String, main: bool) {
        // Without a swap, a distinct provisional ID was never confirmed.
        if main && let Some(boot) = self.bootstrap.take() && boot.incoming.is_some() {
            self.entries.remove(&boot.blank);
        }
        let pending = self.entries.remove(&id).filter(|frame| !frame.committed).unwrap_or_default();
        if main {
            self.entries.clear();
            self.main.clone_from(&id);
        }
        if let Some(entry) = self.entry(id) {
            *entry = Frame { committed: true, ..pending };
        }
    }

    pub fn detach(&mut self, id: &str) -> Option<impl Iterator<Item = (String, Arc<Mutex<T>>)>> {
        if id != self.main {
            if self.bootstrap.as_ref().is_none_or(|boot| boot.blank != id) { self.entries.remove(id); }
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

    #[test]
    fn early_request_through_the_temporary_main_frame() {
        let mut pages = Documents::<Vec<&str>>::default();
        pages.bootstrap("blank".into());
        let early = pages.capture("blank".into(), true).unwrap();
        let incoming = pages.capture("first".into(), true).unwrap();
        drop(pages.detach("blank"));
        pages.replace("blank", "first".into());
        // IO can also arrive carrying the outgoing ID after the UI swap.
        let racing = pages.capture("blank".into(), true).unwrap();
        assert_eq!(pages.visible().count(), 0);
        pages.start("first".into(), true);
        early.upgrade().expect("response after commit").lock().unwrap().push("dash");
        assert!(early.ptr_eq(&racing));
        assert!(early.ptr_eq(&incoming));
        let (id, data) = pages.visible().next().unwrap();
        assert_eq!(id, "first");
        assert_eq!(*data.lock().unwrap(), ["dash"]);

        let late = pages.capture("first".into(), true).unwrap();
        drop(pages.detach("first"));
        pages.replace("first", "second".into());
        pages.start("second".into(), true);
        assert!(late.upgrade().is_none());
        assert!(pages.visible().all(|(_, data)| data.lock().unwrap().is_empty()));
    }

    #[test]
    fn only_a_confirmed_pair_can_share_captures() {
        let mut pages = Documents::<()>::default();
        let prior = pages.capture("blank".into(), true).unwrap();
        pages.bootstrap("blank".into());
        let early = pages.capture("blank".into(), true).unwrap();
        assert!(prior.upgrade().is_none());
        let other = pages.capture("other".into(), true).unwrap();
        let child = pages.capture("child".into(), false).unwrap();
        drop(pages.detach("blank"));
        pages.replace("blank", "first".into());
        pages.start("first".into(), true);
        assert!(early.upgrade().is_none() && other.upgrade().is_none() && child.upgrade().is_none());

        let mut same = Documents::<()>::default();
        same.bootstrap("blank".into());
        let stray = same.capture("unrelated".into(), true).unwrap();
        same.start("blank".into(), true);
        assert!(stray.upgrade().is_none());
    }
}
