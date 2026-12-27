//! A point change shares the published text and its face runs. Weak
//! references let the line cache recognize both inputs without keeping
//! a window or its old face table alive.
use super::{Face, TextSlice, WindowSnapshot};
use std::sync::{Arc, Weak};

#[derive(Clone, Debug, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub struct WindowText(Arc<TextSlice>);

impl From<TextSlice> for WindowText {
    fn from(text: TextSlice) -> Self { Self(Arc::new(text)) }
}

impl From<WindowText> for TextSlice {
    fn from(text: WindowText) -> Self { Arc::unwrap_or_clone(text.0) }
}

impl std::ops::Deref for WindowText {
    type Target = TextSlice;
    fn deref(&self) -> &TextSlice { &self.0 }
}

impl std::ops::DerefMut for WindowText {
    fn deref_mut(&mut self) -> &mut TextSlice { Arc::make_mut(&mut self.0) }
}

pub struct Publication {
    text: Weak<TextSlice>,
    faces: Weak<Vec<Face>>,
}

impl Publication {
    /// Below this size a fresh read is cheaper than proving a publication.
    pub const MIN: usize = 4096;

    #[must_use]
    pub fn new(window: &WindowSnapshot) -> Self {
        Self { text: Arc::downgrade(&window.text.0), faces: Arc::downgrade(&window.faces.0) }
    }

    /// A mutation through either owner detaches even the last strong copy.
    #[must_use]
    pub fn matches(&self, window: &WindowSnapshot) -> bool {
        std::ptr::eq(self.text.as_ptr(), Arc::as_ptr(&window.text.0))
            && std::ptr::eq(self.faces.as_ptr(), Arc::as_ptr(&window.faces.0))
    }
}
