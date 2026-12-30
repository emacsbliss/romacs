//! Files another program drags over a pane or lets go on it, as Lisp takes
//! them. The host names the pane as the screen showed it: by the time Lisp
//! looks, its window may be gone or show another buffer.
use super::{Result, Value, Vm};
use romacs_display_protocol::dropped_files::DroppedFiles;
use std::sync::Arc;

/// The pane at a place of the screen.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PaneAt {
    /// A window, by its id, showing a buffer, by its display id.
    Shows { window: u64, buffer: u64 },
    /// Another came there since the files were let go.
    Changed,
    None,
}

/// Files over a pane, or let go on it. No files at all, they are not named
/// yet, or never were.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FilesOn {
    pub pane: PaneAt,
    pub files: Arc<DroppedFiles>,
}

impl FilesOn {
    /// `(WINDOW PATHS REFUSED)`, two lists of strings: WINDOW is nil where
    /// no pane is, and `changed` when it is another than the files were
    /// let go on.
    pub(super) fn value(&self, vm: &mut Vm) -> Result<Value> {
        let window = self.pane.value(vm)?;
        let paths = vm.string_list(&self.files.paths);
        let refused = vm.string_list(&self.files.refused);
        Ok(vm.list_value(&[window, paths, refused]))
    }
}

impl PaneAt {
    fn value(self, vm: &mut Vm) -> Result<Value> {
        let changed = vm.intern("changed");
        let Self::Shows { window, buffer } = self else {
            return Ok(if self == Self::Changed { changed } else { Value::NIL });
        };
        let Some(window) = vm.live_window(window) else { return Ok(changed) };
        let shown = vm.window(window)?.buffer;
        Ok(if vm.busy_buffer_id(shown) == Some(buffer) { window } else { changed })
    }
}

impl Vm {
    fn string_list(&mut self, items: &[String]) -> Value {
        items.iter().rev().fold(Value::NIL, |tail, item| {
            let text = self.make_lisp_string(item.as_bytes().to_vec(), !item.is_ascii());
            self.alloc_cons(text, tail)
        })
    }
}
