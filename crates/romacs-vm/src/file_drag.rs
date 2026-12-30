//! Files another program drags over a pane or lets go on it, as Lisp takes
//! them. The host names the pane as the screen showed it: by the time Lisp
//! looks, its window may be gone or show another buffer.
use super::{Result, Value, Vm};
use crate::quit::KERNEL_CHUNK;
use romacs_display_protocol::dropped_files::DroppedFiles;
use std::sync::Arc;

/// A window, by its id, showing a buffer, by its display id.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Showing {
    pub window: u64,
    pub buffer: u64,
}

/// The pane at a place of the screen.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PaneAt {
    /// The window THERE, and the one that TAKES its files: itself, or for a
    /// floating panel's the one it is anchored to.
    Shows { there: Showing, takes: Showing },
    /// Another came there since the files were let go.
    Changed,
    None,
}

/// Files dragged over a pane. No files at all, they are not named yet.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FilesOver {
    pub pane: PaneAt,
    pub files: Arc<DroppedFiles>,
}

impl FilesOver {
    /// `(WINDOW SOME COUNT REFUSED)`: the window (`PaneAt::value`), the first
    /// names, how many there are of them and how many entries were no files
    /// here. Lisp says what dropping them does by these: asked at each pane
    /// they come over, it never gets all the names.
    pub(super) fn value(&self, vm: &mut Vm) -> Result<Value> {
        const SOME: usize = 16;
        let DroppedFiles { paths, refused } = &*self.files;
        let window = self.pane.value(vm)?;
        let some = vm.file_name_list(&paths[..paths.len().min(SOME)])?;
        Ok(vm.list_value(&[window, some, Value::integer(paths.len())?, Value::integer(refused.len())?]))
    }
}

impl PaneAt {
    /// The window that takes its files. It is nil where no pane is, and
    /// `changed` when it is another than was there, or shows another buffer.
    pub(super) fn value(self, vm: &mut Vm) -> Result<Value> {
        let changed = vm.intern("changed");
        match self {
            Self::None => Ok(Value::NIL),
            Self::Changed => Ok(changed),
            Self::Shows { there, takes } => {
                let there = vm.window_still(there)?;
                let takes = vm.window_still(takes)?;
                Ok(there.and(takes).unwrap_or(changed))
            }
        }
    }
}

/// `(NUMBER PATHS REFUSED)`, two lists of strings: the FILES of the drop
/// NUMBER, none when they were never named.
pub(super) fn named_value(vm: &mut Vm, number: u64, files: &DroppedFiles) -> Result<Value> {
    let paths = vm.file_name_list(&files.paths)?;
    let refused = vm.file_name_list(&files.refused)?;
    Ok(vm.list_value(&[Value::integer(number)?, paths, refused]))
}

impl Vm {
    /// The window SHOWING says, if it is live and shows that buffer still.
    fn window_still(&mut self, showing: Showing) -> Result<Option<Value>> {
        let Some(window) = self.live_window(showing.window) else { return Ok(None) };
        let buffer = self.window(window)?.buffer;
        Ok((self.busy_buffer_id(buffer) == Some(showing.buffer)).then_some(window))
    }

    fn file_name_value(&mut self, name: &str) -> Value {
        self.make_lisp_string(name.as_bytes().to_vec(), !name.is_ascii())
    }

    /// NAMES as a list of strings. A program may drag a whole disk: C-g
    /// between chunks leaves the read, and the files, undone.
    fn file_name_list(&mut self, names: &[String]) -> Result<Value> {
        let mut list = Value::NIL;
        for (at, chunk) in names.rchunks(KERNEL_CHUNK).enumerate() {
            if at > 0 { self.kernel_poll::<true>()?; }
            for name in chunk.iter().rev() {
                let name = self.file_name_value(name);
                list = self.alloc_cons(name, list);
            }
        }
        Ok(list)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// C-g ends the listing of a drop of very many files, a small one's never.
    #[test]
    fn a_quit_ends_a_long_list_of_names() {
        let mut vm = Vm::new();
        let names = |count: usize| (0..count).map(|at| format!("/α{at}")).collect::<Vec<_>>();
        let some = vm.file_name_list(&names(KERNEL_CHUNK)).unwrap();
        let listed = vm.list_values(some).unwrap();
        assert_eq!((listed.len(), vm.display(listed[1]).unwrap()), (KERNEL_CHUNK, "\"/α1\"".to_owned()));
        vm.enter_busy();
        assert!(vm.quit_signal().interrupt(), "a busy evaluator takes the press");
        assert!(vm.file_name_list(&names(KERNEL_CHUNK)).is_ok(), "one chunk is never left half done");
        assert_eq!(vm.file_name_list(&names(KERNEL_CHUNK + 1)).err().as_deref(), Some(crate::quit::ESCAPED));
        let quit = vm.intern("quit");
        assert!(matches!(vm.pending_escape(), Some(crate::threaded::Escape::Signal(condition, _)) if *condition == quit), "for the reader to raise");
    }
}
