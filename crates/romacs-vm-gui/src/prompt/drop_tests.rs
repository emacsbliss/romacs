use super::*;
use crate::test_world::{Boot, editor};
use romacs_display_protocol::{dropped_files::DroppedFiles, px};
use romacs_display_runtime::thread_comm::{PointerAction as Display, PointerPosition, PointerTarget, PositionedPointerInput};
use std::sync::Arc;

/// What the host reads next, one at a time, and how often none came: a read
/// for a key that never does ends in an error.
struct Reads(std::collections::VecDeque<HostEvent>, u32);

impl HostInput for Reads {
    fn input_pending(&mut self) -> bool { !self.0.is_empty() }
    fn redisplay(&mut self, _: HostFrame<'_>) -> Result<Vec<romacs_vm::WindowEnd>, String> { Ok(vec![]) }
    fn next_event(&mut self, _: Option<Duration>) -> Result<HostEvent, String> {
        if let Some(event) = self.0.pop_front() { return Ok(event) }
        self.1 += 1;
        if self.1 < 100 { Ok(HostEvent::Timeout) } else { Err("waits for a key".into()) }
    }
}

/// Let go of `/α b` and `/c` at PLACE of FRAME, as PRESENTATION shows it.
fn let_go(frame: u64, (x, y): (u32, u32), presentation: u64) -> InputEvent {
    let files = DroppedFiles::from_uris(vec!["file:///%CE%B1%20b".to_owned(), "file:///c".to_owned()], "here");
    InputEvent::PositionedPointer(PositionedPointerInput {
        position: PointerPosition { x: px::of(x), y: px::of(y), target_frame_id: frame, root_frame_id: frame },
        target: PointerTarget::Presented { presentation },
        action: Display::Drop(Arc::new(files)),
    })
}

/// Files let go anywhere on a pane, the selected one or not, run the command
/// bound to them with that pane, its buffer and the files as they were
/// named. Amid a key sequence they are none of its keys, nor of a pane or a
/// buffer that came there since, painted or not.
#[test]
fn files_let_go_run_their_command_for_the_pane_on_screen() {
    let mut vm = editor(Boot::LOADUP.frame, "prompt");
    vm.eval_source("(progn (delete-other-windows) (setq above (selected-window) below (split-window) ran nil)
        (set-window-buffer below (get-buffer-create \"below\"))
        (defalias 'romacs-drop-files (lambda (event) (interactive \"e\")
          (push (list (eq (posn-window (event-start event)) below) (buffer-name (nth 2 event)) (nth 3 event) (nth 4 event)) ran)))
        (defalias 'romacs-drop-tell (lambda (why) (push why ran)))
        (global-set-key [24 24] (lambda () (interactive) (push 'typed ran)))
        (global-set-key [25] (lambda () (interactive) (set-window-buffer below (get-buffer-create \"other\")))))").unwrap();
    let painted = crate::render::frame(&mut vm).unwrap();
    let frame = painted.snapshot.id;
    let below = painted.snapshot.windows.iter().filter(|placed| placed.buffer_id.is_some()).max_by_key(|placed| placed.y).unwrap();
    let (x, top, bottom) = (below.x + 30, below.y + 5, below.y + below.snapshot.height - 3);
    let shared = RefCell::new(Shared::default());
    crate::render::record_painted(&mut shared.borrow_mut(), crate::render::Shown { frame: painted, ends: Rc::default(), presentation: 3, tab_bar: vec![] });
    let mut run = |events: Vec<InputEvent>| {
        shared.borrow_mut().pending.extend(events);
        let (_tx, input) = crossbeam_channel::unbounded();
        let read = std::iter::from_fn(|| match next_event(&shared, &input, None, &crossbeam_channel::never(), Some(Duration::ZERO), &[]) {
            Ok(HostEvent::Timeout) => None,
            event => Some(event.unwrap()),
        }).collect();
        vm.set_host_input(Some(Box::new(Reads(read, 0))));
        while !vm.eval_source("(input-pending-p)").unwrap().is_nil() {
            let signal = vm.host_command().unwrap().signal;
            assert!(signal.is_none(), "{signal:?}");
        }
        vm.set_host_input(None);
        vm.eval_source("(prog1 (list (nreverse ran) (eq (selected-window) above)) (setq ran nil))").unwrap().display().unwrap()
    };
    let took = r#"(t "below" ("/α b" "/c") nil)"#;
    assert_eq!(run(vec![let_go(frame, (x, top), 3), let_go(frame, (x, bottom), 3)]), format!("(({took} {took}) t)"));
    let control = |key| InputEvent::Key { key: romacs_display_runtime::host_types::FrontendKey::Character(key), modifiers: romacs_display_runtime::backend::wgpu::ROMACS_CTRL_MASK, pressed: true, emacs_frame_id: frame };
    assert_eq!(run(vec![control('x'), let_go(frame, (x, top), 3), control('x')]), "((\"A command waits for a key: finish it, then drop the files again\" typed) t)");
    let changed = "The pane changed before the files came: drop them again";
    assert_eq!(run(vec![let_go(frame, (x, top), 2), control('x'), control('x')]), format!("(({changed:?} typed) t)"));
    assert_eq!(run(vec![control('y'), let_go(frame, (x, top), 3), control('x'), control('x')]), format!("(({changed:?} typed) t)"));
}
