use super::*;
use crate::test_world::{Boot, editor};
use romacs_display_protocol::{dropped_files::{DropStep, DroppedFiles, FileDrop}, px};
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

/// STEP of the drop NUMBER at PLACE of FRAME, as PRESENTATION shows it.
fn drop_step(number: u64, step: DropStep, frame: u64, (x, y): (u32, u32), presentation: u64) -> InputEvent {
    InputEvent::PositionedPointer(PositionedPointerInput {
        position: PointerPosition { x: px::of(x), y: px::of(y), target_frame_id: frame, root_frame_id: frame },
        target: PointerTarget::Presented { presentation },
        action: Display::Drop(FileDrop { number, step }),
    })
}

/// The files of URIS.
fn named(uris: &[&str]) -> DropStep {
    DropStep::Named(Arc::new(DroppedFiles::from_uris(uris.iter().map(ToString::to_string).collect(), "here")))
}

/// Files let go anywhere on a pane, the selected one or not, run the command
/// bound to them with that pane, its buffer and the files, once these are
/// named: a drop whose names come late is still for the pane it was let go
/// on. Amid a key sequence they are none of its keys, nor any command's
/// after it, nor of a pane or a buffer that came there since, painted or not.
#[test]
fn files_let_go_run_their_command_for_the_pane_on_screen() {
    let mut vm = editor(Boot::LOADUP.frame, "prompt");
    vm.eval_source("(progn (delete-other-windows) (setq above (selected-window) below (split-window)) (setq ran nil)
        (set-window-buffer below (get-buffer-create \"below\"))
        (defalias 'romacs-drop-files (lambda (event) (interactive \"e\")
          (push (list (if (eq (posn-window (event-start event)) below) 'below 'above) (buffer-name (nth 2 event)) (nth 3 event) (nth 4 event)) ran)))
        (defalias 'romacs-drop-tell (lambda (why) (push why ran)))
        (global-set-key [24 24] (lambda () (interactive) (push 'typed ran)))
        (global-set-key [25] (lambda () (interactive) (set-window-buffer below (get-buffer-create \"other\")))))").unwrap();
    let painted = crate::render::frame(&mut vm).unwrap();
    let frame = painted.snapshot.id;
    let above = painted.snapshot.windows.iter().filter(|placed| placed.buffer_id.is_some()).min_by_key(|placed| placed.y).unwrap();
    let below = painted.snapshot.windows.iter().filter(|placed| placed.buffer_id.is_some()).max_by_key(|placed| placed.y).unwrap();
    let (high, x, top, bottom) = ((above.x + 30, above.y + 30), below.x + 30, below.y + 5, below.y + below.snapshot.height - 3);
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
    let let_go = |number, place, presentation| drop_step(number, DropStep::LetGo, frame, place, presentation);
    let names = |number, uris: &[&str]| drop_step(number, named(uris), frame, (0, 0), 3);
    let (one, two) = (&["file:///%CE%B1%20b", "file:///c"][..], &["file:///d"][..]);
    let control = |key| InputEvent::Key { key: romacs_display_runtime::host_types::FrontendKey::Character(key), modifiers: romacs_display_runtime::backend::wgpu::ROMACS_CTRL_MASK, pressed: true, emacs_frame_id: frame };
    let took = r#"(below "below" ("/α b" "/c") nil)"#;
    assert_eq!(run(vec![let_go(1, (x, top), 3), names(1, one), let_go(2, (x, bottom), 3), names(2, one)]), format!("(({took} {took}) t)"));
    // Two wait for their names, and keys come between.
    assert_eq!(run(vec![let_go(3, (x, top), 3), let_go(4, high, 3), control('x'), control('x'), names(3, one), names(4, two)]),
               format!("((typed {took} (above \"*scratch*\" (\"/d\") nil)) t)"));
    let busy = "A command waits for a key: finish it, then drop the files again";
    assert_eq!(run(vec![control('x'), let_go(5, (x, top), 3), control('x'), names(5, one), control('x'), control('x')]), format!("(({busy:?} typed typed) t)"));
    assert_eq!(run(vec![let_go(6, (x, top), 3), control('x'), names(6, one), control('x')]), format!("(({busy:?} typed) t)"));
    let changed = "The pane changed before the files came: drop them again";
    assert_eq!(run(vec![let_go(7, (x, top), 2), names(7, one), control('x'), control('x')]), format!("(({changed:?} typed) t)"));
    // The screen still shows the buffer that went before the last one was let go.
    assert_eq!(run(vec![let_go(8, (x, top), 3), control('y'), names(8, one), let_go(11, (x, top), 3), names(11, one), control('x'), control('x')]),
               format!("(({changed:?} {changed:?} typed) t)"));
    // A floating panel that went as they were let go on it, and no pane.
    let panel = InputEvent::PositionedPointer(PositionedPointerInput {
        position: PointerPosition { x: 5.0, y: 5.0, target_frame_id: frame + 99, root_frame_id: frame },
        target: PointerTarget::Presented { presentation: 3 },
        action: Display::Drop(FileDrop { number: 9, step: DropStep::LetGo }),
    });
    assert_eq!(run(vec![panel, names(9, one), let_go(10, (x, 100_000), 3), names(10, one), control('x'), control('x')]),
               format!("(({changed:?} \"Drop files on a pane\" typed) t)"));
}
