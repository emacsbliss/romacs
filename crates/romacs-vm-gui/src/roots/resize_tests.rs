//! A native window's new size on real windows: window.el divides it, and one
//! too small for them clips the frame.
use crate::{InputEvent, test_world::{Boot, editor}};
use romacs_vm::{HostEvent, HostFrame, HostInput, Vm, WindowEnd};

/// A display that gives every top-level frame a window of its own.
struct Windows;

impl HostInput for Windows {
    fn top_level_frames(&mut self) -> bool { true }
    fn input_pending(&mut self) -> bool { false }
    fn redisplay(&mut self, _: HostFrame<'_>) -> Result<Vec<WindowEnd>, String> { Ok(Vec::new()) }
    fn next_event(&mut self, _: Option<std::time::Duration>) -> Result<HostEvent, String> { Ok(HostEvent::Timeout) }
}

/// A session on a display, without which a window centres no page.
fn session() -> Vm {
    let mut vm = editor(Boot::LOADUP.frame, "resize");
    vm.set_display_host(Some(Box::new(romacs_vm_gui::fonts::Display::new().unwrap())));
    assert!(vm.open_display());
    vm.set_host_input(Some(Box::new(Windows)));
    vm.eval_source(PROBE).unwrap();
    vm
}

/// The root under test, once FORM has made its windows from one that shows a
/// new buffer.
fn arranged(vm: &mut Vm, form: &str) -> u64 {
    vm.eval_source(&format!("(progn (setq tested (selected-frame)) (delete-other-windows)
        (switch-to-buffer (generate-new-buffer \"case\")) {form})")).unwrap();
    u64::try_from(vm.eval_source("(frame-id tested)").unwrap().as_integer().unwrap()).unwrap()
}

/// ROOT's native window is WIDTH by HEIGHT, and it is drawn.
fn resized(vm: &mut Vm, root: u64, (width, height): (u32, u32)) {
    let event = InputEvent::WindowResize { width, height, scale_factor: 1.0, emacs_frame_id: root };
    super::window_event(vm, &event, root).unwrap();
    vm.frame_snapshot_of(root, width, height).unwrap();
}

/// What `(probe)` says of the frame under test: what its windows take, and
/// each one's edges and room beside its text.
fn probe(vm: &mut Vm) -> String {
    vm.eval_source("(prin1-to-string (probe))").unwrap().display().unwrap()
}

fn holds(vm: &mut Vm, form: &str) -> bool { !vm.eval_source(form).unwrap().is_nil() }

const PROBE: &str = "(progn (defvar tested (selected-frame))
  (defun probe ()
    (list (window-pixel-width (frame-root-window tested))
          (+ (window-pixel-height (frame-root-window tested)) (window-pixel-height (minibuffer-window tested)))
          (mapcar (lambda (w) (list (window-pixel-edges w) (romacs--window-room w t))) (window-list tested t))))
  (defun roomy ()
    (let ((ok t))
      (dolist (w (window-list tested t) ok)
        (unless (and (>= (window-pixel-height w) (frame-char-height)) (>= (window-pixel-width w) (* 2 (frame-char-width))))
          (setq ok nil))))))";

/// What it tests, its windows, too small a size, and whether that clips the
/// width and the height.
type Case = (&'static str, &'static str, (u32, u32), [bool; 2]);
const TOO_SMALL: [Case; 5] = [
    ("four stacked", "(dotimes (_ 3) (split-window nil -150 'below t))", (300, 90), [false, true]),
    ("four side by side", "(dotimes (_ 3) (split-window nil -200 'right t))", (70, 500), [true, false]),
    ("a centred page", "(setq-local romacs-measure 40)", (10, 30), [true, true]),
    ("one of a fixed height", "(progn (split-window) (setq window-size-fixed 'height) (set-window-buffer (next-window) \"*scratch*\"))", (1000, 200), [false, true]),
    ("another frame", "(progn (setq tested (romacs--create-frame nil)) (with-selected-frame tested (split-window) (split-window)))", (500, 60), [false, true]),
];

/// The windows keep what they had along the axis they do not fit, take the
/// other, and have their exact sizes back at the size before.
#[test]
fn a_size_too_small_for_the_windows_clips_them_and_gives_their_sizes_back() {
    let mut vm = session();
    for (what, windows, (width, height), clips) in TOO_SMALL {
        let root = arranged(&mut vm, windows);
        resized(&mut vm, root, (1200, 800));
        let before = probe(&mut vm);
        assert_eq!(holds(&mut vm, "(< 0 (window-measure-room))"), what == "a centred page", "{before}");
        resized(&mut vm, root, (width, height));
        let laid_out = [if clips[0] { 1200 } else { width }, if clips[1] { 800 } else { height }];
        assert!(probe(&mut vm).starts_with(&format!("\"({} {} ", laid_out[0], laid_out[1])), "{what}: {}", probe(&mut vm));
        assert_eq!(vm.host_size(root), Some((width, height)), "{what}");
        assert!(holds(&mut vm, "(roomy)"), "{what}: {}", probe(&mut vm));
        resized(&mut vm, root, (1200, 800));
        assert_eq!(probe(&mut vm), before, "{what}");
    }
}

/// A window with a height of its own keeps it, in the selected frame as in
/// another, while the frame has the room.
#[test]
fn a_fixed_window_keeps_its_height_as_its_frame_shrinks_and_grows() {
    let mut vm = session();
    for other in [false, true] {
        let root = arranged(&mut vm, if other { "(setq tested (romacs--create-frame nil))" } else { "nil" });
        resized(&mut vm, root, (1000, 1000));
        vm.eval_source("(with-selected-frame tested
          (set-window-buffer (setq fixed (split-window nil -240 'below t)) (get-buffer-create \"fixed\"))
          (with-current-buffer \"fixed\" (setq window-size-fixed 'height))
          (setq height (window-pixel-height fixed)))").unwrap();
        for height in [1000, 600, 320, 1000] {
            resized(&mut vm, root, (1000, height));
            assert!(holds(&mut vm, "(= (window-pixel-height fixed) height)"), "other frame {other}, {height} high: {}", probe(&mut vm));
        }
    }
}
