//! A native window's new size on real windows: window.el divides it, and one
//! too small for them clips the frame.
use crate::{InputEvent, test_world::{Boot, editor}};
use romacs_vm::{HostEvent, HostFrame, HostInput, Vm, WindowEnd};
use std::{cell::RefCell, rc::Rc};

/// A display that gives every top-level frame a window of its own, and what
/// the next read finds.
#[derive(Default)]
struct Windows(Rc<RefCell<Option<HostEvent>>>);

impl HostInput for Windows {
    fn top_level_frames(&mut self) -> bool { true }
    fn input_pending(&mut self) -> bool { false }
    fn redisplay(&mut self, _: HostFrame<'_>) -> Result<Vec<WindowEnd>, String> { Ok(Vec::new()) }
    fn next_event(&mut self, _: Option<std::time::Duration>) -> Result<HostEvent, String> {
        Ok(self.0.take().unwrap_or(HostEvent::Timeout))
    }
}

/// A session on a display, without which a window centres no page.
fn session() -> Vm {
    let mut vm = editor(Boot::LOADUP.frame, "resize");
    vm.set_display_host(Some(Box::new(romacs_vm_gui::fonts::Display::new().unwrap())));
    assert!(vm.open_display());
    vm.set_host_input(Some(Box::new(Windows::default())));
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

/// ROOT's native window is WIDTH by HEIGHT, and it is drawn at what it is by then.
fn resized(vm: &mut Vm, root: u64, (width, height): (u32, u32)) {
    let event = InputEvent::WindowResize { width, height, scale_factor: 1.0, emacs_frame_id: root };
    super::window_event(vm, &event, root).unwrap();
    drawn(vm, root);
}

fn drawn(vm: &mut Vm, root: u64) {
    let (width, height) = vm.host_size(root).unwrap();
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
  (defun fixed-below (pixels)
    (with-selected-frame tested
      (set-window-buffer (setq fixed (split-window nil (- pixels) 'below t)) (get-buffer-create \"fixed\"))
      (with-current-buffer \"fixed\" (setq window-size-fixed 'height))
      (setq height (window-pixel-height fixed))))
  (defun fixed-kept () (= (window-pixel-height fixed) height))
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
        vm.eval_source("(fixed-below 240)").unwrap();
        for height in [1000, 600, 320, 1000] {
            resized(&mut vm, root, (1000, height));
            assert!(holds(&mut vm, "(fixed-kept)"), "other frame {other}, {height} high: {}", probe(&mut vm));
        }
    }
}

/// A native window that changes again while window.el resizes its windows:
/// the later size stands, and the windows are resized for it alone.
#[test]
fn a_resize_during_another_stands() {
    let mut vm = session();
    let next = Rc::new(RefCell::new(None));
    vm.set_host_input(Some(Box::new(Windows(next.clone()))));
    let root = arranged(&mut vm, "nil");
    resized(&mut vm, root, (1000, 900));
    vm.eval_source("(progn (fixed-below 300) (setq resize-mini-windows nil)
        (advice-add 'window--fit-root-window :before (lambda (&rest _) (when reads (setq reads nil) (setq read (read-event nil nil 0.1))))))").unwrap();
    for grown in [0, 60] {
        vm.eval_source(&format!("(progn (window--resize-mini-window (minibuffer-window) {grown}) (setq reads t))")).unwrap();
        let before = probe(&mut vm);
        next.replace(Some(HostEvent::Resize { width: 1000, height: 730, scale: 1.0 }));
        resized(&mut vm, root, (1000, 600));
        assert_eq!(vm.root_size(root), Some((1000, 730)), "{grown}: {}", probe(&mut vm));
        resized(&mut vm, root, (1000, 900));
        assert_eq!(probe(&mut vm), before, "mini-window grown by {grown}");
    }
}

/// A docked mini-window that grew gives its room back before the windows are
/// clipped, and takes none for good.
#[test]
fn a_fixed_window_has_its_height_back_under_a_tall_mini_window() {
    let mut vm = session();
    let root = arranged(&mut vm, "nil");
    resized(&mut vm, root, (1000, 800));
    vm.eval_source("(progn (fixed-below 256) (setq resize-mini-windows nil) (window--resize-mini-window (minibuffer-window) 300))").unwrap();
    let before = probe(&mut vm);
    for (height, laid_out) in [(150, 800), (500, 500), (150, 500), (800, 800)] {
        resized(&mut vm, root, (1000, height));
        assert_eq!(vm.root_size(root), Some((1000, laid_out)), "{height}: {}", probe(&mut vm));
    }
    assert_eq!(probe(&mut vm), before);
    vm.eval_source("(window--resize-mini-window (minibuffer-window) -300)").unwrap();
    assert!(holds(&mut vm, "(fixed-kept)"), "{}", probe(&mut vm));
}

/// A clipped frame has its native window's size at the redisplay after its
/// windows fit it, whatever made them fit.
#[test]
fn a_clipped_frame_is_fit_once_its_windows_do() {
    let mut vm = session();
    let min_margins = "(let ((window (split-window nil -300 'right t)))
        (set-window-parameter (selected-window) 'min-margins (setq margins (cons 20 20)))
        (set-window-buffer window (get-buffer-create \"kept\"))
        (with-current-buffer \"kept\" (setq window-size-fixed 'width)))";
    for (windows, small, fits) in [
        (min_margins, (500, 800), "(progn (setcar margins 0) (setcdr margins 0))"),
        ("(fixed-below 300)", (1000, 200), "(with-current-buffer \"fixed\" (setq window-size-fixed nil))"),
    ] {
        let root = arranged(&mut vm, windows);
        resized(&mut vm, root, (1000, 800));
        resized(&mut vm, root, small);
        assert_eq!(vm.root_size(root), Some((1000, 800)), "{windows}: {}", probe(&mut vm));
        vm.eval_source(fits).unwrap();
        drawn(&mut vm, root);
        assert_eq!(vm.root_size(root), Some(small), "{fits}: {}", probe(&mut vm));
    }
}

/// What Lisp sets on a window fails no redisplay, however wrong. window.el
/// says so once, and is asked again at another size, and back at this one.
#[test]
fn a_window_s_wrong_parameter_fails_no_redisplay() {
    let mut vm = session();
    vm.eval_source("(advice-add 'window--fit-root-window :before (lambda (&rest _) (setq asked (1+ asked))))").unwrap();
    for wrong in ["t", "(cons (window-buffer fixed) 5)"] {
        vm.eval_source("(setq asked 0)").unwrap();
        let root = arranged(&mut vm, "nil");
        resized(&mut vm, root, (1000, 800));
        vm.eval_source(&format!("(progn (fixed-below 300) (set-window-parameter fixed 'window-preserved-size {wrong}) (setq asked 0))")).unwrap();
        resized(&mut vm, root, (1000, 200));
        for _ in 0..3 {
            vm.eval_source("(insert \"text\\n\")").unwrap();
            drawn(&mut vm, root);
        }
        assert!(holds(&mut vm, "(string-prefix-p \"Error resizing the windows: (wrong-type-argument\" (current-message))"), "{wrong}");
        assert_eq!((vm.root_size(root), vm.eval_source("asked").unwrap().as_integer()), (Some((1000, 800)), Ok(1)), "{wrong}");
        resized(&mut vm, root, (1000, 210));
        assert_eq!(vm.eval_source("asked").unwrap().as_integer(), Ok(2), "{wrong}");
        resized(&mut vm, root, (1000, 800));
        resized(&mut vm, root, (1000, 210));
        assert_eq!(vm.eval_source("asked").unwrap().as_integer(), Ok(3), "{wrong}: back at the size it failed at");
        vm.eval_source("(progn (with-current-buffer \"fixed\" (setq window-size-fixed nil)) (window-layout-transpose (frame-root-window tested)))").unwrap();
        drawn(&mut vm, root);
        assert_eq!(vm.eval_source("asked").unwrap().as_integer(), Ok(4), "{wrong}: its windows combine the other way");
    }
}

/// What changes while a frame is clipped is told once.
#[test]
fn what_changes_in_a_clipped_frame_is_told_once() {
    let mut vm = session();
    let root = arranged(&mut vm, "nil");
    resized(&mut vm, root, (1000, 800));
    vm.eval_source("(fixed-below 300)").unwrap();
    resized(&mut vm, root, (1000, 200));
    assert_eq!(vm.root_size(root), Some((1000, 800)));
    // Its native window changes as its windows change places: each hook is
    // run once for both, and for either alone.
    vm.eval_source("(progn (require 'window-x) (setq told nil)
        (dolist (hook '(window-size-change-functions window-state-change-functions window-configuration-change-hook window-state-change-hook))
          (set-default hook (list (lambda (&rest _) (push hook told)))))
        (romacs--run-window-change-functions))").unwrap();
    for (height, flips, hooks) in [(180, true, 4), (170, false, 4), (170, true, 3), (170, false, 0)] {
        vm.eval_source(&format!("(progn (setq told nil) (when {} (window-layout-flip-topdown (frame-root-window tested))))", if flips { "t" } else { "nil" })).unwrap();
        resized(&mut vm, root, (1000, height));
        let told = vm.eval_source("(prin1-to-string (progn (romacs--run-window-change-functions) (list (length told) (length (delete-dups (copy-sequence told))) (and (memq 'window-size-change-functions told) t))))").unwrap().display().unwrap();
        assert_eq!(told, format!("\"({hooks} {hooks} {})\"", if hooks == 4 { "t" } else { "nil" }), "{height}, flipped: {flips}");
        assert_eq!(vm.root_size(root), Some((1000, 800)));
    }
}
