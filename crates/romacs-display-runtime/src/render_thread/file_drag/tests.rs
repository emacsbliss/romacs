//! A drag as the evaluator hears of it, whatever order the window system
//! tells its parts in.

use super::*;
use crate::render_thread::surface_pointer::tests::{WINDOW, app_with_surface};
use crate::thread_comm::EmacsComms;
use romacs_display_protocol::{DeviceScale, SurfaceState};
use std::cell::{Cell, RefCell};
use winit::data_transfer::TransferType;

/// The window system's side: whether the drag brings files, what it was
/// answered and the requests for its names.
#[derive(Default)]
struct Source {
    text: Cell<bool>,
    taken: RefCell<Vec<bool>>,
    asked: RefCell<Vec<AsyncRequestSerial>>,
}

impl DragSource for Source {
    fn brings_files(&self, _: DataTransferId) -> bool { !self.text.get() }
    fn take(&self, _: DataTransferId, files: bool) { self.taken.borrow_mut().push(files); }
    fn ask_names(&self, _: DataTransferId) -> Option<AsyncRequestSerial> {
        let serial = AsyncRequestSerial::get();
        self.asked.borrow_mut().push(serial);
        Some(serial)
    }
}

#[derive(Debug)]
struct Uris(Vec<String>);

impl TypedData for Uris {
    fn type_(&self) -> &dyn TransferType { &TypeHint::UriList }
    fn try_read(&self) -> Option<Box<dyn std::io::BufRead>> { None }
    fn try_as_uris(&self) -> std::io::Result<Vec<String>> { Ok(self.0.clone()) }
    fn try_as_string(&self) -> std::io::Result<String> { Err(std::io::Error::other("no text")) }
}

/// What the evaluator knows of the files over the window.
#[derive(Clone, Debug, PartialEq)]
enum Known { Nothing, Unnamed, Named(Vec<String>) }

/// What the evaluator read of the drop with that number.
#[derive(Clone, Debug, PartialEq)]
enum Read { LetGo(u64, (f32, f32, u64)), Named(u64, Vec<String>) }

fn named(number: u64, path: &str) -> Read { Read::Named(number, vec![path.into()]) }

/// One drag's events, all of the same id as X11 gives them, at a time that
/// only the test moves on.
struct Drag { app: RenderApp, emacs: EmacsComms, source: Source, known: Known, now: EventTime }

const ID: DataTransferId = DataTransferId::from_raw(7);

impl Drag {
    fn new() -> Self {
        let (mut app, emacs) = app_with_surface();
        app.frame_windows.adopt_primary_frame_id(0x42);
        let surface = SurfaceState::from_device_size(800, 600, DeviceScale::new(1.0).unwrap()).unwrap();
        app.frame_windows.primary_window_mut().unwrap().render.set_surface_state(surface);
        Self { app, emacs, source: Source::default(), known: Known::Nothing, now: romacs_display_protocol::frame_time::observe_platform_now() }
    }
    fn event(&mut self, event: &WindowEvent) -> bool { self.app.file_drag_event(&self.source, WINDOW, event, self.now) }
    fn passes(&mut self, millis: u64) { self.now = self.now.plus(Duration::from_millis(millis)); }
    /// What the loop does each time round.
    fn serviced(&mut self) { self.app.service_drop(self.now); }
    fn enters(&mut self) { self.event(&WindowEvent::DragEntered { id: ID, position: None }); }
    fn moves(&mut self, x: f64, y: f64) {
        self.event(&WindowEvent::DragPosition { id: ID, position: PhysicalPosition::new(x, y), proposed_action: None });
    }
    fn drops(&mut self) { self.event(&WindowEvent::DragDropped { id: ID, proposed_action: None }); }
    fn leaves(&mut self) { self.event(&WindowEvent::DragLeft { id: ID }); }
    fn asked(&self) -> usize { self.source.asked.borrow().len() }
    /// The answer to the request number NTH.
    fn names(&mut self, nth: usize, uri: &str) {
        let serial = self.source.asked.borrow()[nth];
        self.event(&WindowEvent::DataTransferReceived { id: ID, serial, value: Arc::new(Uris(vec![uri.into()])) });
    }
    /// What the evaluator read of drops since.
    fn read(&self) -> Vec<Read> {
        std::iter::from_fn(|| self.emacs.input_rx.try_recv().ok()).filter_map(|event| {
            let InputEvent::Tracked { event, .. } = event else { return None };
            let InputEvent::PositionedPointer(PositionedPointerInput { position, target, action: PointerAction::Drop(drop) }) = *event else { return None };
            assert_eq!(target, PointerTarget::Presented { presentation: 5 });
            Some(match drop.step {
                DropStep::LetGo => Read::LetGo(drop.number, (position.x, position.y, position.target_frame_id)),
                DropStep::Named(files) => Read::Named(drop.number, files.paths.clone()),
            })
        }).collect()
    }
    /// The files over the window, as last told.
    fn known(&mut self) -> Known {
        while let Ok(fact) = self.emacs.facts_rx.try_recv() {
            let Fact::FileDrag { frame: 0x42, over } = fact else { continue };
            self.known = match over.map(|over| over.files) {
                None => Known::Nothing,
                Some(None) => Known::Unnamed,
                Some(Some(files)) => Known::Named(files.paths.clone()),
            };
        }
        self.known.clone()
    }
}

/// The names are asked for once, at the first place and before the drop,
/// and the drop is where the files were let go.
#[test]
fn a_drop_brings_its_files_to_its_place() {
    let mut drag = Drag::new();
    drag.enters();
    assert_eq!((drag.asked(), drag.known()), (0, Known::Nothing), "X11 has no place yet");
    drag.moves(10.0, 20.0);
    drag.moves(30.0, 40.0);
    assert_eq!((drag.asked(), drag.source.taken.take()), (1, vec![true]));
    assert_eq!(drag.known(), Known::Unnamed, "its files are not named yet");
    drag.names(0, "file:///a");
    assert_eq!(drag.known(), Known::Named(vec!["/a".into()]), "named without a motion");
    assert_eq!(drag.read(), []);
    drag.drops();
    assert_eq!(drag.read(), [Read::LetGo(1, (30.0, 40.0, 0x42)), named(1, "/a")]);
    assert_eq!(drag.known(), Known::Nothing);
}

/// The evaluator hears of a drop when it is made, and of its names once,
/// when they come.
#[test]
fn a_drop_waits_a_while_for_its_names() {
    let mut drag = Drag::new();
    drag.enters();
    drag.moves(30.0, 40.0);
    drag.drops();
    assert_eq!((drag.known(), drag.read()), (Known::Nothing, vec![Read::LetGo(1, (30.0, 40.0, 0x42))]));
    assert_eq!(drag.app.file_drag.deadline(drag.now), Some(drag.now.plus(NAMES_WAIT)));
    drag.passes(999);
    drag.serviced();
    assert_eq!(drag.read(), [], "it still waits");
    drag.names(0, "file:///a");
    assert_eq!(drag.read(), [named(1, "/a")]);
    drag.passes(1);
    drag.serviced();
    assert_eq!((drag.read(), drag.app.file_drag.deadline(drag.now)), (vec![], None));
}

/// Names that come too late are none, though the loop had not given them up
/// yet, and the drop is refused once.
#[test]
fn names_that_come_too_late_are_none() {
    for serviced in [true, false] {
        let mut drag = Drag::new();
        drag.enters();
        drag.moves(1.0, 1.0);
        drag.drops();
        drag.passes(1000);
        if serviced { drag.serviced(); }
        drag.names(0, "file:///late");
        drag.serviced();
        assert_eq!(drag.read(), [Read::LetGo(1, (1.0, 1.0, 0x42)), Read::Named(1, vec![])]);
        assert_eq!(drag.known(), Known::Nothing);
    }
}

/// Two drops that wait at once get their own names, in the order they were
/// made: neither replaces nor overtakes the other.
#[test]
fn drops_are_named_in_their_order() {
    let mut drag = Drag::new();
    for x in [1.0, 2.0] {
        drag.enters();
        drag.moves(x, 1.0);
        drag.drops();
    }
    drag.names(1, "file:///second");
    assert_eq!(drag.read(), [Read::LetGo(1, (1.0, 1.0, 0x42)), Read::LetGo(2, (2.0, 1.0, 0x42))]);
    drag.names(0, "file:///first");
    assert_eq!(drag.read(), [named(1, "/first"), named(2, "/second")]);
}

/// Names for a drag that left are nobody's, not the next one's, though X11
/// gives both the same id.
#[test]
fn a_drag_that_left_drops_nothing() {
    let mut drag = Drag::new();
    drag.enters();
    drag.moves(1.0, 1.0);
    drag.leaves();
    assert_eq!(drag.known(), Known::Nothing);
    drag.enters();
    drag.moves(2.0, 2.0);
    drag.names(0, "file:///first");
    assert_eq!(drag.known(), Known::Unnamed);
    drag.names(1, "file:///second");
    drag.drops();
    assert_eq!(drag.read(), [Read::LetGo(1, (2.0, 2.0, 0x42)), named(1, "/second")]);
    drag.drops();
    assert_eq!(drag.read(), [], "one drop");
}

/// Text is not taken, and the drag of files after it is.
#[test]
fn only_files_are_taken() {
    let mut drag = Drag::new();
    drag.source.text.set(true);
    drag.enters();
    drag.moves(1.0, 1.0);
    drag.drops();
    assert_eq!((drag.source.taken.take(), drag.asked()), (vec![false], 0));
    assert_eq!((drag.known(), drag.read()), (Known::Nothing, vec![]));
    drag.source.text.set(false);
    drag.enters();
    drag.moves(1.0, 1.0);
    assert_eq!((drag.source.taken.take(), drag.asked()), (vec![true], 1));
}

/// A source that died never says it left: the next press does, and is still
/// a press.
#[test]
fn a_press_ends_a_drag_its_source_left_behind() {
    let mut drag = Drag::new();
    drag.enters();
    drag.moves(1.0, 1.0);
    assert_eq!(drag.known(), Known::Unnamed);
    let taken = drag.event(&WindowEvent::PointerButton {
        device_id: None, state: winit::event::ElementState::Pressed, position: PhysicalPosition::new(1.0, 1.0), primary: true,
        button: winit::event::ButtonSource::Mouse(winit::event::MouseButton::Left), is_macos_activation_click: false,
    });
    assert_eq!((taken, drag.known()), (false, Known::Nothing));
}

/// Lisp closes a frame before the window system says its window is gone,
/// if it ever does: what was over it, or let go there, ends with it.
#[test]
fn a_closed_frame_ends_its_drags() {
    let mut drag = Drag::new();
    drag.enters();
    drag.moves(1.0, 1.0);
    drag.drops();
    drag.enters();
    drag.moves(2.0, 2.0);
    assert_eq!(drag.read(), [Read::LetGo(1, (1.0, 1.0, 0x42))]);
    assert_eq!(drag.known(), Known::Unnamed);
    drag.app.retire_primary_window();
    assert_eq!((drag.known(), drag.app.file_drag.deadline(drag.now)), (Known::Nothing, None));
    drag.passes(1000);
    drag.serviced();
    assert_eq!(drag.read(), []);
}

/// A drag that comes over another window without a word of leaving the last
/// one is over that no more.
#[test]
fn a_drag_is_over_one_window() {
    const OTHER: WindowId = WindowId::from_raw(2);
    let mut drag = FileDrag::default();
    assert_eq!(drag.entered(WINDOW, ID, true), None);
    assert_eq!(drag.entered(WINDOW, ID, true), None, "the same window's next drag");
    assert_eq!(drag.entered(OTHER, ID, true), Some(WINDOW));
    let mut drag = Drag::new();
    drag.enters();
    drag.moves(1.0, 1.0);
    assert_eq!(drag.known(), Known::Unnamed);
    let (source, now) = (Source::default(), drag.now);
    drag.app.file_drag_event(&source, OTHER, &WindowEvent::DragEntered { id: ID, position: None }, now);
    assert_eq!(drag.known(), Known::Nothing);
}

#[test]
fn closing_the_first_window_releases_a_named_drop_on_another() {
    let mut drag = Drag::new();
    drag.enters();
    drag.moves(1.0, 1.0);
    let place = drag.app.drag_place(WINDOW).unwrap();
    let queue = &mut drag.app.file_drag;
    queue.dropped(ID, Some(place), drag.now);
    queue.entered(WindowId::from_raw(2), ID, true);
    let serial = AsyncRequestSerial::get();
    queue.asked(Some(serial));
    queue.dropped(ID, Some(place), drag.now);
    assert!(queue.came(serial, Arc::default(), drag.now).is_empty());
    drag.app.retire_primary_window();
    assert_eq!(drag.app.file_drag.deadline(drag.now), Some(drag.now));
    drag.serviced();
    assert_eq!(drag.read(), [Read::Named(2, vec![])]);
}
