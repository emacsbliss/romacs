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
enum Told { Nothing, Unnamed, Named(Vec<String>) }

/// One drag's events, all of the same id as X11 gives them.
struct Drag { app: RenderApp, emacs: EmacsComms, source: Source, told: Told }

const ID: DataTransferId = DataTransferId::from_raw(7);

impl Drag {
    fn new() -> Self {
        let (mut app, emacs) = app_with_surface();
        app.frame_windows.adopt_primary_frame_id(0x42);
        let surface = SurfaceState::from_device_size(800, 600, DeviceScale::new(1.0).unwrap()).unwrap();
        app.frame_windows.primary_window_mut().unwrap().render.set_surface_state(surface);
        Self { app, emacs, source: Source::default(), told: Told::Nothing }
    }
    fn event(&mut self, event: &WindowEvent) -> bool { self.app.file_drag_event(&self.source, WINDOW, event) }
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
    /// The drops the evaluator got since: where, and the names.
    fn dropped(&self) -> Vec<((f32, f32, u64), Vec<String>)> {
        std::iter::from_fn(|| self.emacs.input_rx.try_recv().ok()).filter_map(|event| {
            let InputEvent::Tracked { event, .. } = event else { return None };
            let InputEvent::PositionedPointer(PositionedPointerInput { position, target, action: PointerAction::Drop(files) }) = *event else { return None };
            assert_eq!(target, PointerTarget::Presented { presentation: 5 });
            Some(((position.x, position.y, position.target_frame_id), files.paths.clone()))
        }).collect()
    }
    /// The files over the window, as last told.
    fn told(&mut self) -> Told {
        while let Ok(fact) = self.emacs.facts_rx.try_recv() {
            let Fact::FileDrag { frame: 0x42, over } = fact else { continue };
            self.told = match over.map(|over| over.files) {
                None => Told::Nothing,
                Some(None) => Told::Unnamed,
                Some(Some(files)) => Told::Named(files.paths.clone()),
            };
        }
        self.told.clone()
    }
}

/// The names are asked for once, at the first place and before the drop,
/// and the drop is where the files were let go.
#[test]
fn a_drop_brings_its_files_to_its_place() {
    let mut drag = Drag::new();
    drag.enters();
    assert_eq!((drag.asked(), drag.told()), (0, Told::Nothing), "X11 has no place yet");
    drag.moves(10.0, 20.0);
    drag.moves(30.0, 40.0);
    assert_eq!((drag.asked(), drag.source.taken.take()), (1, vec![true]));
    assert_eq!(drag.told(), Told::Unnamed, "its files are not named yet");
    drag.names(0, "file:///a");
    assert_eq!(drag.told(), Told::Named(vec!["/a".into()]), "named without a motion");
    assert_eq!(drag.dropped(), []);
    drag.drops();
    assert_eq!(drag.dropped(), [((30.0, 40.0, 0x42), vec!["/a".into()])]);
    assert_eq!(drag.told(), Told::Nothing);
}

/// Names that come after the drop complete it, once and only in time.
#[test]
fn a_drop_waits_a_while_for_its_names() {
    let mut drag = Drag::new();
    drag.enters();
    drag.moves(30.0, 40.0);
    drag.drops();
    assert_eq!((drag.told(), drag.dropped()), (Told::Nothing, vec![]));
    let due = drag.app.file_drag.deadline().expect("it waits");
    drag.names(0, "file:///a");
    drag.app.service_drop(due);
    assert_eq!(drag.dropped(), [((30.0, 40.0, 0x42), vec!["/a".into()])]);
    // A second drag, let go before its names, which come too late.
    drag.enters();
    drag.moves(31.0, 41.0);
    drag.drops();
    let due = drag.app.file_drag.deadline().expect("it waits");
    drag.app.service_drop(EventTime::from_observed_instant(due.into_instant().checked_sub(Duration::from_millis(1)).unwrap()));
    assert_eq!(drag.dropped(), []);
    drag.app.service_drop(due);
    assert_eq!(drag.dropped(), [((31.0, 41.0, 0x42), vec![])], "the evaluator says so");
    drag.names(1, "file:///late");
    assert_eq!((drag.dropped(), drag.told()), (vec![], Told::Nothing));
}

/// Names for a drag that left are nobody's, not the next one's, though X11
/// gives both the same id.
#[test]
fn a_drag_that_left_drops_nothing() {
    let mut drag = Drag::new();
    drag.enters();
    drag.moves(1.0, 1.0);
    drag.leaves();
    assert_eq!(drag.told(), Told::Nothing);
    drag.enters();
    drag.moves(2.0, 2.0);
    drag.names(0, "file:///first");
    assert_eq!(drag.told(), Told::Unnamed);
    drag.names(1, "file:///second");
    drag.drops();
    assert_eq!(drag.dropped(), [((2.0, 2.0, 0x42), vec!["/second".into()])]);
    drag.drops();
    assert_eq!(drag.dropped(), [], "one drop");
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
    assert_eq!((drag.told(), drag.dropped()), (Told::Nothing, vec![]));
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
    assert_eq!(drag.told(), Told::Unnamed);
    let taken = drag.event(&WindowEvent::PointerButton {
        device_id: None, state: winit::event::ElementState::Pressed, position: PhysicalPosition::new(1.0, 1.0), primary: true,
        button: winit::event::ButtonSource::Mouse(winit::event::MouseButton::Left), is_macos_activation_click: false,
    });
    assert_eq!((taken, drag.told()), (false, Told::Nothing));
}
