//! Files dragged over a window from another program. A drag is over one
//! window at a time, and names its files once asked, whenever that answer
//! comes. The names are asked for as soon as the drag has a place: Wayland
//! takes the offer back at the drop. The evaluator hears of a drop at once,
//! in its place among the keys, and then its names in the order of the drops,
//! or that there are none when they have not come `NAMES_WAIT` after it.

use super::RenderApp;
use crate::input_bridge::DragOver;
use crate::thread_comm::{Fact, InputEvent, PointerAction, PointerPosition, PointerTarget, PositionedPointerInput};
use romacs_display_protocol::dropped_files::{DropStep, DroppedFiles, FileDrop};
use romacs_display_protocol::frame_time::EventTime;
use std::collections::VecDeque;
use std::sync::Arc;
use std::time::Duration;
use winit::data_transfer::{DataTransferId, TypeHint, TypedData};
use winit::dpi::PhysicalPosition;
use winit::event::WindowEvent;
use winit::event_loop::{ActiveEventLoop, AsyncRequestSerial, DndAction};
use winit::window::WindowId;

/// How long a drop waits for the names of its files.
const NAMES_WAIT: Duration = Duration::from_secs(1);

/// What a drag's source said of its files so far.
#[derive(Clone, Debug, PartialEq)]
enum Names {
    /// It brings none: text, a link, a picture.
    NoFiles,
    Unasked,
    Asked(AsyncRequestSerial),
    Came(Arc<DroppedFiles>),
}

/// A drag over WINDOW, last AT a place in it, which X11 gives only with its
/// first motion.
#[derive(Debug)]
struct Over {
    drag: DataTransferId,
    window: WindowId,
    at: Option<PhysicalPosition<f64>>,
    names: Names,
}

/// Where on the screen files were dropped.
type Place = (PointerPosition, PointerTarget);

/// A drop whose names were not told yet.
#[derive(Debug)]
struct Waiting {
    number: u64,
    place: Place,
    window: WindowId,
    names: Names,
    until: EventTime,
}

/// What the evaluator is told of a drop at PLACE.
#[derive(Debug, PartialEq)]
struct Told {
    place: Place,
    drop: FileDrop,
}

/// The drag under way, and the drops waiting for their names, the first one
/// first: another drag may come over, and be dropped, before they come.
#[derive(Debug, Default)]
pub(super) struct FileDrag {
    over: Option<Over>,
    waiting: VecDeque<Waiting>,
    drops: u64,
}

impl FileDrag {
    /// A drag entered WINDOW, whatever became of the last: a source that
    /// died never said it left. The window it was over, if another.
    fn entered(&mut self, window: WindowId, drag: DataTransferId, files: bool) -> Option<WindowId> {
        let names = if files { Names::Unasked } else { Names::NoFiles };
        let last = self.over.replace(Over { drag, window, at: None, names })?;
        (last.window != window).then_some(last.window)
    }

    /// DRAG is AT a place: whether to ask for its names.
    fn moved(&mut self, drag: DataTransferId, at: PhysicalPosition<f64>) -> bool {
        let Some(over) = self.over.as_mut().filter(|over| over.drag == drag) else { return false };
        over.at = Some(at);
        over.names == Names::Unasked
    }

    /// The names were asked for as SERIAL, or could not be: they are none.
    fn asked(&mut self, serial: Option<AsyncRequestSerial>) {
        if let Some(over) = &mut self.over {
            over.names = serial.map_or_else(|| Names::Came(Arc::default()), Names::Asked);
        }
    }

    /// The answer to SERIAL came at NOW, for the drag under way or a drop
    /// that still waits. Any other is to a drag that left.
    fn came(&mut self, serial: AsyncRequestSerial, files: Arc<DroppedFiles>, now: EventTime) -> Vec<Told> {
        let asked = Names::Asked(serial);
        if let Some(over) = self.over.as_mut().filter(|over| over.names == asked) {
            over.names = Names::Came(files);
        } else if let Some(drop) = self.waiting.iter_mut().find(|drop| drop.names == asked && now < drop.until) {
            drop.names = Names::Came(files);
        }
        self.named(now)
    }

    /// DRAG was dropped at PLACE, None off every window, at NOW.
    fn dropped(&mut self, drag: DataTransferId, place: Option<Place>, now: EventTime) -> Vec<Told> {
        let Some(over) = self.over.take_if(|over| over.drag == drag) else { return vec![] };
        let Some(place) = place.filter(|_| over.names != Names::NoFiles) else { return vec![] };
        self.drops += 1;
        let number = self.drops;
        self.waiting.push_back(Waiting { number, place, window: over.window, names: over.names, until: now.plus(NAMES_WAIT) });
        let mut told = vec![Told { place, drop: FileDrop { number, step: DropStep::LetGo } }];
        told.extend(self.named(now));
        told
    }

    /// The first drops whose names came by NOW, or will not any more. One
    /// that still waits holds up those after it.
    fn named(&mut self, now: EventTime) -> Vec<Told> {
        std::iter::from_fn(|| self.waiting.pop_front_if(|drop| matches!(drop.names, Names::Came(_)) || drop.until <= now))
            .map(|drop| {
                let files = if let Names::Came(files) = drop.names { files } else { Arc::default() };
                Told { place: drop.place, drop: FileDrop { number: drop.number, step: DropStep::Named(files) } }
            })
            .collect()
    }

    /// The drag is over WINDOW no more: it left or was cancelled, or a
    /// button went down there, which none does during one.
    fn left(&mut self, window: WindowId) -> bool {
        self.over.take_if(|over| over.window == window).is_some()
    }

    /// The windows that are GONE end the drag over them, whether there was
    /// one, and what was dropped on them.
    fn closed(&mut self, gone: impl Fn(WindowId) -> bool) -> bool {
        self.waiting.retain(|drop| !gone(drop.window));
        self.over.take_if(|over| gone(over.window)).is_some()
    }

    /// Closing a window may uncover a drop whose names already came.
    pub(super) fn deadline(&self, now: EventTime) -> Option<EventTime> {
        let first = self.waiting.front()?;
        Some(if matches!(first.names, Names::Came(_)) { now } else { first.until })
    }
}

/// What the window system does with a drag.
pub(super) trait DragSource {
    fn brings_files(&self, drag: DataTransferId) -> bool;
    /// Let its files be dropped, only ever as copies, or nothing of it.
    fn take(&self, drag: DataTransferId, files: bool);
    /// Ask for the names of its files: None when it gives none.
    fn ask_names(&self, drag: DataTransferId) -> Option<AsyncRequestSerial>;
}

impl DragSource for dyn ActiveEventLoop + '_ {
    fn brings_files(&self, drag: DataTransferId) -> bool {
        self.data_transfer(drag).is_ok_and(|data| data.has_type(&TypeHint::UriList))
    }

    fn take(&self, drag: DataTransferId, files: bool) {
        let actions: &[DndAction] = if files { &[DndAction::Copy] } else { &[] };
        if let Err(error) = self.set_valid_dnd_actions(drag, actions) {
            tracing::warn!("a drag could not be answered: {error}");
        }
    }

    fn ask_names(&self, drag: DataTransferId) -> Option<AsyncRequestSerial> {
        self.fetch_data_transfer(drag, &TypeHint::UriList)
            .inspect_err(|error| tracing::warn!("a drag's file names could not be asked for: {error}"))
            .ok()
    }
}

/// This machine's name, which a `file` URI may say.
fn host_name() -> String { rustix::system::uname().nodename().to_string_lossy().into_owned() }

fn files_of(data: &dyn TypedData) -> Arc<DroppedFiles> {
    let uris = data.try_as_uris().unwrap_or_else(|error| {
        tracing::warn!("a drag's file names could not be read: {error}");
        Vec::new()
    });
    Arc::new(DroppedFiles::from_uris(uris, &host_name()))
}

impl RenderApp {
    /// EVENT of WINDOW, which came AT a time, as far as a drag goes: whether
    /// it was one's own.
    pub(super) fn file_drag_event<S: DragSource + ?Sized>(&mut self, source: &S, window: WindowId, event: &WindowEvent, at: EventTime) -> bool {
        match event {
            WindowEvent::DragEntered { id, position } => self.drag_entered(source, window, *id, *position),
            WindowEvent::DragPosition { id, position, .. } => self.drag_moved(source, *id, *position),
            WindowEvent::DataTransferReceived { serial, value, .. } => {
                let named = self.file_drag.came(*serial, files_of(value.as_ref()), at);
                self.send_drops(named);
                self.tell_drag(window);
            }
            WindowEvent::DragDropped { id, .. } => {
                let place = self.drag_place(window);
                let told = self.file_drag.dropped(*id, place, at);
                self.tell_drag(window);
                self.send_drops(told);
            }
            WindowEvent::DragLeft { .. } => { if self.file_drag.left(window) { self.tell_drag(window); } }
            // No drag's own, and never taken from its owner.
            WindowEvent::PointerButton { state: winit::event::ElementState::Pressed, .. } => {
                if self.file_drag.left(window) { self.tell_drag(window); }
                return false;
            }
            _ => return false,
        }
        true
    }

    /// FRAME's window ends, and with it the drag over it and what was let go
    /// there: the user closed what it was for.
    pub(super) fn end_file_drag(&mut self, frame: u64) {
        let windows = &self.frame_windows;
        if self.file_drag.closed(|window| windows.event_frame_for_winit(window) == Some(frame)) {
            self.comms.tell(Fact::FileDrag { frame, over: None });
        }
    }

    fn drag_entered<S: DragSource + ?Sized>(&mut self, source: &S, window: WindowId, drag: DataTransferId, at: Option<PhysicalPosition<f64>>) {
        let files = source.brings_files(drag);
        // AppKit takes the answer only while it tells of the drag.
        source.take(drag, files);
        if let Some(left) = self.file_drag.entered(window, drag, files) { self.tell_drag(left); }
        if let Some(at) = at { self.drag_moved(source, drag, at); }
    }

    fn drag_moved<S: DragSource + ?Sized>(&mut self, source: &S, drag: DataTransferId, at: PhysicalPosition<f64>) {
        if self.file_drag.moved(drag, at) {
            self.file_drag.asked(source.ask_names(drag));
        }
        if let Some(window) = self.file_drag.over.as_ref().map(|over| over.window) { self.tell_drag(window); }
    }

    /// Where the drag over WINDOW is on what that shows now, not when the
    /// drag last moved.
    fn drag_place(&mut self, window: WindowId) -> Option<Place> {
        let at = self.file_drag.over.as_ref().filter(|over| over.window == window)?.at?;
        self.place_in(window, at)
    }

    /// Tell the evaluator of the files over WINDOW, or that none are.
    fn tell_drag(&mut self, window: WindowId) {
        let Some(frame) = self.frame_windows.event_frame_for_winit(window) else { return };
        let files = match self.file_drag.over.as_ref().map(|over| &over.names) {
            None | Some(Names::NoFiles) => return self.comms.tell(Fact::FileDrag { frame, over: None }),
            Some(Names::Came(files)) => Some(Arc::clone(files)),
            Some(Names::Unasked | Names::Asked(_)) => None,
        };
        let over = self.drag_place(window).map(|(position, _)| DragOver { position, files });
        self.comms.tell(Fact::FileDrag { frame, over });
    }

    fn send_drops(&self, told: Vec<Told>) {
        for Told { place: (position, target), drop } in told {
            let action = PointerAction::Drop(drop);
            self.comms.send_input(InputEvent::PositionedPointer(PositionedPointerInput { position, target, action }));
        }
    }

    /// Give up the names that are overdue at NOW.
    pub(super) fn service_drop(&mut self, now: EventTime) {
        let named = self.file_drag.named(now);
        self.send_drops(named);
    }
}

#[cfg(test)]
#[path = "file_drag/tests.rs"]
mod tests;
