//! Files dragged over a window from another program. A drag is over one
//! window at a time, and names its files once asked, whenever that answer
//! comes. The names are asked for as soon as the drag has a place: Wayland
//! takes the offer back at the drop. A drop goes to the evaluator with its
//! names, or without any when they have not come `NAMES_WAIT` after it.

use super::RenderApp;
use crate::input_bridge::DragOver;
use crate::thread_comm::{Fact, InputEvent, PointerAction, PointerPosition, PointerTarget, PositionedPointerInput};
use romacs_display_protocol::dropped_files::DroppedFiles;
use romacs_display_protocol::frame_time::EventTime;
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

/// A drop whose names are still to come.
#[derive(Debug)]
struct Waiting {
    place: Place,
    window: WindowId,
    asked: AsyncRequestSerial,
    until: EventTime,
}

/// Files dropped at a place.
#[derive(Debug, PartialEq)]
struct Drop {
    place: Place,
    files: Arc<DroppedFiles>,
}

/// The drag under way, and the last drop while it waits: another drag may
/// come over before its names do.
#[derive(Debug, Default)]
pub(super) struct FileDrag {
    over: Option<Over>,
    dropped: Option<Waiting>,
}

impl FileDrag {
    /// A drag entered WINDOW, whatever became of the last: a source that
    /// died never said it left.
    fn entered(&mut self, window: WindowId, drag: DataTransferId, files: bool) {
        let names = if files { Names::Unasked } else { Names::NoFiles };
        self.over = Some(Over { drag, window, at: None, names });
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

    /// The answer to SERIAL: a drop that waited for it. Any other answer is
    /// to a drag that left, or to a drop already given up.
    fn came(&mut self, serial: AsyncRequestSerial, files: Arc<DroppedFiles>) -> Option<Drop> {
        if let Some(over) = self.over.as_mut().filter(|over| over.names == Names::Asked(serial)) {
            over.names = Names::Came(files);
            return None;
        }
        self.dropped.take_if(|drop| drop.asked == serial).map(|drop| Drop { place: drop.place, files })
    }

    /// DRAG was dropped at PLACE, None off every window, at NOW.
    fn dropped(&mut self, drag: DataTransferId, place: Option<Place>, now: EventTime) -> Option<Drop> {
        let over = self.over.take_if(|over| over.drag == drag)?;
        let place = place?;
        match over.names {
            Names::NoFiles => None,
            Names::Unasked => Some(Drop { place, files: Arc::default() }),
            Names::Came(files) => Some(Drop { place, files }),
            Names::Asked(asked) => {
                self.dropped = Some(Waiting { place, window: over.window, asked, until: now.plus(NAMES_WAIT) });
                None
            }
        }
    }

    /// The drag is over WINDOW no more: it left or was cancelled, or a
    /// button went down there, which none does during one.
    fn left(&mut self, window: WindowId) -> bool {
        self.over.take_if(|over| over.window == window).is_some()
    }

    /// WINDOW is gone, and what was dropped on it.
    fn closed(&mut self, window: WindowId) -> bool {
        self.dropped.take_if(|drop| drop.window == window);
        self.left(window)
    }

    /// When the drop waiting for its names is given up.
    pub(super) fn deadline(&self) -> Option<EventTime> { self.dropped.as_ref().map(|drop| drop.until) }

    /// The drop whose names had not come by NOW.
    fn overdue(&mut self, now: EventTime) -> Option<Drop> {
        self.dropped.take_if(|drop| drop.until <= now).map(|drop| Drop { place: drop.place, files: Arc::default() })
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
fn host_name() -> String {
    // HOST(std::fs::read_to_string, pure): one small file the kernel keeps in
    // memory, read once a drag. Elsewhere it is missing and a URI names no host.
    std::fs::read_to_string("/proc/sys/kernel/hostname").map(|name| name.trim().to_owned()).unwrap_or_default()
}

fn files_of(data: &dyn TypedData) -> Arc<DroppedFiles> {
    let uris = data.try_as_uris().unwrap_or_else(|error| {
        tracing::warn!("a drag's file names could not be read: {error}");
        Vec::new()
    });
    Arc::new(DroppedFiles::from_uris(uris, &host_name()))
}

impl RenderApp {
    /// EVENT of WINDOW, as far as a drag goes: whether it was one's own.
    pub(super) fn file_drag_event<S: DragSource + ?Sized>(&mut self, source: &S, window: WindowId, event: &WindowEvent) -> bool {
        match event {
            WindowEvent::DragEntered { id, position } => self.drag_entered(source, window, *id, *position),
            WindowEvent::DragPosition { id, position, .. } => self.drag_moved(source, *id, *position),
            WindowEvent::DataTransferReceived { serial, value, .. } => {
                let drop = self.file_drag.came(*serial, files_of(value.as_ref()));
                self.send_drop(drop);
                self.tell_drag(window);
            }
            WindowEvent::DragDropped { id, .. } => {
                let place = self.drag_place(window);
                let drop = self.file_drag.dropped(*id, place, romacs_display_protocol::frame_time::observe_platform_now());
                self.tell_drag(window);
                self.send_drop(drop);
            }
            WindowEvent::DragLeft { .. } => { if self.file_drag.left(window) { self.tell_drag(window); } }
            _ => return self.end_of_drag(window, event),
        }
        true
    }

    /// EVENT, no drag's own, may still end one: never taken from its owner.
    fn end_of_drag(&mut self, window: WindowId, event: &WindowEvent) -> bool {
        let ended = match event {
            WindowEvent::Destroyed => self.file_drag.closed(window),
            WindowEvent::PointerButton { state: winit::event::ElementState::Pressed, .. } => self.file_drag.left(window),
            _ => false,
        };
        if ended { self.tell_drag(window); }
        false
    }

    fn drag_entered<S: DragSource + ?Sized>(&mut self, source: &S, window: WindowId, drag: DataTransferId, at: Option<PhysicalPosition<f64>>) {
        let files = source.brings_files(drag);
        // AppKit takes the answer only while it tells of the drag.
        source.take(drag, files);
        self.file_drag.entered(window, drag, files);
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

    fn send_drop(&self, drop: Option<Drop>) {
        let Some(Drop { place: (position, target), files }) = drop else { return };
        let action = PointerAction::Drop(files);
        self.comms.send_input(InputEvent::PositionedPointer(PositionedPointerInput { position, target, action }));
    }

    /// Send the drop whose names are overdue at NOW, without any.
    pub(super) fn service_drop(&mut self, now: EventTime) {
        let drop = self.file_drag.overdue(now);
        self.send_drop(drop);
    }
}

#[cfg(test)]
#[path = "file_drag/tests.rs"]
mod tests;
