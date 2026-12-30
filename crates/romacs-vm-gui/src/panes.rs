//! Which pane is at a place of the screen, and since when. Files are let go
//! on what the user saw there: read after a slow command, or once their
//! names came, they are for that pane or for none.
use romacs_layout_input::{ChildFrameSnapshot, FrameSnapshot, PlacedWindowSnapshot};
use romacs_vm::PaneAt;

/// Pixels of a frame.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Area {
    left: u32,
    top: u32,
    right: u32,
    bottom: u32,
}

impl Area {
    fn new((x, y): (u32, u32), (width, height): (u32, u32)) -> Self {
        Self { left: x, top: y, right: x.saturating_add(width), bottom: y.saturating_add(height) }
    }

    fn joined(self, other: Self) -> Self {
        Self {
            left: self.left.min(other.left), top: self.top.min(other.top),
            right: self.right.max(other.right), bottom: self.bottom.max(other.bottom),
        }
    }

    fn holds(self, (x, y): (i32, i32)) -> bool {
        let within = |at: i32, from, to| u32::try_from(at).is_ok_and(|at| (from..to).contains(&at));
        within(x, self.left, self.right) && within(y, self.top, self.bottom)
    }

    fn within(self, other: Self) -> bool { self.joined(other) == other }
}

/// WINDOW of FRAME, showing BUFFER in AREA SINCE a presentation of the
/// screen's frame ROOT: at no time since was AREA any other's.
#[derive(Clone, Copy, Debug)]
struct Pane {
    root: u64,
    frame: u64,
    window: u64,
    buffer: u64,
    area: Area,
    since: u64,
}

impl Pane {
    fn shows(&self) -> PaneAt { PaneAt::Shows { window: self.window, buffer: self.buffer } }

    /// Whether BEFORE had all of this one's place.
    fn was(&self, before: &Self) -> bool {
        (self.frame, self.window, self.buffer) == (before.frame, before.window, before.buffer) && self.area.within(before.area)
    }
}

/// The panes on screen, those of a floating panel among them.
#[derive(Default)]
pub struct Panes(Vec<Pane>);

impl Panes {
    /// FRAME is painted as PRESENTATION.
    pub fn painted(&mut self, frame: &FrameSnapshot, presentation: u64) {
        let before = std::mem::take(&mut self.0);
        let since = |pane: Pane| Pane { since: before.iter().find(|was| pane.was(was)).map_or(presentation, |was| was.since), ..pane };
        self.0 = panes_of(frame).map(since).collect();
        self.0.extend(before.iter().filter(|pane| pane.root != frame.id));
    }

    /// The pane at PLACE of FRAME, and all of its own place.
    #[must_use]
    pub fn at(&self, frame: u64, place: (i32, i32)) -> (PaneAt, Option<Area>) {
        self.find(frame, place).map_or((PaneAt::None, None), |pane| (pane.shows(), Some(pane.area)))
    }

    /// The pane at PLACE of FRAME, if it was the one there in the
    /// presentation MADE too.
    #[must_use]
    pub fn at_since(&self, frame: u64, place: (i32, i32), made: u64) -> PaneAt {
        self.find(frame, place).map_or(PaneAt::None, |pane| if made < pane.since { PaneAt::Changed } else { pane.shows() })
    }

    fn find(&self, frame: u64, place: (i32, i32)) -> Option<&Pane> {
        self.0.iter().find(|pane| pane.frame == frame && pane.area.holds(place))
    }
}

/// FRAME's panes: a root's with their headers, a floating panel's as one
/// each, borders included.
fn panes_of(frame: &FrameSnapshot) -> impl Iterator<Item = Pane> {
    let headers = frame.pane_headers.iter().flat_map(|headers| &headers.headers);
    let own = frame.windows.iter().filter_map(move |placed| {
        let body = Area::new((placed.x, placed.y), (placed.snapshot.width, placed.snapshot.height));
        let area = headers.clone().filter(|header| header.window == placed.snapshot.id)
            .fold(body, |area, header| area.joined(Area::new((header.x, header.y), (header.width, header.height))));
        pane(frame.id, frame.id, placed, area)
    });
    let panel = |child: &ChildFrameSnapshot| {
        let whole = Area::new((0, 0), (child.width.saturating_add(2 * child.border), child.height.saturating_add(2 * child.border)));
        child.windows.iter().find_map(|placed| pane(frame.id, child.id, placed, whole))
    };
    own.chain(frame.children.iter().filter_map(panel))
}

/// None for the minibuffer, which is no pane.
fn pane(root: u64, frame: u64, placed: &PlacedWindowSnapshot, area: Area) -> Option<Pane> {
    Some(Pane { root, frame, window: placed.snapshot.id, buffer: placed.buffer_id?, area, since: 0 })
}

#[cfg(test)]
mod tests {
    use super::Panes;
    use crate::test_world::{Boot, editor};
    use romacs_layout_input::{BandMarks, FaceHandle, FrameSnapshot, HeaderShape, PaneHeaderSnapshot, PaneHeaders};
    use romacs_vm::PaneAt;

    /// The first word of the buffer PANE of FRAME shows, or why it is none.
    fn shown(frame: &FrameSnapshot, pane: PaneAt) -> String {
        let PaneAt::Shows { window, buffer } = pane else { return format!("{pane:?}") };
        let placed = frame.windows.iter().find(|placed| placed.snapshot.id == window).unwrap();
        assert_eq!(placed.buffer_id, Some(buffer));
        placed.snapshot.text.utf8.split_whitespace().next().unwrap().to_owned()
    }

    /// Files are for the pane they were let go on: another buffer there or
    /// a pane grown over the place makes them nobody's, while a repaint, a
    /// pane that shrank or a change elsewhere does not.
    #[test]
    fn a_pane_is_the_one_seen_there() {
        let mut vm = editor(Boot::LOADUP.frame, "pane");
        vm.eval_source("(progn (delete-other-windows) (setq above (selected-window) below (split-window)) \
                        (setq show (lambda (window name) (set-window-buffer window (get-buffer-create name)) \
                                     (with-current-buffer name (erase-buffer) (insert name)))) \
                        (funcall show above \"above\") (funcall show below \"below\"))").unwrap();
        let mut panes = Panes::default();
        // Files let go on the first presentation, read after CHANGE is painted.
        let mut read = |change: &str, presentation| {
            vm.eval_source(change).unwrap();
            let frame = vm.frame_snapshot(1200, 800).unwrap();
            panes.painted(&frame, presentation);
            [(50, 50), (50, 500)].map(|place| {
                let now = shown(&frame, panes.at_since(frame.id, place, presentation));
                assert_eq!(now, shown(&frame, panes.at(frame.id, place).0));
                (shown(&frame, panes.at_since(frame.id, place, 1)), now)
            })
        };
        let same = |name: &str| (name.to_owned(), name.to_owned());
        let changed = |name: &str| ("Changed".to_owned(), name.to_owned());
        assert_eq!(read("nil", 1), [same("above"), same("below")]);
        assert_eq!(read("(with-current-buffer \"above\" (insert \" more\"))", 2), [same("above"), same("below")], "a repaint");
        assert_eq!(read("(split-window below nil t)", 3), [same("above"), same("below")], "a pane that shrank");
        assert_eq!(read("(funcall show below \"other\")", 4), [same("above"), changed("other")], "another buffer");
        assert_eq!(read("(delete-other-windows above)", 5), [changed("above"), changed("above")], "a pane grown");
        assert_eq!(read("(split-window above)", 6)[0], changed("above"), "and back");
        let mut frame = vm.frame_snapshot(1200, 800).unwrap();
        give_header(&mut frame);
        panes.painted(&frame, 7);
        assert_eq!([10, 30].map(|y| shown(&frame, panes.at(frame.id, (50, y)).0)), ["above", "above"], "its header is the pane's");
    }

    /// Put a header of 20 pixels over the top window of FRAME.
    fn give_header(frame: &mut FrameSnapshot) {
        let top = frame.windows.iter_mut().min_by_key(|placed| placed.y).unwrap();
        let header = PaneHeaderSnapshot {
            window: top.snapshot.id, x: top.x, y: top.y, width: top.snapshot.width, height: 20, text: (*top.snapshot.text).clone(),
            face: FaceHandle(0), marks: BandMarks::default(), shape: HeaderShape::Pill, rule: None, accent: None,
        };
        top.y += 20;
        frame.pane_headers = Some(PaneHeaders { faces: vec![], headers: vec![header] });
    }
}
