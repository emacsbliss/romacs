//! When Lisp looks at what the pointer is over (`romacs--pointer-look`,
//! lisp/ui/romacs-hover.el), for the help its text carries, and at the pane
//! files are dragged over (`romacs--drag-look`, lisp/ui/mouse/romacs-drop.el).
//! The display keeps only the latest place (`PaintSender::pointer_over`), so
//! any number of motions, also while Lisp was busy, ask for one look, and a
//! place already looked at asks for none.
use romacs_core::{Step, TurnId};
use romacs_display_runtime::input_bridge::FramePlace;
use romacs_display_runtime::paint_host::PaintSender;
use romacs_vm::{FilesOver, Vm};
use romacs_vm_gui::turn_waits::TurnWaits;
use crate::panes::Area;
use crate::prompt::Shared;
use std::time::{Duration, Instant};

/// The least time between two looks.
const BETWEEN: Duration = Duration::from_millis(50);

/// Looks at a place, a `P`.
pub struct Hover<P> {
    /// The place last looked at: None is over no frame.
    seen: Option<P>,
    last: Option<Instant>,
    /// The last look's turn, which a function it called may have parked.
    turn: Option<TurnId>,
    /// The pointer moved and no look answered it yet: the last one is
    /// parked, or was less than `BETWEEN` ago.
    waiting: bool,
}

impl<P> Default for Hover<P> {
    fn default() -> Self { Self { seen: None, last: None, turn: None, waiting: false } }
}

impl<P: PartialEq> Hover<P> {
    /// How long from NOW until PLACE is looked at: None when it was. A
    /// place reached sooner than `BETWEEN` after the last look waits its
    /// turn, so the one the pointer stops at is looked at too.
    fn due(&self, place: Option<&P>, now: Instant) -> Option<Duration> {
        if place == self.seen.as_ref() { return None; }
        Some(self.last.map_or(Duration::ZERO, |last| BETWEEN.saturating_sub(now.saturating_duration_since(last))))
    }

    /// Whether there may be a place to look at: the pointer MOVED since
    /// this was last asked, or a move waits. An idle pass asks nothing else
    /// while the pointer rests.
    pub fn moved(&mut self, moved: impl FnOnce() -> bool) -> bool {
        self.waiting = self.waiting || moved();
        self.waiting
    }

    /// PLACE if it MOVED since this was last asked, or a move waits.
    fn sight(&mut self, moved: impl FnOnce() -> bool, place: impl FnOnce() -> Option<P>) -> Sight<P> {
        if self.moved(moved) { Sight::At(place()) } else { Sight::AsItWas }
    }

    /// LOOK at PLACE if it is due at NOW: whether the look showed, changed
    /// or hid a help, and how long to wait for the next. No look starts
    /// while the last is parked in WAITS; its end wakes the loop.
    pub fn turn(
        &mut self,
        vm: &mut Vm,
        waits: &mut TurnWaits,
        (place, now): (Option<P>, Instant),
        look: impl FnOnce(&mut Vm, TurnId, Option<&P>) -> Result<Option<Step>, String>,
    ) -> Result<(bool, Option<Duration>), String> {
        if self.turn.is_some_and(|id| waits.holds(id)) { return Ok((false, None)); }
        let due = self.due(place.as_ref(), now);
        self.waiting = due.is_some_and(|wait| !wait.is_zero());
        if self.waiting || due.is_none() { return Ok((false, due)); }
        let id = waits.next_id();
        (self.seen, self.last, self.turn) = (place, Some(now), Some(id));
        romacs_display_protocol::call_count::count("hover.look");
        let step = look(vm, id, self.seen.as_ref())?;
        let changed = step.is_some();
        if let Some(Step::Waiting(wait)) = step { waits.park_lisp(id, wait); }
        Ok((changed, None))
    }
}

/// Files over a pane, and all of its place.
type Dragged = (FilesOver, Option<Area>);

/// What the pointer is over, and what files are dragged over.
#[derive(Default)]
pub struct Looks {
    pointer: Hover<FramePlace>,
    drag: Hover<Dragged>,
}

/// What there may be to look at.
enum Sight<P> { AsItWas, At(Option<P>) }

/// What the display saw since the last look.
pub struct Seen { pointer: Sight<FramePlace>, drag: Sight<Dragged> }

impl Looks {
    /// What the display saw since the last look.
    pub fn seen(&mut self, sender: &PaintSender, host: &Shared) -> Seen {
        // A held button's motion is its drag's, not a look's.
        let pointer = if host.held.any() { Sight::AsItWas } else { self.pointer.sight(|| sender.pointer_moved(), || sender.pointer_over()) };
        let drag = self.dragged(|| sender.drag_moved(), || sender.drag().map(|over| host.roots.panels.dragged(over)));
        Seen { pointer, drag }
    }

    /// The files at PLACE. While they are over a pane that is asked again
    /// each pass, MOVED or not: the pane may go from under them.
    fn dragged(&mut self, moved: impl FnOnce() -> bool, place: impl FnOnce() -> Option<Dragged>) -> Sight<Dragged> {
        let over = self.drag.seen.is_some();
        self.drag.sight(|| moved() || over, place)
    }

    /// Look at what was SEEN, as `Hover::turn` does.
    pub fn turn(&mut self, vm: &mut Vm, waits: &mut TurnWaits, seen: Seen, now: Instant) -> Result<(bool, Option<Duration>), String> {
        let pointer = match seen.pointer {
            Sight::AsItWas => (false, None),
            Sight::At(place) => self.pointer.turn(vm, waits, (place, now), |vm, id, place| vm.run_pointer_turn(id, place.copied()))?,
        };
        let drag = match seen.drag {
            Sight::AsItWas => (false, None),
            Sight::At(files) => self.drag.turn(vm, waits, (files, now), |vm, id, files| vm.run_drag_turn(id, files.map(|(on, _)| on)))?,
        };
        Ok((pointer.0 || drag.0, crate::timers::sooner(pointer.1, drag.1)))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A burst of motion is one look at once and one at its end, and a
    /// resting pointer none.
    #[test]
    fn a_burst_of_motion_ends_in_a_look_at_its_last_place() {
        let start = Instant::now();
        let at = |ms| start + Duration::from_millis(ms);
        let place = |x| Some((1, (x, 0)));
        let mut hover = Hover::default();
        let due = |hover: &Hover<FramePlace>, place: Option<FramePlace>, now| hover.due(place.as_ref(), now);
        assert_eq!(due(&hover, None, start), None, "over nothing from the start");
        assert_eq!(due(&hover, place(1), start), Some(Duration::ZERO));
        (hover.seen, hover.last) = (place(1), Some(start));
        assert_eq!(due(&hover, place(2), at(10)), Some(Duration::from_millis(40)));
        assert_eq!(due(&hover, place(3), at(20)), Some(Duration::from_millis(30)));
        assert_eq!(due(&hover, place(3), at(50)), Some(Duration::ZERO), "the place it stopped at");
        (hover.seen, hover.last) = (place(3), Some(at(50)));
        assert_eq!(due(&hover, place(3), at(5000)), None, "a resting pointer");
        assert_eq!(due(&hover, None, at(5000)), Some(Duration::ZERO), "leaving the frame");
    }

    /// Files held still are looked at again when another pane comes under
    /// them, and not while theirs stays.
    #[test]
    fn a_pane_that_goes_from_under_files_is_looked_at() {
        let on = |window| {
            let there = romacs_vm::Showing { window, buffer: 1 };
            Some((FilesOver { pane: romacs_vm::PaneAt::Shows { there, takes: there }, files: std::sync::Arc::default() }, None))
        };
        let due = |looks: &mut Looks, window| match looks.dragged(|| false, || on(window)) {
            Sight::AsItWas => None,
            Sight::At(files) => looks.drag.due(files.as_ref(), Instant::now()),
        };
        let mut looks = Looks::default();
        assert_eq!(due(&mut looks, 1), None, "nothing is dragged");
        looks.drag.seen = on(1);
        assert_eq!((due(&mut looks, 1), due(&mut looks, 2)), (None, Some(Duration::ZERO)));
    }

    /// Lisp looks at the place the host's look was due for, not at where the
    /// pointer went meanwhile: that place gets a look of its own.
    #[test]
    fn lisp_looks_at_the_place_the_host_found() {
        let (mut vm, mut waits, mut hover) = (Vm::new(), TurnWaits::default(), Hover::default());
        let look = |vm: &mut Vm, id, place: Option<&FramePlace>| vm.run_pointer_turn(id, place.copied());
        vm.eval_source("(defun romacs--pointer-look (over) (setq looked (list over (eq (car over) (selected-frame)))))").unwrap();
        let frame = vm.eval_source("(frame-id)").unwrap().display().unwrap().parse().unwrap();
        for (place, seen) in [(Some((frame, (3, 4))), "(3 . 4)"), (Some((frame, (30, 40))), "(30 . 40)"), (None, "nil")] {
            hover.last = None;
            assert!(hover.moved(|| true));
            assert_eq!(hover.turn(&mut vm, &mut waits, (place, Instant::now()), look), Ok((true, None)));
            assert!(!hover.moved(|| false), "a resting pointer");
            assert_eq!(vm.eval_source("(cdr (car looked))").unwrap().display().unwrap(), seen);
            assert_eq!(vm.eval_source("(car (cdr looked))").unwrap().is_t(), place.is_some());
        }
        // A move too soon after a look keeps asking until its own look.
        assert!(hover.moved(|| true));
        let now = hover.last.unwrap();
        assert_eq!(hover.turn(&mut vm, &mut waits, (Some((frame, (5, 6))), now), look), Ok((false, Some(BETWEEN))));
        assert!(hover.moved(|| false), "the place it stopped at");
        assert_eq!(hover.turn(&mut vm, &mut waits, (Some((frame, (5, 6))), now + BETWEEN), look), Ok((true, None)));
        assert!(!hover.moved(|| false));
    }
}
