//! How each input event is delivered: whether a full queue may drop it,
//! whether `discard-input` drops it and by which generation
//! ([`InputCutoff`]), and when a pointer action was delivered.

use super::{InputEvent, PointerAction, PositionedPointerInput, RenderComms};
use romacs_display_protocol::frame_time::EventTime;
use romacs_display_protocol::input_progress::InputDelivery;

/// When the platform delivered an event, and in which discard generation:
/// what `discard-input` goes by, however late the event is handled.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Arrival {
    pub at: EventTime,
    pub generation: u64,
}

impl RenderComms {
    /// An event the platform delivers now.
    pub(crate) fn arrival(&self) -> Arrival {
        Arrival { at: romacs_display_protocol::frame_time::observe_platform_now(), generation: self.discard_generation() }
    }

    /// The current discard generation, 0 without an embedder that discards.
    pub(super) fn discard_generation(&self) -> u64 {
        self.input_interrupt.as_ref().map_or(0, |hook| hook.input_generation())
    }
}

/// EVENT with its DELIVERY, tagged with its GENERATION if a discard can drop it.
pub(super) fn tracked(event: InputEvent, delivery: Option<InputDelivery>, generation: u64) -> InputEvent {
    let Some(delivery) = delivery else { return event };
    let delivery = if generation != 0 && is_discardable_user_input(&event) { delivery.with_generation(generation) } else { delivery };
    InputEvent::Tracked { delivery, event: Box::new(event) }
}

/// The delivery EVENT carries.
#[must_use]
pub fn delivery(event: &InputEvent) -> Option<&InputDelivery> {
    match event {
        InputEvent::Tracked { delivery, .. } => Some(delivery),
        _ => None,
    }
}

/// Whether EVENT may be dropped when its queue is full: pointer motion,
/// whose next motion replaces it.  Every other input event is lossless.
pub(crate) fn is_lossy_input_event(event: &InputEvent) -> bool {
    match event {
        InputEvent::Tracked { event, .. } => is_lossy_input_event(event),
        InputEvent::PositionedPointer(PositionedPointerInput { action: PointerAction::Move { .. }, .. }) => true,
        _ => false,
    }
}

/// The native root of a discardable key or pointer event. Root zero
/// denotes input without a known target, reserved for the active prompt.
#[must_use]
pub fn user_input_root(event: &InputEvent) -> Option<u64> {
    match event {
        InputEvent::Tracked { event, .. } => user_input_root(event),
        // AppKit is waiting for a reply even across discard-input.
        InputEvent::Key { key: crate::host_types::FrontendKey::Event("ns-power-off"), .. }
        | InputEvent::WindowResize { .. }
        | InputEvent::WindowClose { .. } | InputEvent::WindowFailed { .. }
        | InputEvent::WindowFocus { .. }
        | InputEvent::Document { .. }
        | InputEvent::Model { .. }
        | InputEvent::KeyEdge(_)
        | InputEvent::SurfacePointer(_)
        | InputEvent::SurfaceStreamEnded { .. }
        | InputEvent::PresentationActivated { .. } => None,
        InputEvent::Key { emacs_frame_id, .. } => Some(*emacs_frame_id),
        InputEvent::PositionedPointer(input) => Some(input.position.root_frame_id),
    }
}

/// A discard drops user keys and clicks. System notifications stay queued.
#[must_use]
pub fn is_discardable_user_input(event: &InputEvent) -> bool {
    user_input_root(event).is_some()
}

/// The discard generation carried by EVENT, or 0 when untagged.
#[must_use]
pub fn input_generation(event: &InputEvent) -> u64 {
    delivery(event).map_or(0, InputDelivery::generation)
}

/// Shared `discard-input` generation across the render thread, input bridge
/// and evaluator: read at ingress (one Acquire load, no RMW) and incremented
/// only on `discard-input`. User input from an earlier generation drops
/// wherever it sits in the pipeline if the discards since cover it, except
/// for a parked reader's input. Only an earlier generation or a discard
/// consults them.
#[derive(Debug)]
pub struct InputCutoff {
    generation: std::sync::atomic::AtomicU64,
    discards: std::sync::Mutex<Discards>,
}

impl Default for InputCutoff {
    fn default() -> Self {
        let discards = Discards { cut: Cut { generation: 1, typed: None }, readers: Vec::new(), quit: None };
        Self { generation: std::sync::atomic::AtomicU64::new(1), discards: std::sync::Mutex::new(discards) }
    }
}

/// What discards have dropped: input from before GENERATION, and what was
/// TYPED before a C-g whose quit was reported.
#[derive(Clone, Copy, Debug)]
struct Cut {
    generation: u64,
    typed: Option<EventTime>,
}

#[derive(Debug)]
struct Discards {
    cut: Cut,
    /// Waiting roots and any earlier generations a peer's discard spared.
    readers: Vec<(u64, Cut)>,
    /// When the last C-g was typed.
    quit: Option<EventTime>,
}

impl Cut {
    /// Input with no time of its own is not known to be older than a C-g.
    fn drops(self, event: &InputEvent, generation: u64) -> bool {
        generation < self.generation || self.typed.zip(delivery(event).and_then(InputDelivery::typed)).is_some_and(|(cut, at)| at < cut)
    }
}

impl Discards {
    /// Those of ROOTS that begin to wait lose no more than was dropped so far.
    fn spare(&mut self, roots: &[u64]) {
        for &root in roots {
            if !self.readers.iter().any(|&(id, _)| id == root) { self.readers.push((root, self.cut)); }
        }
    }
}

impl InputCutoff {
    /// Current discard generation read at input ingress (1-based; 0 = untagged).
    #[must_use]
    pub fn current(&self) -> u64 {
        self.generation.load(std::sync::atomic::Ordering::Acquire)
    }

    /// Advance the discard generation so user input stamped earlier drops.
    pub fn discard_now(&self) -> u64 {
        self.discard_except(&[])
    }

    /// Keep waiting readers' keys, including those still in the bridge.
    /// Successive discards preserve each reader's original generation.
    pub fn discard_except(&self, roots: &[u64]) -> u64 {
        let mut discards = self.discards();
        discards.readers.retain(|(id, _)| roots.contains(id));
        discards.spare(roots);
        let generation = self.advance();
        discards.cut.generation = generation;
        generation
    }

    /// A C-g was typed AT, whoever takes it.
    pub fn quit_typed(&self, at: EventTime) {
        self.discards().quit = Some(at);
    }

    /// Discard for a quit: only what was typed before the last C-g, however
    /// late the quit is reported. Without a C-g that is nothing, and the
    /// generation returned drops nothing either.
    pub fn discard_before_quit(&self, roots: &[u64]) -> u64 {
        let mut discards = self.discards();
        let Some(quit) = discards.quit else { return 0 };
        discards.spare(roots);
        let Discards { cut, readers, .. } = &mut *discards;
        cut.typed = Some(quit);
        readers.retain_mut(|(id, reader)| {
            if roots.contains(id) { return true; }
            reader.typed = cut.typed;
            reader.generation != cut.generation
        });
        self.advance()
    }

    /// Start a generation, with the discards held.
    fn advance(&self) -> u64 {
        self.generation.fetch_add(1, std::sync::atomic::Ordering::AcqRel) + 1
    }

    fn discards(&self) -> std::sync::MutexGuard<'_, Discards> {
        self.discards.lock().unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    /// Whether EVENT was stamped in an earlier generation than `current()`.
    #[must_use]
    pub fn is_discarded(&self, event: &InputEvent) -> bool {
        let generation = input_generation(event);
        generation != 0 && generation < self.current() && self.drops(event, generation)
    }

    fn drops(&self, event: &InputEvent, generation: u64) -> bool {
        let Some(id) = user_input_root(event) else { return false };
        let discards = self.discards();
        match discards.readers.iter().find(|&&(root, _)| root == id) {
            Some((_, before)) => generation != 0 && before.drops(event, generation),
            None => discards.cut.drops(event, generation),
        }
    }

    /// Whether EVENT already queued at `discard-input` time drops at GENERATION:
    /// apart from readers, untagged synthetic user input (`generation == 0`) drops too, while
    /// current/later generations (`generation >= GENERATION`) and system events stay.
    #[must_use]
    pub fn is_discarded_at(&self, event: &InputEvent, generation: u64) -> bool {
        let stamp = input_generation(event);
        stamp < generation && self.drops(event, stamp)
    }
}

/// A pointer action's delivery, from now: none for other input.
pub(super) fn pointer_delivery(event: &InputEvent) -> Option<romacs_display_protocol::input_progress::InputDelivery> {
    is_pointer_action(event).then(|| {
        romacs_display_protocol::input_progress::InputDelivery::with_ingress(Some(romacs_display_protocol::frame_time::observe_platform_now()))
    })
}

/// Whether EVENT is a pointer's button or wheel, whose click count reads
/// when the platform delivered it, however late it is read.
fn is_pointer_action(event: &InputEvent) -> bool {
    matches!(
        event,
        InputEvent::PositionedPointer(PositionedPointerInput { action: PointerAction::Button { .. } | PointerAction::Scroll { .. } | PointerAction::Drop(_), .. })
    )
}

#[test]
fn quit_prunes_only_ended_readers_with_the_global_generation() {
    let cutoff = InputCutoff::default();
    cutoff.discard_except(&[1]);
    let first = romacs_display_protocol::frame_time::observe_platform_now();
    cutoff.quit_typed(first);
    cutoff.discard_before_quit(&[1, 2]);
    let second = first.plus(std::time::Duration::from_millis(1));
    cutoff.quit_typed(second);
    cutoff.discard_before_quit(&[3]);

    let discards = cutoff.discards();
    let readers: Vec<_> = discards.readers.iter().map(|(id, cut)| (*id, cut.generation, cut.typed)).collect();
    assert_eq!(readers, [(1, 1, Some(second)), (3, 2, Some(first))]);
}
