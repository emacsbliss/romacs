//! Whether the evaluator has taken a queued input event.
//!
//! The render thread wraps a pressed key in a delivery and keeps its
//! receipt. The evaluator takes the event off the input queue and drops the
//! delivery, which marks the receipt taken. Native key repeats are bounded
//! by it: a held key queues its next repeat only once the last was taken,
//! so the event loop never accrues seconds of commands while Lisp runs.
use crate::frame_time::EventTime;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

/// What the render thread keeps of a queued event.
#[derive(Clone, romacs_snapshot::Snapshot)]
pub struct InputReceipt(Arc<AtomicBool>);

/// The queued event's half: dropping its last copy marks the receipt taken.
#[derive(Clone, Debug)]
pub struct InputDelivery {
    taken: Arc<Delivery>,
    typed: Option<EventTime>,
    follows: bool,
    generation: u64,
    repeat: bool,
}

#[derive(Debug)]
struct Delivery(Arc<AtomicBool>);

impl Drop for Delivery {
    fn drop(&mut self) {
        self.0.store(true, Ordering::Release);
    }
}

impl InputDelivery {
    #[must_use]
    pub fn new() -> Self {
        Self::with_ingress(None)
    }

    /// The delivery of a native key, with its platform arrival when known.
    #[must_use]
    pub fn with_ingress(ingress: Option<EventTime>) -> Self {
        Self { taken: Arc::new(Delivery(Arc::default())), typed: ingress, follows: false, generation: 0, repeat: false }
    }

    /// Tag this delivery with its ingress discard generation (1-based; 0 when untagged).
    #[must_use]
    pub fn with_generation(mut self, generation: u64) -> Self {
        self.generation = generation;
        self
    }

    /// The discard generation stamped at input ingress (0 when untagged).
    #[must_use]
    pub fn generation(&self) -> u64 {
        self.generation
    }

    /// Say whether this key FOLLOWS another of the same press.
    #[must_use]
    pub fn following(mut self, follows: bool) -> Self {
        self.follows = follows;
        self
    }

    /// When the platform delivered the press, stamped on the render thread,
    /// for each key it gave; None for an event no platform key made.
    #[must_use]
    pub fn typed(&self) -> Option<EventTime> {
        self.typed
    }

    /// `typed` for the first key of a press only, so that one press is one
    /// latency.
    #[must_use]
    pub fn ingress(&self) -> Option<EventTime> {
        self.typed.filter(|_| !self.follows)
    }

    /// Say whether this press is a held key's REPEAT.
    #[must_use]
    pub fn with_repeat(mut self, repeat: bool) -> Self {
        self.repeat = repeat;
        self
    }

    /// Whether the platform repeats a held key with this press.
    #[must_use]
    pub fn is_repeat(&self) -> bool {
        self.repeat
    }

    #[must_use]
    pub fn receipt(&self) -> InputReceipt {
        InputReceipt(self.taken.0.clone())
    }
}

impl Default for InputDelivery {
    fn default() -> Self {
        Self::new()
    }
}

impl std::fmt::Debug for InputReceipt {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("InputReceipt").field(&self.taken()).finish()
    }
}

impl InputReceipt {
    /// The evaluator has taken the event: its delivery is gone.
    #[must_use]
    pub fn taken(&self) -> bool {
        self.0.load(Ordering::Acquire)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dropping_the_delivery_marks_its_receipt_taken() {
        let delivery = InputDelivery::new();
        let receipt = delivery.receipt();
        let copy = delivery.clone();
        drop(delivery);
        assert!(!receipt.taken(), "a copy still queued keeps it untaken");
        drop(copy);
        assert!(receipt.taken());
    }

    #[test]
    fn cloned_delivery_carries_the_same_ingress() {
        let at = crate::frame_time::observe_platform_now();
        let delivery = InputDelivery::with_ingress(Some(at)).with_generation(42);
        assert_eq!(delivery.clone().ingress(), Some(at));
        assert_eq!(delivery.clone().generation(), 42);
        assert_eq!(InputDelivery::new().ingress(), None);
        assert_eq!(InputDelivery::new().generation(), 0);
    }
}
