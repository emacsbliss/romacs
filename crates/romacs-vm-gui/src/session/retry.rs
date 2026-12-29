//! What a pass does after a redisplay that did not finish.

/// How a redisplay ended.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Redisplay {
    Done,
    /// Input stopped it, and the next pass takes that input first.
    Stopped,
    /// The Lisp it ran deleted, left or resized the selected frame.
    Spoiled,
}

/// Spoiled redisplays in a row. One is built again at once, for Lisp may
/// spoil a frame once. Lisp that spoils every frame must not keep the loop
/// from its timers, server and input, so then the next waits for one of those.
#[derive(Default)]
pub(super) struct Retries(u32);

impl Retries {
    const AT_ONCE: u32 = 3;

    /// Whether the pass ends here, for the next to build the frame again.
    pub(super) fn at_once(&mut self, ended: Redisplay) -> bool {
        match ended {
            Redisplay::Stopped => true,
            Redisplay::Done => { self.0 = 0; false }
            Redisplay::Spoiled => { self.0 = self.0.saturating_add(1); self.0 <= Self::AT_ONCE }
        }
    }

    /// The last redisplay was spoiled, and no other is to be built now.
    pub(super) const fn exhausted(&self) -> bool { self.0 > Self::AT_ONCE }
}

#[test]
fn lisp_that_spoils_every_frame_lets_the_pass_go_on() {
    let mut retries = Retries::default();
    let mut passes = |ended| (0..100).filter(|_| retries.at_once(ended)).count();
    assert_eq!(passes(Redisplay::Spoiled), 3);
    assert_eq!(passes(Redisplay::Done), 0);
    assert_eq!(passes(Redisplay::Spoiled), 3, "a frame drawn since allows as many again");
    assert_eq!(passes(Redisplay::Stopped), 100, "input that stops one is taken by the next pass");
}
