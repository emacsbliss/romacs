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

/// Spoiled redisplays in a row since timers and processes last had their turn.
/// One is built again at once, for Lisp may spoil a frame once. Lisp that spoils
/// every frame must not keep the loop from them, so they come before the next.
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

    /// Timers and processes had their turn. Input alone allows no more: frames
    /// that the spoiling Lisp makes send some each time.
    pub(super) fn renew(&mut self) { self.0 = 0; }

    /// The last redisplay was spoiled, and no other is to be built now.
    pub(super) const fn exhausted(&self) -> bool { self.0 > Self::AT_ONCE }
}

#[test]
fn lisp_that_spoils_every_frame_lets_the_pass_go_on() {
    let mut retries = Retries::default();
    let passes = |retries: &mut Retries, ended| (0..100).filter(|_| retries.at_once(ended)).count();
    assert_eq!(passes(&mut retries, Redisplay::Spoiled), 3);
    assert_eq!(passes(&mut retries, Redisplay::Done), 0);
    assert_eq!(passes(&mut retries, Redisplay::Spoiled), 3, "a frame drawn since allows as many again");
    assert_eq!(passes(&mut retries, Redisplay::Stopped), 100, "input that stops one is taken by the next pass");
    retries.renew();
    assert_eq!(passes(&mut retries, Redisplay::Spoiled), 3, "a turn for the timers allows as many again");
}
