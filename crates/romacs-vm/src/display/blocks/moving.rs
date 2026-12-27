//! The blocks that move, by their `:motion`: the box of a list's selected
//! row (`selection`), which leaves the row it was on glowing, and light (a
//! glow's name, or `(NAME START [MS])` for a light that ends). An overlay's
//! is read apart from the text's other blocks and lies over the card of its
//! row, where any other overlay's hides that.
use super::{Members, NESTED, Open, Reader, Result, ShownText, Value, Vm};
use crate::properties::Key;
use romacs_layout_input::{Block, Moves};
use romacs_motion::{Glow, Lit, Once};
use rustc_hash::FxHashMap;
use std::ops::Range;
use std::sync::Arc;
use std::time::Duration;

/// The most pairs of a block's plist that are looked at for its `:motion`.
const PAIRS: usize = 8 * NESTED;

/// The glows the last windows showed, by the compiled definition each was
/// read from: only as long as no collection could move or free one.
#[derive(Default, romacs_snapshot::Snapshot)]
pub(in crate::display) struct Glows {
    collections: u64,
    read: FxHashMap<u64, Arc<Glow>>,
}

/// What a `:motion` names.
#[derive(Clone, Copy)]
pub(super) enum Motion {
    Selection,
    /// The glow's compiled definition, and its times.
    Light(Value, Value),
}

impl Vm {
    /// What VALUE, a character's `romacs-block`, moves as; none for a box
    /// that stays, or a list of boxes. It is asked at every key of every
    /// overlay's shown, so it reads no more than it must.
    pub(super) fn motion(&self, value: Value) -> Option<Motion> {
        let (car, mut rest) = self.cons_pair_if(value)?;
        if car != Key::ROMACS_BLOCK.symbol() { return None; }
        for _ in 0..PAIRS {
            let (name, tail) = self.cons_pair_if(rest)?;
            let (given, tail) = self.cons_pair_if(tail)?;
            if self.block_symbol(name) == Some(":motion") { return self.named_motion(given); }
            rest = tail;
        }
        None
    }

    /// What the `:motion` GIVEN names: another word than these says nothing.
    fn named_motion(&self, given: Value) -> Option<Motion> {
        let (name, times) = self.cons_pair_if(given).unwrap_or((given, Value::NIL));
        if self.block_symbol(name)? == "selection" { return Some(Motion::Selection); }
        let compiled = self.symbol_property(name, Key::ROMACS_GLOW.symbol()).ok()?;
        (compiled != Value::NIL).then_some(Motion::Light(compiled, times))
    }

    /// How a block of MEMBERS moves. A selection marks its row, by its `:id`.
    pub(super) fn moves(&mut self, members: &Members) -> Option<Moves> {
        let [id, .., motion] = members;
        match self.named_motion((*motion)?)? {
            Motion::Selection => Some(Moves::Selected(id.and_then(|id| self.public_sxhash::<false>(id)).unwrap_or(0))),
            Motion::Light(compiled, times) => self.light(compiled, times).map(Moves::Lit),
        }
    }

    /// The light of COMPILED, once if TIMES is `(START [MS])`.
    fn light(&mut self, compiled: Value, times: Value) -> Option<Lit> {
        let glow = self.glow(compiled)?;
        if times == Value::NIL { return Some(Lit { glow, once: None }); }
        let times = self.list_values(times).ok()?;
        let ms = |at: usize| times.get(at).map(|ms| ms.integer_value().and_then(|ms| u64::try_from(ms).ok()).map(Duration::from_millis));
        let length = ms(1).unwrap_or(Some(glow.length()))?;
        Some(Lit { once: Some(Once { start: ms(0)??, length }), glow })
    }

    fn glow(&mut self, compiled: Value) -> Option<Arc<Glow>> {
        let collections = self.gc.stats.collections;
        let glows = &mut self.display_state.glows;
        if glows.collections != collections { *glows = Glows { collections, read: FxHashMap::default() }; }
        if let Some(glow) = glows.read.get(&compiled.0) { return Some(glow.clone()); }
        let glow = Arc::new(crate::prim::prims::glow::read(self, compiled)?);
        self.display_state.glows.read.insert(compiled.0, glow.clone());
        Some(glow)
    }

    /// Put the overlays' blocks on SPANS, what SHOWN's text shows, that move
    /// among FOUND, its other blocks: a selection as deep as the innermost that holds its
    /// rows, over that one's fill and under its edge and rail, and under the
    /// chips in them; lights after all.
    pub(super) fn moving(&mut self, reader: &mut Reader, found: &mut Vec<Open>, (shown, spans): (&mut ShownText, &[Range<usize>])) -> Result<()> {
        let range = shown.range.clone();
        let (mut asked, mut before) = (vec![], 0);
        for span in spans {
            let on = self.overlay_values_in(reader.buffer, span.clone(), Key::ROMACS_BLOCK.symbol(), reader.window, reader.mask)?;
            // One that is on the span before too was asked there.
            asked.extend(on.into_iter().filter(|(value, on)| on.start >= before && self.motion(*value).is_some()));
            before = span.end;
        }
        for (value, span) in asked {
            self.note_read(value);
            let Some(mut look) = self.block_level(value, Some(shown)).look else { continue };
            look.open = [
                span.start < range.start && self.seen_before(reader, range.start)?.is_some_and(|at| at >= span.start),
                range.end < span.end && self.seen_from(reader, range.end)?.is_some_and(|at| at < span.end),
            ];
            let bytes = span.start.max(range.start)..span.end.min(range.end);
            if look.lit().is_some() { found.push(Open { depth: 0, bytes, look }); } else { place(found, bytes, look); }
        }
        Ok(())
    }
}

/// Put LOOK, a selection over BYTES, into FOUND.
fn place(found: &mut Vec<Open>, bytes: Range<usize>, look: Block) {
    // A card may leave out the newline a selection takes.
    let holds = |open: &Open| open.look.lit().is_none() && open.bytes.start <= bytes.start && bytes.end <= open.bytes.end + 1;
    let (at, depth) = found.iter().rposition(holds).map_or((0, 0), |at| (at + 1, found[at].depth));
    found.insert(at, Open { depth, bytes, look });
}
