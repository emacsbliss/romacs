//! The region over a window's text.
//!
//! While a region shows, a conversion gives each character two faces: its
//! own and the one it has selected. A publication joins the two at the
//! region's ends, and a move of point joins them again over the last one's
//! text, converting nothing (`Vm::reuse_shown`). Where the region's own ends
//! would decide what shows, its face is merged into the text's instead
//! (`Vm::region_lies_over`), and each move converts the text.
use super::shown_rows::{Question, Walk};
use super::shown_text::display_at;
use crate::known::Known;
use crate::{Result, Value, Vm, overlay_order::{SortItem, region_keeps_order}};
use romacs_face::{Attribute, Slot};
use romacs_layout_input::{BoxLine, Extend, Face, FaceHandle, FaceRun, TextSlice, WindowSnapshot};
use std::ops::Range;

/// How a conversion shows the region.
#[derive(Clone, Debug, PartialEq, romacs_snapshot::Snapshot)]
pub(super) enum Highlight {
    /// No region shows.
    None,
    /// Every character takes both its faces, for `Region::over` to join.
    Laid,
    /// Its face is merged over these buffer bytes, one overlay among others.
    Merged(Range<usize>),
}

/// What a text shows in by itself, and what it shows in selected.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub(super) struct Faced<T = FaceHandle> {
    pub(super) own: T,
    pub(super) lit: T,
}

impl<T: Copy> Faced<T> {
    /// FACE, selected or not.
    pub(super) fn both(face: T) -> Self { Self { own: face, lit: face } }
}

/// The faces of a text: its characters', end to end, and its line ends'.
#[derive(Clone, Debug, Default, PartialEq, romacs_snapshot::Snapshot)]
pub(super) struct Runs {
    faces: Vec<FaceRun>,
    ends: Vec<Extend>,
}

impl Runs {
    /// TEXT's faces, taken out of it.
    pub(super) fn take(text: &mut TextSlice) -> Self {
        Self { faces: std::mem::take(&mut text.face_runs), ends: std::mem::take(&mut text.extends) }
    }

    /// Show TEXT in these faces.
    pub(super) fn put(self, text: &mut TextSlice) { (text.face_runs, text.extends) = (self.faces, self.ends); }

    /// Show the text's next BYTES in FACE.
    fn show(&mut self, bytes: Range<usize>, face: FaceHandle) {
        match self.faces.last_mut() {
            Some(last) if last.face == face => last.bytes.end = bytes.end,
            _ => self.faces.push(FaceRun { bytes, face }),
        }
    }

    /// Add the faces MORE of the text that follows, SHIFT bytes on.
    pub(super) fn append(&mut self, more: Runs, shift: usize) {
        for run in more.faces { self.show(run.bytes.start + shift..run.bytes.end + shift, run.face); }
        self.ends.extend(more.ends.into_iter().map(|end| Extend { byte: end.byte + shift, ..end }));
    }

    /// Add those of FACES and ENDS at BYTES, which follow the ones here.
    fn add(&mut self, (faces, ends): (&[FaceRun], &[Extend]), bytes: Range<usize>) {
        // An empty region inside a run would leave an empty run there.
        if bytes.is_empty() { return; }
        let first = faces.partition_point(|run| run.bytes.end <= bytes.start);
        for run in faces[first..].iter().take_while(|run| run.bytes.start < bytes.end) {
            self.show(run.bytes.start.max(bytes.start)..run.bytes.end.min(bytes.end), run.face);
        }
        self.ends.extend(ends.iter().filter(|end| bytes.contains(&end.byte)));
    }

    fn lists(&self) -> (&[FaceRun], &[Extend]) { (&self.faces, &self.ends) }

    /// The faces of the text's BYTES, counted from their start.
    pub(super) fn within(&self, bytes: Range<usize>) -> Self { Self::part(self.lists(), bytes) }

    /// What LISTS, a text's faces, have at its BYTES, counted from their start.
    pub(super) fn part(lists: (&[FaceRun], &[Extend]), bytes: Range<usize>) -> Self {
        let (from, mut part) = (bytes.start, Runs::default());
        part.add(lists, bytes);
        for run in &mut part.faces { run.bytes = run.bytes.start - from..run.bytes.end - from; }
        for end in &mut part.ends { end.byte -= from; }
        part
    }

    /// Each face, as often as a run shows it.
    pub(super) fn faces(&self) -> impl Iterator<Item = FaceHandle> { self.faces.iter().map(|run| run.face) }
}

/// The faces a conversion gives its text, selected or not: a run ends
/// where either changes.
#[derive(Default)]
pub(super) struct Painted {
    faces: Vec<(Range<usize>, Faced)>,
    ends: Vec<(usize, Faced<Option<FaceHandle>>)>,
}

impl Painted {
    /// Show the text's next BYTES in FACE.
    pub(super) fn show(&mut self, bytes: Range<usize>, face: Faced) {
        match self.faces.last_mut() {
            Some((last, shown)) if *shown == face => last.end = bytes.end,
            _ => self.faces.push((bytes, face)),
        }
    }

    /// Paint past the newline at BYTE in FACE, when it has one.
    pub(super) fn end(&mut self, byte: usize, face: Faced<Option<FaceHandle>>) {
        if face != Faced::both(None) { self.ends.push((byte, face)); }
    }

    /// The text's own faces, and its selected ones where HIGHLIGHT lays the region over it.
    pub(super) fn runs(&self, highlight: &Highlight) -> (Runs, Option<Runs>) {
        let own = self.part(|face| face.own, |end| end.own);
        (own, (*highlight == Highlight::Laid).then(|| self.part(|face| face.lit, |end| end.lit)))
    }

    fn part(&self, face: impl Fn(&Faced) -> FaceHandle, end: impl Fn(&Faced<Option<FaceHandle>>) -> Option<FaceHandle>) -> Runs {
        let mut runs = Runs::default();
        for (bytes, shown) in &self.faces { runs.show(bytes.clone(), face(shown)); }
        runs.ends = self.ends.iter().filter_map(|(byte, shown)| end(shown).map(|face| Extend { byte: *byte, face })).collect();
        runs
    }
}

/// A published text's faces, apart from where its region is: its own, and
/// those it has selected. Kept with the publication, and dropped with it.
#[derive(Debug, romacs_snapshot::Snapshot)]
pub(crate) struct Region {
    own: Runs,
    lit: Runs,
}

impl Region {
    /// What joins TEXT's own faces with LIT, its selected ones.
    pub(super) fn new(text: &TextSlice, lit: Runs) -> Self {
        Self { own: Runs { faces: text.face_runs.clone(), ends: text.extends.clone() }, lit }
    }

    /// The text's faces with the region over its display BYTES.
    pub(super) fn over(&self, bytes: Range<usize>) -> Runs {
        let mut runs = Runs::default();
        runs.add(self.own.lists(), 0..bytes.start);
        runs.add(self.lit.lists(), bytes.clone());
        runs.add(self.own.lists(), bytes.end..usize::MAX);
        runs
    }

    /// The faces it shows, selected or not.
    pub(super) fn faces(&self) -> impl Iterator<Item = FaceHandle> { self.own.faces().chain(self.lit.faces()) }
}

/// LIT, the face OWN shows in selected, laying out as OWN does: a region
/// laid over text moves no glyph, whatever each of the two was made of.
pub(super) fn laid_out_as(lit: &Face, own: &Face) -> Face {
    let mut lit = Face { foreground: lit.foreground, background: lit.background, decor: lit.decor, ..own.clone() };
    let color = lit.decor.boxed.map(|boxed| boxed.color);
    lit.decor.boxed = own.decor.boxed.map(|boxed| BoxLine { color: color.unwrap_or(boxed.color), ..boxed });
    lit
}

/// Whether ATTRIBUTE of a face only paints: it moves no glyph.
fn only_paints(attribute: Attribute) -> bool {
    matches!(attribute, Attribute::Foreground | Attribute::DistantForeground | Attribute::Background | Attribute::InverseVideo
        | Attribute::Stipple | Attribute::Underline | Attribute::Overline | Attribute::StrikeThrough | Attribute::Extend)
}

impl Vm {
    /// QUESTION's text as CONVERT makes it, showing REGION as OVER says
    /// where it lies over all the text, else merged into it.
    pub(super) fn highlighted_walk(&mut self, window: Value, question: &mut Question, region: Option<&Range<usize>>, over: Option<&Highlight>,
        convert: impl Fn(&mut Vm, &mut Question, &Highlight) -> Result<Walk>) -> Result<Walk> {
        let Some(region) = region else { return convert(self, question, &Highlight::None) };
        if let Some(over) = over && self.region_lies_over(window, question.shown.clone())? {
            let asked = question.shown.end;
            let walk = convert(self, question, over)?;
            // Hidden lines make the text reach further than was asked.
            if question.shown.end <= asked || self.region_lies_over(window, asked..question.shown.end)? { return Ok(walk); }
        }
        convert(self, question, &Highlight::Merged(region.clone()))
    }

    /// Whether the region shows over WINDOW's text at BYTES in the same
    /// faces wherever it ends: its face moves no glyph, the overlays there
    /// keep their order (`region_keeps_order`), and none of its own priority
    /// sets what it sets. Which of those two wins turns on which covers the
    /// other (`compare_overlays`).
    fn region_lies_over(&mut self, window: Value, bytes: Range<usize>) -> Result<bool> {
        let buffer = self.window(window)?.buffer;
        let table = self.display_faces_for(window, buffer)?;
        // One with no face is never among them (`OverlayCursor::new`).
        let overlays = self.face_overlays(window, buffer, bytes)?.into_iter().filter(|(_, face)| *face != Value::NIL);
        let (items, faces): (Vec<SortItem>, Vec<Value>) = overlays.unzip();
        let mut equals: Vec<Value> = items.iter().zip(faces).filter(|(item, _)| item.priority == 0).map(|(_, face)| face).collect();
        equals.sort_unstable_by_key(|face| face.0);
        equals.dedup();
        if !region_keeps_order(items) { return Ok(false); }
        let region = self.known_symbol(Known::Region);
        let ft = self.face_table(&table);
        let sets = |face: Value| -> Vec<Attribute> {
            self.set_attributes(ft, face).map_or_else(Vec::new, |attrs| Attribute::ALL.into_iter().filter(|&a| *attrs.get(a) != Slot::Unspecified).collect())
        };
        let region = sets(region);
        // An end's faces are chosen one by one, in no order.
        let ordered = |attribute: &Attribute| *attribute != Attribute::Extend && region.contains(attribute);
        Ok(region.iter().all(|&attribute| only_paints(attribute))
            && !equals.into_iter().any(|face| sets(face).iter().any(ordered)))
    }

    /// Lay the region of WINDOW, its point at POINT, over its last text in SNAPSHOT.
    pub(super) fn lay_region(&mut self, window: Value, buffer: Value, point: i64, snapshot: &mut WindowSnapshot) -> Result<()> {
        let Some(range) = self.snapshot_region(window, buffer, point)? else { return Ok(()) };
        let (id, state) = (snapshot.id, &self.display_state);
        let Some(region) = state.shown.get(&id).and_then(|shown| shown.region.as_ref()) else { return Ok(()) };
        let at = |byte| display_at(state.segments(id), state.base(id), snapshot.text.utf8.len(), byte);
        region.over(at(range.start)..at(range.end)).put(&mut snapshot.text);
        Ok(())
    }
}
