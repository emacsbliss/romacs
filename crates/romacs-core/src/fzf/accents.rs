// SPDX-License-Identifier: MIT
//! Matching without accents, the one rule of completion and of every list's
//! filter: a term finds a text whatever accents either has, so that `καφες`
//! and `καφές` both find `καφες` and `καφές`.  Accents only rank: of two texts
//! that match as well, the one that has a term as typed comes first.
//!
//! A filter keeps its rows in order, so it reads them without accents
//! (`Corpus::extend_accentless`).  Where matches rank or are marked, a
//! candidate that has accents is kept a second time without them, and what
//! the text as written tells of a match is asked here.  Case stays as it is:
//! the caller folds it.
use super::{Corpus, Item, Kind, Query, Scratch, Term, algorithm::fuzzy_index, match_item};
use crate::search_fold::{source_span, strip_char};

/// A candidate that is the same without accents.
const AS_WRITTEN: u32 = u32::MAX;

/// What each character of one or two bytes is without its accents, or
/// `NOT_ONE` where that is not one character.
static NEAR: std::sync::LazyLock<Vec<u32>> = std::sync::LazyLock::new(|| (0..0x800).map(|code| {
    let mut found = vec![];
    read_code(code, &mut |c| found.push(c));
    if let [one] = found[..] { one } else { NOT_ONE }
}).collect());

/// No character's code.
const NOT_ONE: u32 = u32::MAX;

/// Give EMIT what CODE is without its accents: itself when no character.
#[inline]
fn strip_code(code: u32, emit: &mut impl FnMut(u32)) {
    match NEAR.get(code as usize) {
        Some(&one) if one != NOT_ONE => emit(one),
        _ => read_code(code, emit),
    }
}

/// Whether CODE is the same without its accents.
#[inline]
fn stays(code: u32) -> bool {
    match NEAR.get(code as usize) {
        Some(&one) => one == code,
        None => {
            let (mut same, mut count) = (true, 0);
            read_code(code, &mut |one| {
                same &= one == code;
                count += 1;
            });
            same && count == 1
        }
    }
}

fn read_code(code: u32, emit: &mut impl FnMut(u32)) {
    match char::from_u32(code) {
        Some(c) => strip_char(c, &mut |c| emit(u32::from(c))),
        None => emit(code),
    }
}

/// What characters of one or two bytes are without their accents and case, by
/// code, in one lookup.  What folds case is the caller's, so it is the
/// caller's to keep as long as that stays the same.
#[derive(Default)]
pub struct Folded(Vec<Option<[u32; 2]>>);

impl Folded {
    /// Add CODES without their accents to ORIGINAL, and those as FOLD has
    /// them to FOLDED.
    fn read<E>(&mut self, codes: impl Iterator<Item = u32>, [original, folded]: [&mut Vec<u32>; 2],
               mut fold: impl FnMut(u32) -> Result<u32, E>) -> Result<(), E> {
        for code in codes {
            if let Some(&Some([plain, lower])) = self.0.get(code as usize) {
                original.push(plain);
                folded.push(lower);
                continue;
            }
            let start = original.len();
            strip_code(code, &mut |code| original.push(code));
            for &plain in &original[start..] {
                folded.push(fold(plain)?);
            }
            if let ([plain], Some(&lower)) = (&original[start..], folded.last()) {
                self.keep(code, [*plain, lower]);
            }
        }
        Ok(())
    }

    #[cold]
    fn keep(&mut self, code: u32, read: [u32; 2]) {
        if self.0.is_empty() {
            self.0.resize(NEAR.len(), None);
        }
        if let Some(place) = self.0.get_mut(code as usize) {
            *place = Some(read);
        }
    }
}

impl Query {
    /// Whether ITEM matches, without the score: for fuzzy terms it is enough
    /// that their characters are there in order.
    pub(super) fn finds(&self, s: &mut Scratch, item: Item<'_>) -> bool {
        let ordered = |term: &Term| {
            let text = if term.sensitive { item.original } else { item.folded };
            fuzzy_index(text, &term.text).is_some()
        };
        let fuzzy = |term: &Term| term.kind == Kind::Fuzzy && !term.inverse;
        if self.sets.iter().flatten().all(fuzzy) {
            self.sets.iter().all(|set| set.iter().any(ordered))
        } else {
            match_item(s, self, item, false).is_some()
        }
    }

    /// The query without accents.  A term of accents alone does not filter,
    /// as an empty one does not.
    #[must_use]
    pub fn accentless(&self) -> Self {
        let mut sets = self.sets.clone();
        for set in &mut sets {
            for term in &mut *set {
                for code in std::mem::take(&mut term.text) {
                    strip_code(code, &mut |code| term.text.push(code));
                }
            }
            set.retain(|term| !term.text.is_empty());
        }
        sets.retain(|set| !set.is_empty());
        let sortable = sets.iter().flatten().any(|term| !term.inverse);
        Self { sets, sortable, typed: None }
    }

    /// Rank a candidate TYPED finds before an equally good one.
    #[must_use]
    pub fn typed_as(mut self, typed: Self) -> Self {
        self.typed = (self.sets != typed.sets).then(|| Box::new(typed));
        self
    }
}

/// The candidates that are another text without their accents.
#[derive(Default)]
pub(super) struct Accentless {
    texts: Option<Box<Corpus>>,
    /// Each candidate's place in TEXTS, up to the last that has one.
    places: Vec<u32>,
}

impl Accentless {
    pub(super) fn clear(&mut self) {
        self.places.clear();
        if let Some(texts) = &mut self.texts {
            texts.clear();
        }
    }

    pub(super) fn classify(&mut self) {
        if let Some(texts) = &mut self.texts {
            texts.classify();
        }
    }

    pub(super) fn item(&self, i: usize) -> Option<Item<'_>> {
        let place = *self.places.get(i).filter(|&&place| place != AS_WRITTEN)?;
        Some(self.texts.as_ref()?.item(place as usize))
    }
}

impl Corpus {
    /// Add CODES without their accents to the candidate being appended, and
    /// folded too when there is a FOLD, whose answers are kept in its table.
    ///
    /// # Errors
    /// What FOLD returns.
    pub fn extend_accentless<E>(&mut self, codes: impl Iterator<Item = u32>,
                                fold: Option<(&mut Folded, impl FnMut(u32) -> Result<u32, E>)>) -> Result<(), E> {
        if let Some((kept, fold)) = fold {
            return kept.read(codes, [&mut self.original, &mut self.folded], fold);
        }
        for code in codes {
            strip_code(code, &mut |code| self.original.push(code));
        }
        Ok(())
    }

    /// Keep the candidate being appended, whose codes are in ORIGINAL, without
    /// its accents too when it has any, before [`Self::end`].  FOLD is as
    /// [`Self::extend_accentless`] has it.
    ///
    /// # Errors
    /// What FOLD returns.
    pub fn strip<E>(&mut self, fold: Option<(&mut Folded, impl FnMut(u32) -> Result<u32, E>)>) -> Result<(), E> {
        let start = self.bounds.last().map_or(0, |&(_, end)| end);
        let written = &self.original[start..];
        if written.iter().all(|&code| stays(code)) {
            return Ok(());
        }
        let texts = self.accentless.texts.get_or_insert_default();
        self.accentless.places.resize(self.bounds.len(), AS_WRITTEN);
        self.accentless.places.push(u32::try_from(texts.bounds.len()).unwrap_or(AS_WRITTEN));
        texts.extend_accentless(written.iter().copied(), fold)?;
        texts.end();
        Ok(())
    }

    /// Whether QUERY, which candidate I matches, matches it as typed.
    pub(super) fn as_typed(&self, s: &mut Scratch, query: &Query, i: usize) -> bool {
        let same = query.typed.is_none() && self.accentless.item(i).is_none();
        same || query.typed.as_deref().unwrap_or(query).finds(s, self.written(i))
    }

    /// The POSITIONS [`match_item`] gave for candidate I in its text as
    /// written, a letter's own accents with it.
    #[must_use]
    pub fn written_positions(&self, i: usize, positions: Vec<usize>) -> Vec<usize> {
        if self.accentless.item(i).is_none() {
            return positions;
        }
        let written = self.written(i).original;
        let mut sources = Vec::with_capacity(written.len() + 1);
        for (at, &code) in written.iter().enumerate() {
            strip_code(code, &mut |_| sources.push(at));
        }
        sources.push(written.len());
        positions.into_iter().flat_map(|at| {
            let (start, end) = source_span(&sources, (at, at + 1));
            start..end
        }).collect()
    }
}
