//! One decoded source. Watch its spines and matched strings, never the
//! result list Lisp may sort or splice. It lasts as long as its lists do: a
//! collection that finds them dead drops it, before their slots are reused.
//! The prompt that last used it holds them alive, as a completion table can
//! give each key a fresh list that nothing else holds.
use super::{Kind, Stamp, Watch};
use crate::{Value, Vm};
use romacs_core::fzf::{CANCEL_STRIDE, Search};

pub(crate) struct Source {
    pub(crate) heads: [Value; 2],
    pub(crate) values: Vec<Value>,
    pub(crate) names: Option<Vec<Value>>,
}

impl Source {
    pub(crate) fn strings(&self) -> &[Value] {
        self.names.as_deref().unwrap_or(&self.values)
    }
}

pub(crate) struct Index {
    /// The stores into what it watches when it was read.
    stamp: Stamp,
    case: Option<(Value, bool, u64)>,
    /// The minibuffer that last used it (`Vm::open_prompt`), until a
    /// collection finds another or none.
    prompt: Option<[i64; 2]>,
    pub(crate) source: Source,
    pub(crate) search: Search,
}

impl Index {
    /// Its unbroken lists, which reach every string it names, and its case
    /// table.
    fn holders(&self) -> impl Iterator<Item = Value> {
        self.source.heads.into_iter().chain(self.case.map(|(table, ..)| table))
    }
}

impl Vm {
    /// The installed watches are independent of the completed index. If a
    /// pass quits midway, the next pass drains just what was set.
    pub(crate) fn watch_fzf(&mut self, values: &[Value]) {
        self.change_watches(Kind::Fzf, values.iter().copied(), Watch::watch);
        self.list_indexes.fzf_watches.extend_from_slice(values);
    }

    pub(crate) fn unwatch_fzf_chunk(&mut self) -> bool {
        self.list_indexes.fzf = None;
        let mut watched = std::mem::take(&mut self.list_indexes.fzf_watches);
        let start = watched.len().saturating_sub(CANCEL_STRIDE);
        self.change_watches(Kind::Fzf, watched.drain(start..), Watch::unwatch);
        if start == 0 { return false; }
        self.list_indexes.fzf_watches = watched;
        true
    }

    /// A collection starts: a prompt that is no longer the innermost lets go
    /// of the corpus. If that is out of date, or
    /// when objects are to move, drop it without walking its watches. The
    /// next search clears those bits in cancellable chunks before setting
    /// any new ones. Only slot numbers are used, never the objects. Reuse
    /// and compaction already clear the old bits.
    pub(crate) fn settle_fzf(&mut self) {
        let prompt = self.open_prompt();
        let kept = self.list_indexes.fzf.take().filter(|index| self.fzf_current(index) && !self.will_compact());
        self.list_indexes.fzf = kept.map(|index| Index { prompt: index.prompt.filter(|_| index.prompt == prompt), ..index });
    }

    /// What the mark holds alive for the prompt.
    pub(crate) fn fzf_roots(&self) -> impl Iterator<Item = Value> {
        self.list_indexes.fzf.iter().filter(|index| index.prompt.is_some()).flat_map(Index::holders)
    }

    /// The mark is over and nothing is freed yet: drop the corpus unless its
    /// lists and case table SURVIVE.
    pub(crate) fn drop_dead_fzf(&mut self, survives: impl Fn(&Self, Value) -> bool) {
        if self.list_indexes.fzf.as_ref().is_some_and(|index| !index.holders().all(|v| survives(self, v))) {
            self.list_indexes.fzf = None;
        }
    }

    #[cfg(test)]
    pub(crate) fn has_fzf(&self) -> bool { self.list_indexes.fzf.is_some() }

    /// Whether nothing was stored into what INDEX watches or a case table.
    fn fzf_current(&self, index: &Index) -> bool {
        index.stamp == self.list_stores(Kind::Fzf) && index.case.is_none_or(|(.., writes)| writes == self.char_table_writes())
    }

    pub(crate) fn take_fzf(&mut self, fold: Option<(Value, bool)>) -> Option<Index> {
        let index = self.list_indexes.fzf.as_ref()?;
        if index.case.map(|(table, native, _)| (table, native)) == fold && self.fzf_current(index) {
            self.list_indexes.fzf.take()
        } else {
            None
        }
    }

    pub(crate) fn keep_fzf(&mut self, mut index: Index) {
        // A turn running while another's prompt waits has no prompt.
        index.prompt = if self.parked_prompt().is_none() { self.open_prompt() } else { None };
        self.list_indexes.fzf = Some(index);
    }

    pub(crate) fn fzf_index(&self, source: Source, fold: Option<(Value, bool)>, search: Search) -> Index {
        let case = fold.map(|(table, native)| (table, native, self.char_table_writes()));
        Index { stamp: self.list_stores(Kind::Fzf), case, prompt: None, source, search }
    }
}
