//! Exact raw property inputs for a region. Weak references to fixed-size
//! run nodes let the property arrays go when their last owner drops.

use super::{Run, Runs};
use crate::props::{Key, PropSet, Value, key_is_exact_bit, keys_mask};
use crate::tree::{Branch, Cover, WeakBranch};
use rustc_hash::FxHashMap;
use std::ops::Range;

const LIMIT: usize = 16;
const MIN_RUNS: usize = 16;
const MAX_ENTRIES: usize = 8192;

type Part<'a, V> = Branch<'a, Run<PropSet<V>>>;
type WeakPart<V> = WeakBranch<Run<PropSet<V>>>;

struct Entry<V> {
    branch: WeakPart<V>,
    keys: [Key; 2],
    nodes: Box<[WeakPart<V>]>,
}

type Entries<V> = FxHashMap<usize, Entry<V>>;

// A snapshot can keep even a superseded path alive. Make room for a
// batch, preferring small branches that cost little to sample again.
fn prune<V>(cache: &mut Entries<V>) {
    cache.retain(|_, entry| entry.branch.is_live());
    let target = MAX_ENTRIES * 7 / 8;
    // Don't protect large branches indefinitely. With many snapshots,
    // old paths alone can fill the cache.
    let excess = cache.len().saturating_sub(target);
    cache.extract_if(|_, entry| entry.branch.count() < 5 * MIN_RUNS).take(excess).for_each(drop);
    let remaining = cache.len().saturating_sub(target);
    cache.extract_if(|_, _| true).take(remaining).for_each(drop);
}

/// Disposable evidence for a reader of property runs. Neither a mapped
/// face nor a property value survives a query. An empty reader allocates
/// nothing, and a copy starts with its own empty cache.
pub struct Samples<V>(Option<Box<Entries<V>>>);

impl<V> Default for Samples<V> {
    fn default() -> Self { Self(None) }
}

impl<V> Clone for Samples<V> {
    fn clone(&self) -> Self { Self::default() }
}

struct Inputs<V> {
    keys: [Key; 2],
    sets: Vec<(PropSet<V>, WeakPart<V>)>,
}

impl<V: Value> Inputs<V> {
    fn new(keys: [Key; 2]) -> Self { Self { keys, sets: Vec::new() } }

    fn pair<'a>(&self, set: &'a PropSet<V>) -> [Option<&'a V>; 2] {
        self.keys.map(|k| set.get(k).map(|p| &p.value))
    }

    fn add(&mut self, node: &Part<'_, V>) -> Option<()> {
        self.insert(&node.item().value, || node.weak())
    }

    fn insert(&mut self, set: &PropSet<V>, source: impl FnOnce() -> WeakPart<V>) -> Option<()> {
        let input = self.pair(set);
        if !self.sets.iter().any(|(v, _)| self.pair(v) == input) {
            if self.sets.len() == LIMIT { return None; }
            self.sets.push((set.clone(), source()));
        }
        Some(())
    }
}

struct Query<'r, V, F> {
    cache: &'r mut Samples<V>,
    permit: F,
}

impl<V: Value, F: FnMut() -> bool> Query<'_, V, F> {
    fn visit(&mut self, into: &mut Inputs<V>, node: &Part<'_, V>) -> Option<()> {
        if node.summary().changed_mask & keys_mask(&into.keys) == 0 { return into.add(node); }
        if node.count() < MIN_RUNS { return self.collect(into, node); }
        // A weak reference in the entry prevents reuse of this address.
        let address = node.address();
        if let Some(entry) = self.cache.0.as_ref().and_then(|c| c.get(&address))
            && entry.keys == into.keys {
            // The matching root owns every representative, even after a shift.
            return entry.nodes.iter().try_for_each(|rep| rep.visit(|part| into.add(&part)));
        }
        let mut here = Inputs::new(into.keys);
        self.collect(&mut here, node)?;
        let cache = self.cache.0.get_or_insert_with(Box::default);
        if cache.len() == MAX_ENTRIES { prune(cache); }
        let nodes = here.sets.iter().map(|(_, rep)| rep.clone()).collect();
        cache.insert(address, Entry { branch: node.weak(), keys: here.keys, nodes });
        here.sets.into_iter().try_for_each(|(set, rep)| into.insert(&set, || rep))
    }

    fn collect(&mut self, into: &mut Inputs<V>, node: &Part<'_, V>) -> Option<()> {
        (self.permit)().then_some(())?;
        into.add(node)?;
        node.children().try_for_each(|child| self.visit(into, &child))
    }
}

impl<V: Value> Samples<V> {
    /// One representative for every pair of raw values of KEYS in RANGE.
    /// No other key or typed field is represented. Absence differs from
    /// nil. A miss, overflow or an unsupported key can only decline.
    pub fn in_range(
        &mut self, runs: &Runs<PropSet<V>>, range: Range<usize>, keys: [Key; 2], budget: &mut usize,
    ) -> Option<impl ExactSizeIterator<Item = PropSet<V>> + use<V>> {
        self.in_range_while(runs, range, keys, &mut || {
            let Some(left) = budget.checked_sub(1) else { return false };
            *budget = left;
            true
        })
    }

    /// As in [`Self::in_range`], asking PERMIT before each uncached
    /// step. A stopped walk retains completed subtrees, never a partial set.
    pub fn in_range_while(
        &mut self, runs: &Runs<PropSet<V>>, range: Range<usize>, keys: [Key; 2], permit: &mut dyn FnMut() -> bool,
    ) -> Option<impl ExactSizeIterator<Item = PropSet<V>> + use<V>> {
        if !keys.into_iter().all(key_is_exact_bit) || range.is_empty() || range.end > runs.len() {
            return None;
        }
        let mut set = Inputs::new(keys);
        let mut query = Query { cache: self, permit };
        runs.tree.cover(range, |part| match part {
            Cover::Whole(node) => query.visit(&mut set, &node),
            Cover::Item(node, _) => set.add(&node),
        })?;
        Some(set.sets.into_iter().map(|(value, _)| value))
    }
}

#[cfg(test)]
mod tests;
