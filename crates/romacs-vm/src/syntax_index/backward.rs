//! Backward list scans (`count < 0`) folded right-to-left over `SyntaxIndex`.
//!
//! Symmetric to [`super::forward`]: at each leaf's right boundary the scan
//! folds the largest B-tree node whose [`BwdExcursion`] or [`BwdExact`] summary
//! fits (and whose left [`BwdBoundary`] precondition holds at the node's start).
//! Otherwise it reads the leaf with [`Scanner::lists_backward_leaf`] and records
//! the resulting backward summary when the leaf was crossed cleanly.

use super::forward::{Look, READY, leaf_mut};
use super::{
    Context, Decline, Entry, FANOUT, Key, Node, ParseState, Scanner, Span, Stats, Summary,
    SyntaxIndex, Text, offset, position, summary,
};
use crate::syntax_scan::{Halt, Scan, ScanAt, Stopped};
use crate::syntax_summary::lists::backward::{
    self as bwd_summary, BwdBoundary, BwdExact, BwdExcursion, BwdFlags, BwdKey, BwdLeafStep, BwdMode,
};

type Run = Result<Option<i64>, Stopped<Box<Scan>>>;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Inspect { Ready, Cold(usize), No }

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum NodeInspect { Cached(Key), Cold(Option<Key>, usize), No }

trait TopPrefix<T: Text> {
    fn inspect(&mut self, context: u8, scanner: &Scanner<'_, T>, key: Key, limit: usize) -> Inspect;
    fn verify(&mut self, stats: &mut Stats, context: u8, scanner: &mut Scanner<'_, T>, key: Key, budget: &mut usize, polled: &mut bool) -> bool;
}

struct RootPrefix(bool);

impl<T: Text> TopPrefix<T> for RootPrefix {
    fn inspect(&mut self, _: u8, _: &Scanner<'_, T>, _: Key, _: usize) -> Inspect {
        if self.0 { Inspect::Ready } else { Inspect::No }
    }
    fn verify(&mut self, _: &mut Stats, _: u8, _: &mut Scanner<'_, T>, _: Key, _: &mut usize, _: &mut bool) -> bool { self.0 }
}

struct LevelPrefix<'a, T: Text> {
    parent: &'a mut dyn TopPrefix<T>,
    left: &'a mut [Node],
    level_start: usize,
    child_start: usize,
    from: usize,
    cache: &'a mut [Option<bool>; FANOUT + 1],
}

impl<T: Text> LevelPrefix<'_, T> {
    fn cache_get(&self, idx: usize) -> Option<bool> { self.cache.get(idx).copied().flatten() }
    fn cache_set(&mut self, idx: usize, ok: bool) {
        if let Some(slot) = self.cache.get_mut(idx) { *slot = Some(ok); }
    }

    fn origin(&self) -> Option<(bool, usize, usize)> {
        if self.child_start < self.from { return None; }
        if self.child_start == self.from { return Some((false, self.left.len(), self.child_start)); }
        if self.level_start >= self.from { return Some((self.level_start > self.from, 0, self.level_start)); }
        let mut pos = self.level_start;
        for (i, child) in self.left.iter().enumerate() {
            pos += child.chars;
            if pos == self.from { return Some((false, i + 1, pos)); }
        }
        None
    }

    fn inspect_parent(&mut self, context: u8, scanner: &Scanner<'_, T>, key: Key, limit: usize) -> Inspect {
        match self.cache_get(0) {
            Some(true) => Inspect::Ready,
            Some(false) => Inspect::No,
            None => match self.parent.inspect(context, scanner, key, limit) {
                Inspect::Ready => { self.cache_set(0, true); Inspect::Ready }
                Inspect::Cold(n) => Inspect::Cold(n),
                Inspect::No => { self.cache_set(0, false); Inspect::No }
            },
        }
    }

    fn inspect_siblings(&mut self, (base, mut pos): (usize, usize), (context, key, limit): (u8, Key, usize), scanner: &Scanner<'_, T>, (mut cold, mut any_cold): (usize, bool)) -> Inspect {
        for offset in 0..self.left.len() - base {
            let k = base + offset + 1;
            let end = pos + self.left[base + offset].chars;
            if let Some(ok) = self.cache_get(k) {
                if !ok { return Inspect::No; }
                pos = end;
                continue;
            }
            match inspect_node(&mut self.left[base + offset], pos, (context, key, limit), scanner, cold) {
                NodeInspect::Cached(exit) if exit == key => if !any_cold { self.cache_set(k, true); },
                NodeInspect::Cached(_) => { self.cache_set(k, false); return Inspect::No; }
                NodeInspect::Cold(Some(exit), _) if exit != key => { self.cache_set(k, false); return Inspect::No; }
                NodeInspect::Cold(_, n) => { any_cold = true; cold = n; }
                NodeInspect::No => return Inspect::No,
            }
            pos = end;
        }
        if any_cold { Inspect::Cold(cold) } else { Inspect::Ready }
    }
}

impl<T: Text> TopPrefix<T> for LevelPrefix<'_, T> {
    fn inspect(&mut self, context: u8, scanner: &Scanner<'_, T>, key: Key, limit: usize) -> Inspect {
        let idx = self.left.len();
        if let Some(ok) = self.cache_get(idx) { return if ok { Inspect::Ready } else { Inspect::No }; }
        let Some((need_parent, base, pos)) = self.origin() else { self.cache_set(idx, false); return Inspect::No; };
        let state = if need_parent {
            match self.inspect_parent(context, scanner, key, limit) {
                Inspect::Ready => (0, false),
                Inspect::Cold(n) => (n, true),
                Inspect::No => { self.cache_set(idx, false); return Inspect::No; }
            }
        } else { (0, false) };
        let result = self.inspect_siblings((base, pos), (context, key, limit), scanner, state);
        match result {
            Inspect::Ready => self.cache_set(idx, true),
            Inspect::No => self.cache_set(idx, false),
            Inspect::Cold(_) => {}
        }
        result
    }

    fn verify(&mut self, stats: &mut Stats, context: u8, scanner: &mut Scanner<'_, T>, key: Key, budget: &mut usize, polled: &mut bool) -> bool {
        let idx = self.left.len();
        if let Some(ok) = self.cache_get(idx) { return ok; }
        let Some((need_parent, base, mut pos)) = self.origin() else { self.cache_set(idx, false); return false; };
        if need_parent && self.cache_get(0) != Some(true) {
            let ok = self.parent.verify(stats, context, scanner, key, budget, polled);
            self.cache_set(0, ok);
            if !ok { self.cache_set(idx, false); return false; }
        }
        for offset in 0..self.left.len() - base {
            let k = base + offset + 1;
            let end = pos + self.left[base + offset].chars;
            if self.cache_get(k) == Some(true) { pos = end; continue; }
            let child = &mut self.left[base + offset];
            let ok = span_bounded(stats, scanner, (child, pos, context), key, (budget, polled))
                .is_some_and(|s| s.exit() == key);
            self.cache_set(k, ok);
            if !ok { self.cache_set(idx, false); return false; }
            pos = end;
        }
        self.cache_set(idx, true);
        true
    }
}

struct TopCtx<'a, T: Text> {
    prefix: &'a mut dyn TopPrefix<T>,
    node_start: usize,
    from: usize,
    budget: &'a mut usize,
    polled: &'a mut bool,
    #[expect(clippy::option_option, reason = "outer None is uncomputed, inner None means prefix is unavailable")]
    compose_cap: Option<Option<usize>>,
}

impl<'a, T: Text> TopCtx<'a, T> {
    fn new(prefix: &'a mut dyn TopPrefix<T>, node_start: usize, from: usize, budget: &'a mut usize, polled: &'a mut bool) -> Self {
        Self { prefix, node_start, from, budget, polled, compose_cap: None }
    }

    fn compose_limit(&mut self, context: u8, scanner: &Scanner<'_, T>, key: Key) -> Option<usize> {
        *self.compose_cap.get_or_insert_with(|| {
            if self.node_start == self.from { return Some(*self.budget); }
            match self.prefix.inspect(context, scanner, key, *self.budget) {
                Inspect::Ready => Some(*self.budget),
                Inspect::Cold(cold) => Some(self.budget.saturating_sub(cold)),
                Inspect::No => None,
            }
        })
    }

    fn charge_compose(&mut self, spent: usize) {
        if let Some(Some(cap)) = &mut self.compose_cap { *cap = cap.saturating_sub(spent); }
        *self.budget = self.budget.saturating_sub(spent);
    }

    fn check_prefix(&mut self, stats: &mut Stats, context: u8, scanner: &mut Scanner<'_, T>) -> bool {
        if *self.polled { return false; }
        if self.node_start == self.from { return true; }
        let key = top_key();
        match self.prefix.inspect(context, scanner, key, *self.budget) {
            Inspect::Ready => true,
            Inspect::No => false,
            Inspect::Cold(_) => self.prefix.verify(stats, context, scanner, key, self.budget, self.polled),
        }
    }
}

fn bwd_flags<T: Text>(scanner: &Scanner<'_, T>, sexpflag: bool) -> BwdFlags {
    BwdFlags {
        sexpflag,
        ignore_comments: scanner.options.ignore_comments,
        multibyte_symbol: scanner.options.multibyte_syntax_as_symbol,
        comment_start: scanner.options.comment_start,
    }
}

fn top_key() -> Key { Key::of(&ParseState::default()) }

fn node_ready_for_top<T: Text>(node: &Node, end: usize, context: u8, scanner: &Scanner<'_, T>) -> bool {
    if node.raw || node.unchecked & (1 << context) != 0 { return false; }
    let end_pos = position(end);
    if scanner.options.propertize_done.is_some_and(|done| done <= end_pos) { return false; }
    true
}

fn cached_parse_span(node: &mut Node, context: u8, key: Key) -> Option<&Span> {
    let slot = (key, None);
    let at = node.spans.iter().position(|e| matches!(e, Entry::Parse(owner, kept, _) if *owner == context && *kept == slot))?;
    let at = node.hit(at);
    Some(node.parse_span(at))
}

#[expect(clippy::option_option, reason = "outer None is cache miss, inner None is cached Span::Deep")]
fn cached_parse_exit(node: &mut Node, context: u8, key: Key) -> Option<Option<Key>> {
    Some(match cached_parse_span(node, context, key)? {
        Span::Exact(summary) => Some(summary.exit()),
        Span::Deep => None,
    })
}

/// Inspect `node` (at `[start, start + node.chars)`) for actual cold leaf chars
/// needed to compute `Entry::Parse(context, (key, None))`, short-circuiting as
/// soon as `cold > limit`.
fn inspect_node<T: Text>(node: &mut Node, start: usize, (context, key, limit): (u8, Key, usize), scanner: &Scanner<'_, T>, mut cold: usize) -> NodeInspect {
    if !node_ready_for_top(node, start + node.chars, context, scanner) { return NodeInspect::No; }
    if let Some(exit) = cached_parse_exit(node, context, key) { return exit.map_or(NodeInspect::No, NodeInspect::Cached); }
    if node.is_leaf() {
        if node.unsafe_ends & (1 << context) != 0 { return NodeInspect::No; }
        cold = cold.saturating_add(node.chars);
        return if cold > limit { NodeInspect::No } else { NodeInspect::Cold(None, cold) };
    }
    let (mut pos, mut cur_key) = (start, Some(key));
    for child in &mut node.children {
        let chars = child.chars;
        match inspect_node(child, pos, (context, cur_key.unwrap_or(key), limit), scanner, cold) {
            NodeInspect::Cached(next) => cur_key = cur_key.map(|_| next),
            NodeInspect::Cold(next, n) => { cold = n; cur_key = cur_key.and(next); }
            NodeInspect::No => return NodeInspect::No,
        }
        pos += chars;
    }
    NodeInspect::Cold(cur_key, cold)
}

fn span_bounded<T: Text>(stats: &mut Stats, scanner: &mut Scanner<'_, T>, (node, start, context): (&mut Node, usize, u8), key: Key, (budget, polled): (&mut usize, &mut bool)) -> Option<Summary> {
    if *polled || !node_ready_for_top(node, start + node.chars, context, scanner) { return None; }
    if let Some(span) = cached_parse_span(node, context, key) {
        return match span { Span::Exact(s) => Some(s.clone()), Span::Deep => None };
    }
    if node.is_leaf() { return span_leaf_bounded(stats, scanner, (node, start, context), key, (budget, polled)); }
    span_inner_bounded(stats, scanner, (node, start, context), key, (budget, polled))
}

fn span_leaf_bounded<T: Text>(stats: &mut Stats, scanner: &mut Scanner<'_, T>, (node, start, context): (&mut Node, usize, u8), key: Key, (budget, polled): (&mut usize, &mut bool)) -> Option<Summary> {
    if node.unsafe_ends & (1 << context) != 0 {
        SyntaxIndex::remember(stats, node, Entry::Parse(context, (key, None), Span::Deep));
        return None;
    }
    if node.chars > *budget { return None; }
    *budget -= node.chars;
    stats.leaf_scans += 1;
    let span = match summary::summarize(scanner, scanner.text.pos(position(start)), position(start + node.chars), key, None) {
        Ok(span) => span,
        Err(Halt::Poll) => { *polled = true; return None; }
        Err(_) => return None,
    };
    let result = match &span { Span::Exact(s) => Some(s.clone()), Span::Deep => None };
    SyntaxIndex::remember(stats, node, Entry::Parse(context, (key, None), span));
    result
}

fn span_inner_bounded<T: Text>(stats: &mut Stats, scanner: &mut Scanner<'_, T>, (node, start, context): (&mut Node, usize, u8), key: Key, (budget, polled): (&mut usize, &mut bool)) -> Option<Summary> {
    let (mut at, mut entry, mut whole) = (start, key, None::<Summary>);
    for child in &mut node.children {
        let chars = child.chars;
        let next = span_bounded(stats, scanner, (child, at, context), entry, (budget, polled))?;
        entry = next.exit();
        whole = match whole {
            None => Some(next),
            Some(so_far) => {
                stats.composed += 1;
                let off = u32::try_from(at - start).ok()?;
                let Some(joined) = summary::compose(&so_far, &next, off) else {
                    SyntaxIndex::remember(stats, node, Entry::Parse(context, (key, None), Span::Deep));
                    return None;
                };
                Some(joined)
            }
        };
        at += chars;
    }
    let whole = whole?;
    SyntaxIndex::remember(stats, node, Entry::Parse(context, (key, None), Span::Exact(whole.clone())));
    Some(whole)
}

/// Whether `node` (at `[start, start + node.chars)`) preserves top-level
/// `ParseState` (`TOP_KEY -> TOP_KEY`), consulting cached `Entry::Parse` first
/// and bounding actual cold leaf parses by `top`'s remaining compose budget.
fn preserves_top<T: Text>(stats: &mut Stats, context: u8, scanner: &mut Scanner<'_, T>, (node, start): (&mut Node, usize), top: &mut TopCtx<'_, T>) -> bool {
    if *top.polled || !node_ready_for_top(node, start + node.chars, context, scanner) { return false; }
    let key = top_key();
    if let Some(exit) = cached_parse_exit(node, context, key) { return exit == Some(key); }
    let Some(cap) = top.compose_limit(context, scanner, key) else { return false; };
    let cap = cap.min(*top.budget);
    match inspect_node(node, start, (context, key, cap), scanner, 0) {
        NodeInspect::No => return false,
        NodeInspect::Cached(exit) => return exit == key,
        NodeInspect::Cold(Some(exit), _) if exit != key => return false,
        NodeInspect::Cold(..) => {}
    }
    let mut local = cap;
    let ok = span_bounded(stats, scanner, (node, start, context), key, (&mut local, top.polled))
        .is_some_and(|s| s.exit() == key);
    top.charge_compose(cap - local);
    ok
}

impl SyntaxIndex {
    /// Fold a backward list scan (`scan.count < 0`) over the index.
    pub(super) fn scan_lists_backward<T: Text>(
        &mut self,
        scanner: &mut Scanner<'_, T>,
        (chars, context): (usize, Context),
        scan: Scan,
        sexpflag: bool,
    ) -> Run {
        let mut folds = 0u64;
        let run = self.bwd_drive(scanner, (chars, context), scan, sexpflag, &mut folds);
        if matches!(run, Err(Stopped { halt: Halt::Poll, .. })) {
            self.stats.list_declined[Decline::Quit as usize] += 1;
        } else if folds > 0 {
            self.stats.list_served += 1;
        } else {
            self.stats.list_declined[Decline::Short as usize] += 1;
        }
        run
    }

    fn bwd_drive<T: Text>(
        &mut self,
        scanner: &mut Scanner<'_, T>,
        (chars, context): (usize, Context),
        mut scan: Scan,
        sexpflag: bool,
        folds: &mut u64,
    ) -> Run {
        let begv_off = offset(scanner.begv.char);
        let origin = offset(scan.from.char);
        let mut cold_spent = 0usize;
        let flags = bwd_flags(scanner, sexpflag);
        let mut slot = None;
        loop {
            let at = offset(scan.from.char);
            if at <= begv_off { return scanner.lists(scan, sexpflag); }
            let (leaf_start, leaf_chars, raw) = if self.root.is_some() { self.leaf_at(at - 1) } else { (0, chars, true) };
            let leaf_end = leaf_start + leaf_chars;
            let mut recordable = None;
            if scan.at == ScanAt::Top && (raw || (at == leaf_end && leaf_start >= begv_off)) {
                let Some(ctx) = slot else { slot = Some(self.prepare(chars, context.clone())); continue; };
                if self.ready_backward(scanner, ctx, (begv_off, leaf_start, at), raw) { continue; }
                recordable = (!raw && self.leaf_ready(ctx, leaf_start)).then_some(ctx);
                if !raw && at == leaf_end && leaf_start >= begv_off {
                    let mut budget = origin.saturating_sub(at).saturating_mul(8).saturating_sub(cold_spent);
                    let start_budget = budget;
                    let (reached, polled) = self.fold_backward_from(scanner, ctx, &mut scan, (begv_off, at), flags, (folds, &mut budget));
                    cold_spent += start_budget - budget;
                    if polled { return Err(Stopped { halt: Halt::Poll, suspended: Some(Box::new(scan)) }); }
                    if reached < at { continue; }
                }
            }
            if leaf_start <= begv_off { return scanner.lists(scan, sexpflag); }
            let entry = recordable.filter(|_| scan.at == ScanAt::Top && at == leaf_end).map(|ctx| {
                (scan.low, scan.assigned) = (scan.depth, None);
                (ctx, scan)
            });
            match scanner.lists_backward_leaf(scan, sexpflag, position(leaf_start))? {
                BwdLeafStep::Done(res) => return Ok(res),
                BwdLeafStep::Reached { scan: next_scan, boundary } => {
                    if let Some((ctx, entry_scan)) = entry && let Some(bound) = boundary {
                        self.record_bwd_leaf(ctx, leaf_start, (&entry_scan, &next_scan), flags, bound);
                    }
                    if scanner.text.stop_uncounted() {
                        return Err(Stopped { halt: Halt::Poll, suspended: Some(Box::new(next_scan)) });
                    }
                    scan = next_scan;
                }
            }
        }
    }

    fn ready_backward<T: Text>(
        &mut self,
        scanner: &Scanner<'_, T>,
        ctx: u8,
        (begv_off, leaf_start, at): (usize, usize, usize),
        raw: bool,
    ) -> bool {
        let probe = if !raw && leaf_start > begv_off { leaf_start - 1 } else { at - 1 };
        if !(raw || self.pending(ctx, probe).is_some_and(|p| p.start < at)) {
            return false;
        }
        let base = if raw { at } else { leaf_start };
        let ready_from = base.saturating_sub(READY * self.leaf).max(begv_off);
        self.ready(scanner, ctx, (ready_from, at))
    }

    fn record_bwd_leaf(
        &mut self,
        context: u8,
        start: usize,
        (entry, exit): (&Scan, &Scan),
        flags: BwdFlags,
        boundary: BwdBoundary,
    ) {
        let Some((key, exact, excursion)) = bwd_summary::recorded(entry, exit, flags, boundary) else { return };
        let Self { root: Some(root), stats, has_bwd_top_level, .. } = self else { return };
        let leaf = leaf_mut(root, start);
        if leaf.raw || (leaf.unchecked | leaf.unsafe_ends) & (1 << context) != 0 {
            return;
        }
        if boundary.top_level { *has_bwd_top_level = true; }
        let look = Look { context };
        stats.leaf_scans += 1;
        Self::remember(stats, leaf, Entry::BwdExact(context, key, Some(exact)));
        if let Some(excursion) = excursion && Self::kept_bwd_excursion(look, leaf, key.mode).is_none() {
            Self::remember(stats, leaf, Entry::BwdExcursion(context, key.mode, Some(excursion)));
        }
    }

    fn fold_backward_from<T: Text>(
        &mut self,
        scanner: &mut Scanner<'_, T>,
        context: u8,
        scan: &mut Scan,
        range: (usize, usize),
        flags: BwdFlags,
        (folds, budget): (&mut u64, &mut usize),
    ) -> (usize, bool) {
        let Self { root: Some(root), stats, has_bwd_top_level, .. } = self else { unreachable!("prepared") };
        let look = Look { context };
        let mut polled = false;
        let reached = if *has_bwd_top_level {
            let mut root_prefix = RootPrefix(range.0 == 0);
            Self::fold_bwd_top(stats, look, scanner, (root, 0), (range, &mut root_prefix), (scan, flags), (folds, budget, &mut polled))
        } else {
            Self::fold_backward(root, 0, range, &mut |node, start| {
                if polled { return false; }
                let mut root_prefix = RootPrefix(start == range.0);
                let mut zero = 0usize;
                let mut top = TopCtx::new(&mut root_prefix, start, range.0, &mut zero, &mut polled);
                let folded = Self::fold_bwd_node(stats, look, scanner, (node, start), &mut top, (scan, flags));
                if folded {
                    *folds += 1;
                    polled = polled || scanner.text.stop_uncounted();
                }
                folded
            })
        };
        (reached, polled)
    }

    fn fold_bwd_top<T: Text>(
        stats: &mut Stats,
        look: Look,
        scanner: &mut Scanner<'_, T>,
        (node, start): (&mut Node, usize),
        ((from, to), prefix): ((usize, usize), &mut dyn TopPrefix<T>),
        (scan, flags): (&mut Scan, BwdFlags),
        (folds, budget, polled): (&mut u64, &mut usize, &mut bool),
    ) -> usize {
        let end = start + node.chars;
        if from <= start && end <= to {
            let mut top = TopCtx::new(prefix, start, from, budget, polled);
            if !*top.polled && Self::fold_bwd_node(stats, look, scanner, (node, start), &mut top, (scan, flags)) {
                *folds += 1;
                *polled = *polled || scanner.text.stop_uncounted();
                return start;
            }
            if *polled || node.is_leaf() { return end; }
        }
        let mut cache = [None; FANOUT + 1];
        let mut at = end;
        for idx in (0..node.children.len()).rev() {
            let (left, rest) = node.children.split_at_mut(idx);
            let child = &mut rest[0];
            let child_start = at - child.chars;
            if from < at && child_start < to {
                let mut child_prefix = LevelPrefix { parent: prefix, left, level_start: start, child_start, from, cache: &mut cache };
                let reached = Self::fold_bwd_top(stats, look, scanner, (child, child_start), ((from, to), &mut child_prefix), (scan, flags), (folds, budget, polled));
                if *polled || reached > child_start.max(from) { return reached; }
            }
            at = child_start;
        }
        start.max(from)
    }

    fn fold_bwd_node<T: Text>(
        stats: &mut Stats,
        look: Look,
        scanner: &mut Scanner<'_, T>,
        (node, start): (&mut Node, usize),
        top: &mut TopCtx<'_, T>,
        (scan, flags): (&mut Scan, BwdFlags),
    ) -> bool {
        if scan.at != ScanAt::Top || *top.polled { return false; }
        let mode = BwdMode::of(scan, flags);
        let key = BwdKey::of(scan, mode);
        let chars = node.chars;
        let start_pos = scanner.text.pos(position(start));
        let ok_bound = |scanner: &mut Scanner<'_, T>, b: BwdBoundary, stats: &mut Stats, top: &mut TopCtx<'_, T>| {
            scanner.satisfies_bwd_boundary(position(start), b.local, flags.multibyte_symbol)
                && (!b.top_level || top.check_prefix(stats, look.context, scanner))
        };
        if scan.depth >= 1
            && let Some(Some(span)) = Self::bwd_excursion(stats, look, scanner, (&mut *node, start), mode, top)
            && span.fits(scan.depth)
            && ok_bound(scanner, span.boundary(), stats, top)
        {
            span.apply(scan, start_pos);
            stats.folds[0] += 1;
        } else if !*top.polled
            && let Some(Some(span)) = Self::bwd_exact(stats, look, scanner, (&mut *node, start), key, top)
            && span.fits(scan.count)
            && ok_bound(scanner, span.boundary(), stats, top)
        {
            span.apply(scan, start_pos);
            stats.folds[1] += 1;
        } else {
            return false;
        }
        stats.skipped += u64::try_from(chars).unwrap_or(u64::MAX);
        true
    }

    #[expect(clippy::option_option, reason = "outer None is cache miss, inner None is cached unsafe leaf")]
    fn bwd_excursion<T: Text>(
        stats: &mut Stats,
        look: Look,
        scanner: &mut Scanner<'_, T>,
        (node, start): (&mut Node, usize),
        mode: BwdMode,
        top: &mut TopCtx<'_, T>,
    ) -> Option<Option<BwdExcursion>> {
        let kept = node.spans.iter().position(|entry| {
            matches!(entry, Entry::BwdExcursion(owner, kept, _) if *owner == look.context && *kept == mode)
        });
        if let Some(at) = kept {
            let at = node.hit(at);
            let Entry::BwdExcursion(.., span) = &node.spans[at] else { unreachable!("a backward excursion") };
            return Some(*span);
        }
        if node.is_leaf() {
            if node.raw || node.unchecked & (1 << look.context) != 0 { return None; }
            return (node.unsafe_ends & (1 << look.context) != 0).then_some(None);
        }
        let (mut at, mut entry, mut whole) = (start + node.chars, mode, None::<BwdExcursion>);
        for child in node.children.iter_mut().rev() {
            if *top.polled { return None; }
            let child_start = at - child.chars;
            let Some(next) = Self::bwd_excursion(stats, look, scanner, (child, child_start), entry, top)? else {
                return Some(None);
            };
            if let Some(so_far) = whole {
                let bound = so_far.boundary();
                if !scanner.satisfies_bwd_boundary(position(at), bound.local, mode.flags.multibyte_symbol)
                    || (bound.top_level && !preserves_top(stats, look.context, scanner, (child, child_start), top))
                {
                    return None;
                }
                stats.composed += 1;
                whole = Some(so_far.then(next));
            } else {
                whole = Some(next);
            }
            entry = next.exit_mode(entry);
            at = child_start;
        }
        Self::remember(stats, node, Entry::BwdExcursion(look.context, mode, whole));
        Some(whole)
    }

    #[expect(clippy::option_option, reason = "outer None is cache miss, inner None is cached unsafe leaf")]
    fn bwd_exact<T: Text>(
        stats: &mut Stats,
        look: Look,
        scanner: &mut Scanner<'_, T>,
        (node, start): (&mut Node, usize),
        key: BwdKey,
        top: &mut TopCtx<'_, T>,
    ) -> Option<Option<BwdExact>> {
        let kept = node.spans.iter().position(|entry| {
            matches!(entry, Entry::BwdExact(owner, kept, _) if *owner == look.context && *kept == key)
        });
        if let Some(at) = kept {
            let at = node.hit(at);
            let Entry::BwdExact(.., span) = &node.spans[at] else { unreachable!("a backward exact entry") };
            return Some(*span);
        }
        if let Some(Some(exc)) = Self::kept_bwd_excursion(look, node, key.mode)
            && let Some(span) = exc.at(key)
        {
            return Some(Some(span));
        }
        if node.is_leaf() {
            if node.raw || node.unchecked & (1 << look.context) != 0 { return None; }
            return (node.unsafe_ends & (1 << look.context) != 0).then_some(None);
        }
        let (mut at, mut entry, mut whole) = (start + node.chars, key, None::<BwdExact>);
        for child in node.children.iter_mut().rev() {
            if *top.polled { return None; }
            let child_start = at - child.chars;
            let child_chars = child.chars;
            let Some(next) = Self::bwd_exact(stats, look, scanner, (child, child_start), entry, top)? else {
                return Some(None);
            };
            whole = match whole {
                None => Some(next),
                Some(so_far) => {
                    let bound = so_far.boundary();
                    if !scanner.satisfies_bwd_boundary(position(at), bound.local, key.mode.flags.multibyte_symbol)
                        || (bound.top_level && !preserves_top(stats, look.context, scanner, (child, child_start), top))
                    {
                        return None;
                    }
                    stats.composed += 1;
                    u32::try_from(child_chars).ok().and_then(|chars| so_far.then(next, chars))
                }
            };
            if whole.is_none() { return Some(None); }
            entry = next.exit();
            at = child_start;
        }
        Self::remember(stats, node, Entry::BwdExact(look.context, key, whole));
        Some(whole)
    }

    #[expect(clippy::option_option, reason = "outer None is cache miss, inner None is cached unsafe leaf")]
    fn kept_bwd_excursion(look: Look, node: &Node, mode: BwdMode) -> Option<Option<BwdExcursion>> {
        node.spans.iter().find_map(|entry| match entry {
            Entry::BwdExcursion(owner, kept, span) if *owner == look.context && *kept == mode => Some(*span),
            _ => None,
        })
    }
}
