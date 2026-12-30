//! Run the structural query over one borrowed tree generation.
use super::model::{
    Alternative, CaptureId, ERROR, Field, Operation, Program, Start, Step, StepId, Symbol, WILDCARD,
};
use std::cmp::Ordering;

pub(super) trait Node: Copy + Eq {
    fn symbol(self) -> Symbol;
    fn named(self) -> bool;
    fn missing(self) -> bool;
    fn span(self) -> Span;
    fn has_field(self, field: Field) -> bool;
}

pub(super) trait Cursor {
    type Node: Node;

    fn node(&self) -> Self::Node;
    fn parent_node(&self) -> Option<Self::Node>;
    fn status(&self) -> Status;
    fn repetition(&self) -> Option<Symbol>;
    fn first_child(&mut self) -> Movement;
    fn next_sibling(&mut self) -> Movement;
    fn parent(&mut self) -> bool;
}

#[derive(Clone, Copy, Eq, PartialEq)]
pub(super) struct Span {
    pub start: u32,
    pub end: u32,
}

impl Span {
    fn overlaps(self, range: Self) -> bool {
        self.start < range.end
            && (self.end > range.start || (self.end == range.start && self.start == self.end))
    }
}

pub(super) enum Movement {
    None,
    Visible,
    Hidden,
}

pub(super) struct Status {
    pub field: Option<Field>,
    pub later: bool,
    pub later_named: bool,
    pub later_field: bool,
    pub supertypes: [Symbol; 8],
}

#[derive(Clone, Copy, Eq, PartialEq)]
struct Capture<N> {
    node: N,
    id: CaptureId,
    span: Span,
}

pub(crate) struct Match<N> {
    pub pattern: u32,
    pub captures: Vec<(N, CaptureId)>,
}

#[derive(Clone, Copy)]
struct State {
    start_depth: u32,
    pattern: u32,
    step: StepId,
    parent: Option<StepId>,
    captures: Option<usize>,
    seeking_immediate: bool,
    skipped_repeat: bool,
    has_longer_alternative: bool,
}

struct Lists<N> {
    slots: Vec<Vec<Capture<N>>>,
    free: Vec<usize>,
}

impl<N: Copy> Lists<N> {
    fn new() -> Self {
        Self {
            slots: Vec::new(),
            free: Vec::new(),
        }
    }

    fn alloc(&mut self) -> usize {
        if let Some(slot) = self.free.pop() {
            return slot;
        }
        let slot = self.slots.len();
        self.slots.push(Vec::new());
        slot
    }

    fn release(&mut self, slot: Option<usize>) {
        if let Some(slot) = slot {
            self.slots[slot].clear();
            self.free.push(slot);
        }
    }

    fn get(&self, slot: Option<usize>) -> &[Capture<N>] {
        slot.map_or(&[], |slot| self.slots[slot].as_slice())
    }

    fn duplicate(&mut self, slot: Option<usize>) -> Option<usize> {
        let slot = slot?;
        let copy = self.alloc();
        let mut buffer = std::mem::take(&mut self.slots[copy]);
        buffer.extend_from_slice(&self.slots[slot]);
        self.slots[copy] = buffer;
        Some(copy)
    }

    fn push(&mut self, state: &mut State, capture: Capture<N>) {
        let slot = *state.captures.get_or_insert_with(|| self.alloc());
        self.slots[slot].push(capture);
    }
}

struct Walker<'a, C: Cursor, N, Project> {
    program: &'a Program,
    cursor: C,
    depth: u32,
    visible: bool,
    range: Span,
    unrestricted: bool,
    wildcards: usize,
    rootless: bool,
    active: Vec<State>,
    branches: Vec<State>,
    lists: Lists<C::Node>,
    output: Vec<Match<N>>,
    project: Project,
}

pub(super) fn matches<C: Cursor, N>(
    program: &Program,
    cursor: C,
    (start, end): (u32, u32),
    mut stop: Option<&mut dyn FnMut() -> bool>,
    project: impl Fn(C::Node) -> N,
) -> Option<Vec<Match<N>>> {
    let mut walker = cursor_for_range(program, cursor, start, end, project);
    let mut work = 0;
    let mut entering = true;
    loop {
        if let Some(stop) = &mut stop {
            work += 1 + walker.active.len();
            if work >= 100 {
                work = 0;
                if stop() {
                    return None;
                }
            }
        }
        entering = if entering {
            walker.enter()
        } else {
            match walker.exit() {
                Some(entering) => entering,
                None => break,
            }
        };
    }
    if stop.is_some_and(|stop| stop()) {
        return None;
    }
    Some(walker.output)
}

fn cursor_for_range<C: Cursor, N, Project>(
    program: &Program,
    cursor: C,
    start: u32,
    end: u32,
    project: Project,
) -> Walker<'_, C, N, Project> {
    let end = if end == 0 { u32::MAX } else { end };
    let range = if start <= end {
        Span { start, end }
    } else {
        Span {
            start: 0,
            end: u32::MAX,
        }
    };
    let unrestricted =
        range.start == 0 && range.end == u32::MAX && cursor.node().span().end < u32::MAX;
    Walker {
        program,
        cursor,
        range,
        depth: 0,
        visible: true,
        unrestricted,
        wildcards: program
            .starts
            .partition_point(|entry| entry.symbol == WILDCARD),
        rootless: program.starts.iter().any(|start| !start.rooted),
        active: Vec::new(),
        branches: Vec::new(),
        lists: Lists::new(),
        output: Vec::new(),
        project,
    }
}

impl<C: Cursor, N, Project: Fn(C::Node) -> N> Walker<'_, C, N, Project> {
    fn enter(&mut self) -> bool {
        let parent = (!self.unrestricted || (self.visible && self.rootless))
            .then(|| self.cursor.parent_node())
            .flatten();
        let node = self.cursor.node();
        let span = (!self.unrestricted).then(|| node.span());
        let parent_overlaps =
            self.unrestricted || parent.is_none_or(|node| node.span().overlaps(self.range));
        let overlaps = self.unrestricted
            || (parent_overlaps && span.is_some_and(|span| span.overlaps(self.range)));
        if self.visible
            && (overlaps || !self.active.is_empty() || (self.rootless && parent_overlaps))
        {
            let symbol = node.symbol();
            let exact = if symbol == WILDCARD {
                0..0
            } else {
                self.program.exact_starts(symbol)
            };
            let has_wildcards = self.wildcards != 0 && symbol != ERROR;
            let has_exact = !exact.is_empty();
            if !self.active.is_empty() || has_wildcards || has_exact {
                // HOST(pure): a query cursor's state, not a process's
                let status = self.cursor.status();
                let rootless = parent_overlaps && parent.is_none_or(|node| node.symbol() != ERROR);
                self.start(symbol, exact, &status, overlaps, rootless);
                if !self.active.is_empty() {
                    self.advance(node, parent, symbol, &status);
                    self.reduce();
                }
            }
        }
        let descend = overlaps
            || self.pending_descendant()
            || self.rootless_repetition(parent_overlaps, span.map_or(0, |span| span.end));
        if descend { self.descend() } else { false }
    }

    fn descend(&mut self) -> bool {
        match self.cursor.first_child() {
            Movement::None => return false,
            Movement::Visible => {
                self.visible = true;
                self.depth += 1;
            }
            Movement::Hidden => self.visible = false,
        }
        true
    }

    fn pending_descendant(&self) -> bool {
        self.active.iter().any(|state| {
            let step = &self.program.steps[state.step];
            !matches!(step.operation, Operation::Accept)
                && state.start_depth + step.depth > self.depth
        })
    }

    fn rootless_repetition(&self, parent_overlaps: bool, node_end: u32) -> bool {
        if self.visible || !parent_overlaps {
            return false;
        }
        if self.rootless {
            return self
                .cursor
                .repetition()
                .is_none_or(|symbol| self.program.repetitions.binary_search(&symbol).is_ok());
        }
        // A hidden non-repetition ending right at `range.start` can still hold
        // a zero-width visible node at `range.start`.
        node_end == self.range.start
            && self.range.start < self.range.end
            && self.cursor.repetition().is_none()
    }

    fn exit(&mut self) -> Option<bool> {
        if self.visible {
            self.release_finished_descendants();
        }
        if self.skip_siblings() {
            return self.ascend();
        }
        match self.cursor.next_sibling() {
            Movement::Visible => {
                if !self.visible {
                    self.depth += 1;
                }
                self.visible = true;
                Some(true)
            }
            Movement::Hidden => {
                if self.visible {
                    self.depth -= 1;
                }
                self.visible = false;
                Some(true)
            }
            Movement::None => self.ascend(),
        }
    }

    fn ascend(&mut self) -> Option<bool> {
        if !self.cursor.parent() {
            return None;
        }
        if self.visible {
            self.depth = self.depth.saturating_sub(1);
        }
        self.visible = true;
        Some(false)
    }

    fn skip_siblings(&self) -> bool {
        !self.unrestricted
            && self.active.is_empty()
            && self.cursor.node().span().start >= self.range.end
            && !(self.rootless && self.parent_overlaps())
    }

    fn parent_overlaps(&self) -> bool {
        self.cursor
            .parent_node()
            .is_none_or(|parent| parent.span().overlaps(self.range))
    }

    fn release_finished_descendants(&mut self) {
        let mut kept = 0;
        for index in 0..self.active.len() {
            let state = self.active[index];
            let step = &self.program.steps[state.step];
            if matches!(step.operation, Operation::Accept)
                && (state.start_depth > self.depth || self.depth == 0)
            {
                self.finish(state);
            } else if !matches!(step.operation, Operation::Accept)
                && state.start_depth + step.depth > self.depth
            {
                self.lists.release(state.captures);
            } else {
                if kept != index {
                    self.active[kept] = state;
                }
                kept += 1;
            }
        }
        self.active.truncate(kept);
    }

    fn start(
        &mut self,
        symbol: Symbol,
        exact: std::ops::Range<usize>,
        status: &Status,
        overlaps: bool,
        rootless: bool,
    ) {
        let starts = &self.program.starts;
        let wildcards = self.wildcards;
        if symbol != ERROR {
            for &start in &starts[..wildcards] {
                if self.can_start(start, status, overlaps, rootless) {
                    self.add_state(start);
                }
            }
        }
        for &start in &starts[exact] {
            if self.can_start(start, status, overlaps, rootless) {
                self.add_state(start);
            }
        }
    }

    fn can_start(&self, start: Start, status: &Status, overlaps: bool, rootless: bool) -> bool {
        let step = &self.program.steps[start.step];
        (if start.rooted { overlaps } else { rootless })
            && (self.depth >= step.depth || matches!(step.operation, Operation::Accept))
            && step.field.is_none_or(|field| status.field == Some(field))
            && (step.symbol != WILDCARD || step.supertype.is_none() || status.supertypes[0] != 0)
    }

    fn add_state(&mut self, start: Start) {
        let step = &self.program.steps[start.step];
        // A predicate-only pattern has already completed. The C cursor
        // orders that empty match after states starting at this node.
        let start_depth = if matches!(step.operation, Operation::Accept) {
            self.depth + 1
        } else {
            self.depth - step.depth
        };
        let mut index = self.active.len();
        while index > 0 {
            let state = self.active[index - 1];
            if state.start_depth == start_depth
                && state.pattern == start.pattern
                && state.step == start.step
            {
                return;
            }
            if (state.start_depth, state.pattern) <= (start_depth, start.pattern) {
                break;
            }
            index -= 1;
        }
        self.active.insert(
            index,
            State {
                start_depth,
                pattern: start.pattern,
                step: start.step,
                parent: start.parent,
                captures: None,
                seeking_immediate: true,
                skipped_repeat: false,
                has_longer_alternative: false,
            },
        );
    }

    fn advance(&mut self, node: C::Node, parent: Option<C::Node>, symbol: Symbol, status: &Status) {
        let mut index = 0;
        while index < self.active.len() {
            self.active[index].has_longer_alternative = false;
            let state = self.active[index];
            let step = &self.program.steps[state.step];
            if matches!(step.operation, Operation::Accept)
                || state.start_depth + step.depth != self.depth
            {
                index += 1;
                continue;
            }
            let later = later_sibling(state, step, node, status);
            if !self.node_matches(step, node, symbol, status) {
                if later {
                    index += 1;
                } else {
                    self.remove(index);
                }
                continue;
            }
            let sibling = (later && (step.contains_captures || self.fallible(state.step)))
                .then(|| self.copy(state));
            index += self.advance_match(index, state, node, parent, status, sibling);
        }
    }

    fn node_matches(&self, step: &Step, node: C::Node, symbol: Symbol, status: &Status) -> bool {
        let kind_matches = if step.symbol == WILDCARD {
            if step.missing {
                node.missing()
            } else {
                symbol != ERROR && (!step.named || node.named())
            }
        } else {
            step.symbol == symbol && (!step.missing || node.missing())
        };
        kind_matches
            && (!step.last || !status.later_named)
            && step
                .supertype
                .is_none_or(|symbol| status.supertypes.contains(&symbol))
            && step.field.is_none_or(|field| status.field == Some(field))
            && self.program.absent[step.absent.clone()]
                .iter()
                .all(|&field| !node.has_field(field))
    }

    fn advance_match(
        &mut self,
        index: usize,
        mut state: State,
        node: C::Node,
        parent: Option<C::Node>,
        status: &Status,
        sibling: Option<State>,
    ) -> usize {
        if let Some(step) = state.parent.take() {
            let Some(parent) = parent else {
                self.remove(index);
                if let Some(sibling) = sibling {
                    self.active.insert(index, sibling);
                    return 1;
                }
                return 0;
            };
            self.capture(&mut state, step, parent);
        }
        let matched = state.step;
        self.capture(&mut state, matched, node);
        let step = &self.program.steps[matched];
        state.step += 1;
        let next = &self.program.steps[state.step];
        state.seeking_immediate = step.symbol == WILDCARD && !step.named && next.adjacent;
        state.skipped_repeat = false;
        if next.alternative.is_none() {
            self.active[index] = state;
            if let Some(sibling) = sibling {
                self.active.insert(index + 1, sibling);
                return 2;
            }
            return 1;
        }
        self.follow_alternatives(state, status.later_named);
        self.branches.extend(sibling);
        let count = self.branches.len();
        self.active.splice(index..=index, self.branches.drain(..));
        count
    }

    fn follow_alternatives(&mut self, state: State, later_named: bool) {
        self.branches.push(state);
        let mut index = 0;
        while index < self.branches.len() {
            let mut state = self.branches[index];
            let step = &self.program.steps[state.step];
            let Some(link) = step.alternative else {
                index += 1;
                continue;
            };
            let repeat = matches!(step.operation, Operation::Repeat);
            if matches!(step.operation, Operation::Jump) {
                self.branches[index].step = link.step;
                continue;
            }
            if repeat {
                state.step += 1;
                self.branches[index].step = state.step;
            }
            if !(link.skips_repeat && step.last && later_named) {
                let extra = self.follow_branch(state, step, link, repeat);
                self.branches.insert(index + 1, extra);
            }
            if !repeat {
                index += 1;
            }
        }
    }

    fn follow_branch(
        &mut self,
        state: State,
        from: &Step,
        link: Alternative,
        repeat: bool,
    ) -> State {
        let mut copy = self.copy(state);
        copy.step = link.step;
        if repeat {
            copy.seeking_immediate = true;
        }
        if link.skips_repeat {
            let target = &self.program.steps[link.step];
            if !from.adjacent {
                copy.skipped_repeat = target.depth == from.depth;
            } else if state.step > 0 && self.program.steps[state.step - 1].depth < from.depth {
                copy.seeking_immediate = true;
            }
        }
        copy
    }

    fn fallible(&self, step: StepId) -> bool {
        let original = &self.program.steps[step];
        self.program.steps[step + 1..]
            .iter()
            .find(|step| !matches!(step.operation, Operation::Repeat))
            .is_some_and(|step| {
                !matches!(step.operation, Operation::Accept)
                    && (step.depth > original.depth
                        || (step.depth == original.depth && step.adjacent))
                    && (!step.parent_guaranteed || original.symbol == WILDCARD)
            })
    }

    fn capture(&mut self, state: &mut State, step: StepId, node: C::Node) {
        let captures = &self.program.steps[step].captures;
        if captures.is_empty() {
            return;
        }
        let span = node.span();
        for &id in captures {
            self.lists.push(state, Capture { node, id, span });
        }
    }

    fn copy(&mut self, state: State) -> State {
        State {
            captures: self.lists.duplicate(state.captures),
            ..state
        }
    }

    fn reduce(&mut self) {
        self.order_states();
        let mut index = 0;
        while index < self.active.len() {
            if !self.longest(index) {
                continue;
            }
            let state = self.active[index];
            if !state.has_longer_alternative
                && matches!(self.program.steps[state.step].operation, Operation::Accept)
            {
                self.active.remove(index);
                self.finish(state);
            } else {
                index += 1;
            }
        }
    }

    fn order_states(&mut self) {
        for current in 1..self.active.len() {
            let state = self.active[current];
            let key = self.state_order(state);
            let mut index = current;
            while index > 0 && self.state_order(self.active[index - 1]) > key {
                self.active[index] = self.active[index - 1];
                index -= 1;
            }
            self.active[index] = state;
        }
    }

    fn state_order(&self, state: State) -> (u32, u32, Option<u32>) {
        let first = self
            .lists
            .get(state.captures)
            .first()
            .map(|capture| capture.span.start);
        (state.start_depth, state.pattern, first)
    }

    fn longest(&mut self, index: usize) -> bool {
        let mut other_index = index + 1;
        while let Some(&other) = self.active.get(other_index) {
            let state = self.active[index];
            if (state.start_depth, state.pattern) != (other.start_depth, other.pattern) {
                break;
            }
            let captures = self.lists.get(state.captures);
            let others = self.lists.get(other.captures);
            if spans_disjoint(captures, others) {
                break;
            }
            let (left, right) = contains(captures, others);
            if left {
                if state.step == other.step && (other.seeking_immediate || !state.seeking_immediate)
                {
                    self.remove(other_index);
                    continue;
                }
                self.active[other_index].has_longer_alternative = true;
            }
            if right {
                if state.step == other.step && (state.seeking_immediate || !other.seeking_immediate)
                {
                    self.remove(index);
                    return false;
                }
                self.active[index].has_longer_alternative = true;
            }
            other_index += 1;
        }
        true
    }

    fn remove(&mut self, index: usize) {
        let state = self.active.remove(index);
        self.lists.release(state.captures);
    }

    fn finish(&mut self, state: State) {
        let captures = self
            .lists
            .get(state.captures)
            .iter()
            .map(|capture| ((self.project)(capture.node), capture.id))
            .collect();
        self.output.push(Match {
            pattern: state.pattern,
            captures,
        });
        self.lists.release(state.captures);
    }
}

fn later_sibling(state: State, step: &Step, node: impl Node, status: &Status) -> bool {
    status.later
        && !state.seeking_immediate
        && (!step.adjacent || !node.named() || state.skipped_repeat)
        && (step.field.is_none_or(|field| status.field != Some(field)) || status.later_field)
}

fn spans_disjoint<N: Node>(left: &[Capture<N>], right: &[Capture<N>]) -> bool {
    left.last()
        .zip(right.first())
        .is_some_and(|(left, right)| left.span.end <= right.span.start)
}

fn contains<N: Node>(mut left: &[Capture<N>], mut right: &[Capture<N>]) -> (bool, bool) {
    let (mut contains_left, mut contains_right) = (true, true);
    while let (Some(l), Some(r)) = (left.first(), right.first()) {
        if l == r {
            left = &left[1..];
            right = &right[1..];
            continue;
        }
        let ordering = compare(l, r);
        if ordering != Ordering::Greater {
            contains_right = false;
            left = &left[1..];
        }
        if ordering != Ordering::Less {
            contains_left = false;
            right = &right[1..];
        }
    }
    (
        contains_left && right.is_empty(),
        contains_right && left.is_empty(),
    )
}

fn compare<N: Node>(left: &Capture<N>, right: &Capture<N>) -> Ordering {
    if left.node == right.node {
        return Ordering::Equal;
    }
    let (left, right) = (left.span, right.span);
    left.start
        .cmp(&right.start)
        .then_with(|| right.end.cmp(&left.end))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::treesit::native::Node as TsNode;
    use crate::treesit::query::{compile, ffi::{CCursor, CGrammar}};
    use std::cell::Cell;

    struct Counts {
        steps: Cell<usize>,
        status: Cell<usize>,
    }

    struct CountingCursor<'a, C> {
        inner: C,
        counts: &'a Counts,
    }

    impl<C: Cursor> Cursor for CountingCursor<'_, C> {
        type Node = C::Node;

        fn node(&self) -> Self::Node {
            self.inner.node()
        }
        fn parent_node(&self) -> Option<Self::Node> {
            self.inner.parent_node()
        }
        fn status(&self) -> Status {
            self.counts.status.set(self.counts.status.get() + 1);
            self.inner.status()
        }
        fn repetition(&self) -> Option<Symbol> {
            self.inner.repetition()
        }
        fn first_child(&mut self) -> Movement {
            self.counts.steps.set(self.counts.steps.get() + 1);
            self.inner.first_child()
        }
        fn next_sibling(&mut self) -> Movement {
            self.counts.steps.set(self.counts.steps.get() + 1);
            self.inner.next_sibling()
        }
        fn parent(&mut self) -> bool {
            self.inner.parent()
        }
    }

    fn parse(lang: &str, source: &str) -> (tree_sitter::Language, tree_sitter::Tree) {
        let grammar = romacs_grammars::BUNDLED
            .iter()
            .find(|g| g.name == lang)
            .expect("bundled grammar");
        let language = tree_sitter::Language::new(grammar.language);
        let mut parser = crate::treesit::native::runtime_parser();
        parser.set_language(&language).expect("set language");
        let tree = parser.parse(source, None).expect("parse");
        (language, tree)
    }

    type RecordedMatch = (u32, Vec<(u32, u32, u32)>);

    fn run_counted(
        language: &tree_sitter::Language,
        tree: &tree_sitter::Tree,
        query: &str,
        range: (u32, u32),
    ) -> (Vec<RecordedMatch>, usize, usize) {
        let program = compile::compile(query.as_bytes(), &CGrammar::new(language), None)
            .expect("valid query");
        let counts = Counts { steps: Cell::new(0), status: Cell::new(0) };
        let cursor = CCursor::for_node(tree, TsNode::from(tree.root_node())).expect("cursor");
        let found = matches(&program, CountingCursor { inner: cursor, counts: &counts }, range, None, |n| {
            let span = n.span();
            (span.start, span.end)
        })
        .expect("unstopped");
        let out = found
            .into_iter()
            .map(|m| (m.pattern, m.captures.into_iter().map(|((s, e), id)| (id, s, e)).collect()))
            .collect();
        (out, counts.steps.get(), counts.status.get())
    }

    fn rust_functions(count: usize) -> String {
        let mut out = String::with_capacity(count * 48);
        for i in 0..count {
            use std::fmt::Write;
            let _ = writeln!(out, "fn f{i}(x: i32) -> i32 {{ let y = x + {i}; y }}");
        }
        out
    }

    #[test]
    fn range_pruning_scales_logarithmically_on_large_rust_tree() {
        let query = "(function_item name: (identifier) @fn) (let_declaration pattern: (identifier) @var)";
        let small = rust_functions(200);
        let large = rust_functions(2000);
        let (lang, small_tree) = parse("rust", &small);
        let (_, large_tree) = parse("rust", &large);

        let mid_small = u32::try_from(small.len() / 2).expect("u32");
        let mid_large = u32::try_from(large.len() / 2).expect("u32");
        let (small_hits, small_steps, small_status) = run_counted(&lang, &small_tree, query, (mid_small, mid_small + 100));
        let (large_hits, large_steps, large_status) = run_counted(&lang, &large_tree, query, (mid_large, mid_large + 100));

        assert!(!small_hits.is_empty());
        assert!(!large_hits.is_empty());
        assert!(large_steps < 300, "expected O(log N) steps on 2000 functions, got {large_steps}");
        assert!(large_steps < small_steps * 3, "10x tree grew steps too fast: {small_steps} -> {large_steps}");
        assert!(large_status < 80, "wasted status() FFI calls outside range: {large_status} (small {small_status})");
    }

    #[test]
    fn range_pruning_matches_unrestricted_filter_on_rooted_query() {
        let source = rust_functions(60);
        let (lang, tree) = parse("rust", &source);
        let query = "(function_item name: (identifier) @fn) (let_declaration pattern: (identifier) @var) (integer_literal) @num";
        let (all, _, _) = run_counted(&lang, &tree, query, (0, 0));
        let total = u32::try_from(source.len()).expect("u32");
        for (start, end) in [(0, 60), (200, 320), (total / 2, total / 2 + 120), (total - 80, total)] {
            let (sliced, _, _) = run_counted(&lang, &tree, query, (start, end));
            let range = Span { start, end };
            // Every capture in a matched rooted pattern belongs to an overlapping root.
            assert!(!sliced.is_empty(), "expected matches in {start}..{end}");
            for hit in &sliced {
                assert!(all.contains(hit), "unexpected match {hit:?} for {start}..{end}");
            }
            for hit in &all {
                if hit.1.iter().all(|&(_, s, e)| Span { start: s, end: e }.overlaps(range)) {
                    assert!(sliced.contains(hit), "missed match {hit:?} in {start}..{end}");
                }
            }
        }
    }

    #[test]
    fn range_pruning_preserves_rootless_siblings_and_pending_descendants() {
        let source = "// a\nfn f1() { let x = 1; }\n// b\nfn f2() { let y = 2; }\n// c\nfn f3() { let z = 3; }\n";
        let (lang, tree) = parse("rust", source);
        let mid = u32::try_from(source.find("fn f2").expect("f2")).expect("u32");

        // Rootless sibling pattern under overlapping source_file still finds all sibling pairs.
        let rootless = "((line_comment) @c . (function_item name: (identifier) @f))";
        let (full_rootless, _, _) = run_counted(&lang, &tree, rootless, (0, 0));
        let (range_rootless, _, _) = run_counted(&lang, &tree, rootless, (mid, mid + 5));
        assert_eq!(range_rootless, full_rootless);

        // Multi-node rooted pattern starting inside range whose child extends past range.end.
        let nested = "(function_item name: (identifier) @f body: (block (let_declaration value: (integer_literal) @v)))";
        let (nested_hits, _, _) = run_counted(&lang, &tree, nested, (mid, mid + 5));
        assert_eq!(nested_hits.len(), 1);
    }

    #[derive(Clone, Copy, Eq, PartialEq)]
    struct MockNode {
        id: usize,
        symbol: Symbol,
        span: Span,
    }

    impl Node for MockNode {
        fn symbol(self) -> Symbol { self.symbol }
        fn named(self) -> bool { true }
        fn missing(self) -> bool { false }
        fn span(self) -> Span { self.span }
        fn has_field(self, _: Field) -> bool { false }
    }

    struct MockEntry {
        node: MockNode,
        visible: bool,
        parent: Option<usize>,
        child: Option<usize>,
        sibling: Option<usize>,
    }

    struct MockTree {
        nodes: Vec<MockEntry>,
        at: usize,
    }

    impl Cursor for MockTree {
        type Node = MockNode;
        fn node(&self) -> MockNode { self.nodes[self.at].node }
        fn parent_node(&self) -> Option<MockNode> {
            let mut cur = self.nodes[self.at].parent;
            while let Some(i) = cur {
                if self.nodes[i].visible { return Some(self.nodes[i].node); }
                cur = self.nodes[i].parent;
            }
            None
        }
        fn status(&self) -> Status {
            Status { field: None, later: false, later_named: false, later_field: false, supertypes: [0; 8] }
        }
        fn repetition(&self) -> Option<Symbol> { None }
        fn first_child(&mut self) -> Movement {
            let Some(child) = self.nodes[self.at].child else { return Movement::None };
            self.at = child;
            if self.nodes[child].visible { Movement::Visible } else { Movement::Hidden }
        }
        fn next_sibling(&mut self) -> Movement {
            let mut cur = self.at;
            loop {
                if let Some(next) = self.nodes[cur].sibling {
                    self.at = next;
                    return if self.nodes[next].visible { Movement::Visible } else { Movement::Hidden };
                }
                let Some(parent) = self.nodes[cur].parent else { return Movement::None };
                if self.nodes[parent].visible { return Movement::None; }
                cur = parent;
            }
        }
        fn parent(&mut self) -> bool {
            let mut cur = self.nodes[self.at].parent;
            while let Some(i) = cur {
                if self.nodes[i].visible { self.at = i; return true; }
                cur = self.nodes[i].parent;
            }
            false
        }
    }

    #[test]
    fn range_pruning_preserves_zero_width_node_at_range_start() {
        let mut step = Step::new(0, 0, Operation::Match);
        step.symbol = 3;
        step.named = true;
        step.captures = vec![0];
        let mut program = Program::default();
        program.steps = vec![step, Step::new(0, u32::MAX, Operation::Accept)];
        program.starts = vec![Start { symbol: 3, step: 0, pattern: 0, rooted: true, parent: None }];
        program.index_starts();
        let entry = |id, symbol, (start, end), visible, parent, child, sibling| MockEntry {
            node: MockNode { id, symbol, span: Span { start, end } },
            visible,
            parent,
            child,
            sibling,
        };
        let make = || MockTree {
            // 0: visible root [0,30) -> 1: hidden [0,10) -> 2: zero-width visible [10,10), sibling 3: [20,30)
            nodes: vec![
                entry(0, 1, (0, 30), true, None, Some(1), None),
                entry(1, 2, (0, 10), false, Some(0), Some(2), Some(3)),
                entry(2, 3, (10, 10), true, Some(1), None, None),
                entry(3, 3, (20, 30), true, Some(0), None, None),
            ],
            at: 0,
        };
        let ids = |range| -> Vec<usize> {
            matches(&program, make(), range, None, |n| n.id)
                .expect("unstopped")
                .into_iter()
                .flat_map(|m| m.captures.into_iter().map(|(id, _)| id))
                .collect()
        };
        assert_eq!(ids((10, 15)), vec![2]);
        assert_eq!(ids((0, 10)), Vec::<usize>::new());
        assert_eq!(ids((10, 25)), vec![2, 3]);
    }
}
