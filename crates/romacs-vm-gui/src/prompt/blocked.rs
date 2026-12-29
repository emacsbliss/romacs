//! While the prompt waits on I/O its typeahead is held. During its
//! resumption the same FIFO holds any peers' incomplete key sequences.
//! Window notifications stay live in both directions.
use super::{InputEvent, Shared, VecDeque};
use crate::quit;
use romacs_display_runtime::thread_comm::user_input_root;

pub(crate) struct Blocked {
    readers: Readers,
    held: VecDeque<InputEvent>,
}

enum Readers {
    /// Input without an explicit root (zero) belongs to the prompt.
    Prompt { roots: [u64; 2], quit_pending: bool },
    Prefixes(Vec<u64>),
}

impl Blocked {
    fn roots(&self) -> &[u64] {
        match &self.readers {
            Readers::Prompt { roots, .. } => roots,
            Readers::Prefixes(roots) => roots,
        }
    }

    pub(super) fn route(&mut self, event: InputEvent) -> Option<InputEvent> {
        if user_input_root(&event).is_none_or(|id| self.roots().binary_search(&id).is_err()) {
            return Some(event);
        }
        // Nor does a prompt being closed take more, but a C-g for its wait.
        if self.held.front().is_some_and(super::closes) && !quit::is_quit_char(&event) { return None; }
        if let Readers::Prompt { quit_pending, .. } = &mut self.readers {
            *quit_pending |= quit::is_quit_char(&event);
        }
        self.held.push_back(event);
        None
    }
}

impl Shared {
    pub(super) fn reserved_roots(&self) -> &[u64] {
        self.blocked.as_ref().map_or(&[], Blocked::roots)
    }

    pub(crate) fn reserve_prompt(&mut self, root: u64) {
        if self.blocked.is_some() { return; }
        self.reserve(Readers::Prompt { roots: [0, root], quit_pending: false });
    }

    /// The prompt can now read its own keys. Keep an early suffix in
    /// front of any later input from that peer until the prompt returns.
    pub(crate) fn resume_prompt(&mut self, prefixes: impl Iterator<Item = u64>) {
        self.release_input();
        let mut roots: Vec<_> = prefixes.collect();
        if roots.is_empty() { return; }
        roots.sort_unstable();
        self.reserve(Readers::Prefixes(roots));
    }

    /// Include typeahead that arrived before the reader parked.
    fn reserve(&mut self, readers: Readers) {
        self.blocked = Some(Blocked { readers, held: VecDeque::new() });
        for _ in 0..self.pending.len() {
            if let Some(event) = self.pending.pop_front() { self.enqueue(event); }
        }
    }

    pub(super) fn route(&mut self, event: InputEvent) -> Option<InputEvent> {
        if self.discard.as_mut().is_some_and(|discard| !discard.passes(&event)) { return None; }
        match &mut self.blocked {
            Some(blocked) => blocked.route(event),
            None => Some(event),
        }
    }

    pub(crate) fn enqueue(&mut self, event: InputEvent) {
        if let Some(event) = self.route(event) { self.pending.push_back(event); }
    }

    /// A nested host read cannot reach the VM. Deliver each press at the
    /// next turn boundary, retaining its receipt until the VM takes it.
    pub(crate) fn prompt_quits(&mut self, mut press: impl FnMut(u64) -> bool) -> bool {
        let Some(blocked) = &mut self.blocked else { return false };
        let Readers::Prompt { roots: [_, root], quit_pending } = &mut blocked.readers else { return false };
        if !std::mem::take(quit_pending) { return false; }
        let before = blocked.held.len();
        blocked.held.retain(|event| !quit::is_quit_char(event) || !press(*root));
        blocked.held.len() != before
    }

    /// The blocked prompt reads CLOSE next. Its typeahead, all of it user
    /// input (`route`), goes: the prompt ends unread, and whatever then has
    /// the keyboard would run it as commands or insert it.
    pub(crate) fn hold_close(&mut self, close: InputEvent) {
        let Some(blocked) = &mut self.blocked else { return self.pending.push_front(close) };
        blocked.held.clear();
        blocked.held.push_back(close);
    }

    pub(crate) fn release_input(&mut self) {
        let Some(blocked) = self.blocked.take() else { return };
        for event in blocked.held.into_iter().rev() { self.pending.push_front(event); }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A prompt that waits again gives the close back to the loop, which
    /// ends that wait too.
    #[test]
    fn a_close_takes_the_place_of_the_typeahead_of_its_prompt() {
        let key = |c| InputEvent::Key { key: romacs_display_runtime::host_types::FrontendKey::Character(c), modifiers: 0, pressed: true, emacs_frame_id: if c == 'p' { 1 } else { 2 } };
        let close = || InputEvent::WindowClose { emacs_frame_id: 2 };
        let mut shared = Shared::default();
        shared.reserve_prompt(2);
        for event in [key('a'), close(), key('y'), key('p')] { shared.enqueue(event); }
        let first = shared.pending.pop_front().unwrap();
        assert!(super::super::closes(&first));
        shared.hold_close(first);
        shared.enqueue(key('z'));
        shared.enqueue(quit::quit_key(2));
        assert!(shared.prompt_quits(|root| root == 2), "a C-g still ends a wait that outlives the close");
        for _ in 0..2 {
            shared.release_input();
            assert!(super::super::closes(&shared.pending[0]));
            assert_eq!(user_input_root(&shared.pending[1]), Some(1), "a peer's key stays");
            assert_eq!(shared.pending.len(), 2);
            shared.reserve_prompt(2);
        }
    }
}
