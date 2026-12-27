//! The first `C-g` in a call the display makes (`first.rs`): which call it
//! ends, when, and that it does so once and stays a key.  When is asked of the
//! rule, at times given to it; a VM's own calls show only that they follow it.
use super::{FIRST, PATIENCE};
use crate::{Value, Vm, quit::{BusyState, Interrupt, QuitSignal, WaitRecord}};
use romacs_display_protocol::input_progress::{InputDelivery, InputReceipt};
use std::sync::Arc;
use std::time::{Duration, Instant};

const IN_CALL: BusyState = BusyState::HostLisp { defer_first: true };

/// The user's keyboard: each C-g typed waits here until it is read.
struct Keys {
    signal: Arc<QuitSignal>,
    queue: Vec<InputDelivery>,
}

impl Keys {
    /// Those of a host that waits for a key, without a VM.
    fn new() -> Self {
        let signal = Arc::new(QuitSignal::new());
        signal.set_busy_state(BusyState::Idle);
        Self { signal, queue: Vec::new() }
    }

    fn typed(&mut self, interrupt: impl FnOnce(&QuitSignal, &InputReceipt) -> bool) -> bool {
        let key = InputDelivery::new();
        let taken = interrupt(&self.signal, &key.receipt());
        if !taken { self.queue.push(key); }
        taken
    }

    /// Type C-g: whether it was taken instead of staying a key.
    fn press(&mut self) -> bool { self.typed(|signal, key| signal.interrupt_from(None, Some(key))) }

    /// The same at AT, for the rule alone.
    fn press_at(&mut self, at: u64) -> bool {
        self.typed(|signal, key| signal.try_interrupt(None, Some(key), at) == Interrupt::Taken)
    }

    /// Whatever takes a key off its queue drops its delivery.
    fn read(&mut self, count: usize) { self.queue.drain(..count); }

    /// Whether a press that waits as a key would end a call at NOW.
    fn end_at(&self, now: u64) -> bool { self.signal.poll_word() & FIRST != 0 && self.signal.waited_by(now) }
}

/// The moment runs from the press, whichever call it finds.
#[test]
fn a_press_counts_from_when_it_was_typed() {
    let mut keys = Keys::new();
    keys.signal.set_busy_state(IN_CALL);
    assert!(!keys.press_at(1_000), "a key");
    assert!(!keys.end_at(1_000 + PATIENCE - 1));
    // That call was over before; the next one of the same redisplay.
    keys.signal.set_busy_state(BusyState::Idle);
    keys.signal.set_busy_state(IN_CALL);
    assert!(!keys.end_at(1_000 + PATIENCE - 1));
    assert!(keys.end_at(1_000 + PATIENCE));
}

#[test]
fn a_key_held_down_does_not_put_it_off() {
    let mut keys = Keys::new();
    for at in [1_000, 2_000, PATIENCE] { assert!(!keys.press_at(at)); }
    assert!(!keys.end_at(1_000 + PATIENCE - 1));
    assert!(keys.end_at(1_000 + PATIENCE));
}

/// Its key off the queue, by whatever means, a press ends nothing, though its
/// moment was over; one typed since counts, and for its own time.
#[test]
fn a_press_that_was_read_ends_nothing() {
    let mut keys = Keys::new();
    keys.press_at(1_000);
    keys.read(1);
    assert!(!keys.end_at(1_000 + PATIENCE));
    assert_eq!(keys.signal.poll_word() & FIRST, 0, "and is forgotten");

    keys.press_at(1_000);
    keys.read(1);
    keys.press_at(PATIENCE);
    assert!(!keys.end_at(2 * PATIENCE - 1));
    assert!(keys.end_at(2 * PATIENCE));
}

/// Two quick ones, both keys: the call ends as long as either waits.
#[test]
fn a_second_key_that_waits_counts_once_the_first_was_read() {
    for read in [1, 2] {
        let mut keys = Keys::new();
        assert!(!keys.press_at(1_000) && !keys.press_at(2_000));
        keys.read(read);
        assert_eq!(keys.end_at(1_000 + PATIENCE), read == 1, "{read} read");
    }
}

/// Nobody could tell when it was read, so it is only a key, and the next one
/// in the call ends it at once, as if there were no moment.
#[test]
fn a_press_without_a_receipt_is_only_a_key() {
    let signal = QuitSignal::new();
    signal.set_busy_state(IN_CALL);
    assert!(!signal.interrupt());
    assert_eq!(signal.poll_word() & FIRST, 0);
    assert!(signal.interrupt());
}

/// One that comes just after the counted presses were taken quits once, at
/// the next look: a second quit would leave the handler of the first, and
/// what it cleans up, half done.
#[test]
fn a_press_between_the_two_looks_quits_once() {
    let mut vm = Vm::new();
    let signal = vm.quit_signal();
    signal.set_busy(true);
    let late = |signal: &QuitSignal| {
        let taken = signal.take();
        assert!(signal.interrupt());
        taken
    };
    assert_eq!([vm.take_presses(late), vm.take_presses(QuitSignal::take), vm.take_presses(QuitSignal::take)], [0, 1, 0]);
}

/// A VM whose host waits for a key, and its keyboard. `(run S)` runs for S
/// seconds: 10 where a C-g ends it, so that it ends without one too.
fn host() -> (Vm, Keys) {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    vm.share_quit_signal(Arc::new(QuitSignal::new()));
    vm.eval_source_raw("(defun run (s) (let ((end (+ (float-time) s))) (while (< (float-time) end)) 'ran))").unwrap();
    let keys = Keys { signal: vm.quit_signal(), queue: Vec::new() };
    (vm, keys)
}

/// SOURCE as a call of the display's, with C-g typed on KEYS TIMES times as it
/// begins, the first a key and the next taken: whether a C-g ended it.
fn call(vm: &mut Vm, keys: &mut Keys, times: usize, source: &str) -> bool {
    let (outcome, ended) = vm.host_lisp(|vm| {
        for i in 0..times { assert_eq!(keys.press(), i > 0, "{source}: press {i}"); }
        vm.eval_source_raw(source)
    });
    assert_eq!(outcome.is_err(), ended.quit, "{source}: nothing else ends it");
    ended.quit
}

#[test]
fn one_c_g_ends_a_call_that_still_runs_a_moment_later() {
    let (mut vm, mut keys) = host();
    let began = Instant::now();
    assert!(call(&mut vm, &mut keys, 1, "(run 10)"));
    assert!(began.elapsed() >= Duration::from_nanos(PATIENCE), "{:?}", began.elapsed());
    assert_eq!((vm.quit_variables()[0], keys.queue.len()), (Value::NIL, 1), "and is still one key");
    assert!(!call(&mut vm, &mut keys, 0, "(run 0.6)"), "for no other call");
}

#[test]
fn two_presses_end_a_call_and_no_other() {
    let (mut vm, mut keys) = host();
    assert!(call(&mut vm, &mut keys, 2, "(run 10)"));
    assert!(!call(&mut vm, &mut keys, 0, "(run 0.6)"));
}

/// Lisp that handles the first one's quit and runs on ends for the next at
/// once: that one is taken, not a key, wherever the first was typed.
#[test]
fn the_press_after_one_that_ended_something_counts_at_once() {
    let (mut vm, mut keys) = host();
    keys.press();
    let (outcome, ended) = vm.host_lisp(|vm| {
        vm.eval_source_raw("(condition-case nil (progn (run 10) (error \"No quit\")) (quit nil))")?;
        assert!(keys.press());
        vm.eval_source_raw("(run 10)")
    });
    assert!(outcome.is_err() && ended.quit);
}

/// `inhibit-quit` keeps the press a key, for a wait as for a loop, and only
/// a second one ends the call.
#[test]
fn inhibit_quit_holds_the_first_press_off() {
    let (mut vm, mut keys) = host();
    // It is on before a C-g is typed, however late that comes.
    let (outcome, ended) = vm.host_lisp(|vm| {
        vm.set_quit_variable("inhibit-quit", Value::TRUE);
        assert!(!keys.press());
        vm.eval_source_raw("(run 0.6)").expect("which ends nothing");
        assert!(keys.queue.len() == 1 && !vm.quit_input_pending(), "still that one key");
        vm.set_quit_variable("inhibit-quit", Value::NIL);
        vm.eval_source_raw("(run 10)")
    });
    assert!(outcome.is_err() && ended.quit, "until it is let go");
    keys.read(1);
    let (outcome, ended) = vm.host_lisp(|vm| {
        vm.set_quit_variable("inhibit-quit", Value::TRUE);
        assert!(!keys.press() && keys.press());
        vm.eval_source_raw("(run 10)")
    });
    assert!(outcome.is_err() && ended.quit, "or a second one");
}

/// A wait looks at the press too, and one under `inhibit-quit` sleeps on.
#[test]
fn a_wait_ends_for_the_first_press_unless_it_is_protected() {
    let (mut vm, mut keys) = host();
    for (inhibited, limit) in [(false, 10_000), (true, 900)] {
        let held = vm.host_lisp_begins();
        vm.set_quit_variable("inhibit-quit", Value::from_bool(inhibited));
        assert!(!keys.press());
        let began = Instant::now();
        vm.block(&WaitRecord::input(Vec::new(), Some(Duration::from_millis(limit)))).unwrap();
        let waited = began.elapsed();
        vm.host_lisp_ends(held, false);
        keys.read(1);
        assert_eq!(waited >= Duration::from_millis(limit - 10), inhibited, "{waited:?}");
    }
}

/// A native loop's probes say so once the press has waited, and a search asks
/// for its probe from the press on.
#[test]
fn a_native_loop_stops_for_the_first_press() {
    let (mut vm, mut keys) = host();
    keys.press();
    vm.mutator.quit.set_busy_state(IN_CALL);
    assert!(vm.search_stop_possible());
    std::thread::sleep(Duration::from_nanos(PATIENCE));
    assert_eq!((vm.search_stop().due(), vm.own_stop_due()), (true, true));
    vm.set_quit_variable("inhibit-quit", Value::TRUE);
    assert_eq!((vm.search_stop().due(), vm.own_stop_due()), (false, false));
}

/// A call that is only slow ends for a C-g, but is not stuck for it: what it
/// was asked for is asked for again.
#[test]
fn a_slow_call_it_ends_is_not_set_aside() {
    let (mut vm, mut keys) = host();
    for after in [0, 3600] {
        vm.eval_source_raw(&format!("(setq romacs--set-aside-after {after})")).unwrap();
        let (_, ended) = vm.host_lisp(|vm| { keys.press(); vm.eval_source_raw("(run 10)") });
        assert_eq!((ended.quit, ended.stuck), (true, after == 0), "it ran for less than {after} s");
    }
}

#[test]
fn a_timer_still_needs_two() {
    let (mut vm, mut keys) = host();
    vm.enter_non_command_busy();
    assert!(!keys.press(), "a key");
    vm.eval_source_raw("(run 0.6)").expect("which ends nothing");
    assert!(keys.press());
    vm.eval_source_raw("(run 10)").expect_err("the second in it quits");
    vm.mutator.quit_ends();
}
