//! The first `C-g` in a call the display makes (`first.rs`): which call it
//! ends, when, and that it does so once and stays a key.
use super::FIRST;
use crate::{Value, Vm, quit::{BusyState, QuitSignal, WaitRecord}};
use romacs_display_protocol::input_progress::InputDelivery;
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

const MOMENT: Duration = Duration::from_millis(250);

/// The user's keyboard: each C-g typed waits here until it is read.
#[derive(Clone)]
struct Keys(
    Arc<QuitSignal>,
    // CELL(Plain)
    Arc<Mutex<Vec<InputDelivery>>>,
);

impl Keys {
    /// Type C-g: whether it was taken instead of staying a key.
    fn press(&self) -> bool {
        let key = InputDelivery::new();
        let taken = self.0.interrupt_from(None, Some(&key.receipt()));
        if !taken { self.1.lock().unwrap().push(key); }
        taken
    }

    /// Whatever takes a key off its queue drops its delivery.
    fn read(&self, count: usize) { self.1.lock().unwrap().drain(..count); }

    fn waiting(&self) -> usize { self.1.lock().unwrap().len() }
}

/// A VM whose host waits for a key, and its keyboard. `(run S)` runs for S
/// seconds.
fn host() -> (Vm, Keys) {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    vm.share_quit_signal(Arc::new(QuitSignal::new()));
    vm.eval_source_raw("(defun run (s) (let ((end (+ (float-time) s))) (while (< (float-time) end)) 'ran))").unwrap();
    let keys = Keys(vm.quit_signal(), Arc::default());
    (vm, keys)
}

/// SOURCE as a call of the display's, with C-g typed on KEYS at each of
/// PRESSES, milliseconds after it began: whether a C-g ended it, and how long
/// it ran.
fn call(vm: &mut Vm, keys: &Keys, presses: &[u64], source: &str) -> (bool, Duration) {
    let (keys, presses, began) = (keys.clone(), presses.to_vec(), Instant::now());
    let user = std::thread::spawn(move || for at in presses {
        std::thread::sleep(Duration::from_millis(at).saturating_sub(began.elapsed()));
        keys.press();
    });
    let (outcome, ended) = vm.host_lisp(|vm| vm.eval_source_raw(source));
    let ran = began.elapsed();
    user.join().unwrap();
    assert_eq!(outcome.is_err(), ended.quit, "{source}: nothing else ends it");
    (ended.quit, ran)
}

#[test]
fn one_c_g_ends_a_call_that_still_runs_a_moment_later() {
    let (mut vm, keys) = host();
    let (quit, ran) = call(&mut vm, &keys, &[50], "(run 10)");
    assert!(quit && ran >= MOMENT && ran < Duration::from_secs(3), "{ran:?}");
    assert_eq!((vm.quit_variables()[0], keys.waiting()), (Value::NIL, 1), "and is still one key");
    assert!(!call(&mut vm, &keys, &[], "(run 0.6)").0, "for no other call");
}

/// The moment runs from the press, whichever call it finds: one that began
/// after it, or the next one of the same redisplay.
#[test]
fn a_press_counts_from_when_it_was_typed() {
    let (mut vm, keys) = host();
    assert!(!keys.press(), "a key");
    std::thread::sleep(MOMENT.mul_f32(0.6));
    let (quit, ran) = call(&mut vm, &keys, &[], "(run 10)");
    assert!(quit && ran < MOMENT, "{ran:?} after a press before it");
    assert!(!call(&mut vm, &keys, &[], "(run 0.6)").0, "one press, one quit");

    // A key held down does not put it off.
    let pressed = Instant::now();
    assert!(!keys.press());
    std::thread::sleep(MOMENT.mul_f32(0.6));
    assert!(!keys.press());
    assert!(call(&mut vm, &keys, &[], "(run 10)").0);
    assert!(pressed.elapsed() < MOMENT.mul_f32(1.5), "{:?}", pressed.elapsed());

    assert!(!call(&mut vm, &keys, &[10], "(run 0.1)").0, "over before the moment");
    let (quit, ran) = call(&mut vm, &keys, &[], "(run 10)");
    assert!(quit && ran < MOMENT, "{ran:?} after a press in the call before");
}

/// Its key off the queue, by whatever means, a press ends nothing, though its
/// moment was over; one typed since counts, and for its own time.
#[test]
fn a_press_that_was_read_ends_nothing() {
    let (mut vm, keys) = host();
    assert!(!keys.press());
    std::thread::sleep(MOMENT);
    keys.read(1);
    assert!(!call(&mut vm, &keys, &[], "(run 0.6)").0);
    assert_eq!(vm.quit_signal().poll_word() & FIRST, 0, "and is forgotten");

    assert!(!keys.press());
    std::thread::sleep(MOMENT);
    keys.read(1);
    let (quit, ran) = call(&mut vm, &keys, &[10], "(run 10)");
    assert!(quit && ran >= MOMENT, "{ran:?} after a press of its own");
}

/// Two quick ones, both keys: the call ends as long as either waits.
#[test]
fn a_second_key_that_waits_counts_once_the_first_was_read() {
    for read in [1, 2] {
        let (mut vm, keys) = host();
        assert!(!keys.press() && !keys.press());
        keys.read(read);
        assert_eq!(call(&mut vm, &keys, &[], "(run 0.6)").0, read == 1, "{read} read");
    }
}

/// Nobody could tell when it was read, so it is only a key, and the next one
/// in the call ends it at once, as if there were no moment.
#[test]
fn a_press_without_a_receipt_is_only_a_key() {
    let (mut vm, keys) = host();
    assert!(!vm.quit_signal().interrupt());
    assert!(!call(&mut vm, &keys, &[], "(run 0.6)").0, "typed before the call");
    let signal = vm.quit_signal();
    let user = std::thread::spawn(move || [20, 500].map(|wait| { std::thread::sleep(Duration::from_millis(wait)); signal.interrupt() }));
    let (quit, ran) = call(&mut vm, &keys, &[], "(run 10)");
    assert_eq!(user.join().unwrap(), [false, true]);
    assert!(quit && ran >= Duration::from_millis(520), "{ran:?} for the second");
}

#[test]
fn two_presses_end_a_call_at_once_and_no_other() {
    let (mut vm, keys) = host();
    let (quit, ran) = call(&mut vm, &keys, &[20, 60], "(run 10)");
    assert!(quit && ran < MOMENT, "{ran:?}");
    assert!(!call(&mut vm, &keys, &[], "(run 0.6)").0);
}

/// Lisp that handles the first one's quit and runs on ends for the next at
/// once: that one waits for no moment, wherever the first was typed.
#[test]
fn the_press_after_one_that_ended_something_counts_at_once() {
    let (mut vm, keys) = host();
    keys.press();
    std::thread::sleep(MOMENT);
    let (quit, ran) = call(&mut vm, &keys, &[100], "(progn (condition-case nil (run 10) (quit nil)) (run 10))");
    assert!(quit && ran < MOMENT, "{ran:?}");
}

/// `inhibit-quit` keeps the press a key, for a wait as for a loop, and only
/// a second one ends the call.
#[test]
fn inhibit_quit_holds_the_first_press_off() {
    let (mut vm, keys) = host();
    let (quit, ran) = call(&mut vm, &keys, &[10], "(let ((inhibit-quit t)) (run 0.6))");
    assert!(!quit && ran >= Duration::from_millis(600), "{ran:?}");
    assert!(keys.waiting() == 1 && !vm.quit_input_pending(), "still that one key");
    keys.read(1);
    assert!(call(&mut vm, &keys, &[10, 60], "(let ((inhibit-quit t)) (run 10))").0);
    keys.read(1);
    assert!(call(&mut vm, &keys, &[10], "(progn (let ((inhibit-quit t)) (run 0.6)) (run 10))").0, "until it is let go");
}

/// A wait looks at the press too, and one under `inhibit-quit` sleeps on.
#[test]
fn a_wait_ends_for_the_first_press_unless_it_is_protected() {
    let (mut vm, keys) = host();
    for inhibited in [false, true] {
        assert!(!keys.press());
        let held = vm.host_lisp_begins();
        vm.set_quit_variable("inhibit-quit", Value::from_bool(inhibited));
        let began = Instant::now();
        vm.block(&WaitRecord::input(Vec::new(), Some(Duration::from_millis(900)))).unwrap();
        let waited = began.elapsed();
        vm.host_lisp_ends(held, false);
        keys.read(1);
        assert_eq!(waited >= Duration::from_millis(890), inhibited, "{waited:?}");
    }
}

/// A native loop's probes say so once the press has waited, not before, and
/// a search asks for its probe from the press on.
#[test]
fn a_native_loop_stops_for_the_first_press() {
    let (mut vm, keys) = host();
    keys.press();
    vm.mutator.quit.set_busy_state(BusyState::HostLisp { defer_first: true });
    assert!(vm.search_stop_possible());
    let stop = vm.search_stop();
    assert_eq!((stop.due(), vm.own_stop_due()), (false, false));
    std::thread::sleep(MOMENT);
    assert_eq!((stop.due(), vm.own_stop_due()), (true, true));
    vm.set_quit_variable("inhibit-quit", Value::TRUE);
    assert_eq!((vm.search_stop().due(), vm.own_stop_due()), (false, false));
}

/// A call that is only slow ends for a C-g, but is not stuck for it: what it
/// was asked for is asked for again.
#[test]
fn a_slow_call_it_ends_is_not_set_aside() {
    let (mut vm, keys) = host();
    for after in [0, 1] {
        vm.eval_source_raw(&format!("(setq romacs--set-aside-after {after})")).unwrap();
        let user = std::thread::spawn({ let keys = keys.clone(); move || { std::thread::sleep(Duration::from_millis(20)); keys.press(); } });
        let (_, ended) = vm.host_lisp(|vm| vm.eval_source_raw("(run 0.45)"));
        user.join().unwrap();
        assert_eq!((ended.quit, ended.stuck), (true, after == 0), "it ran for less than {after} s");
    }
}

#[test]
fn a_timer_still_needs_two() {
    let (mut vm, keys) = host();
    vm.enter_non_command_busy();
    let user = std::thread::spawn({ let keys = keys.clone(); move || [50, 600].map(|wait| { std::thread::sleep(Duration::from_millis(wait)); keys.press() }) });
    let began = Instant::now();
    vm.eval_source_raw("(run 10)").expect_err("the second in it quits");
    assert!(began.elapsed() >= Duration::from_millis(650), "the first was a key: {:?}", began.elapsed());
    assert_eq!(user.join().unwrap(), [false, true]);
    vm.mutator.quit_ends();
}
