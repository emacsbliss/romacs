//! The first `C-g` in a call the display makes (`first.rs`): which call it
//! ends, when, and that it does so once and stays a key.
use super::FIRST;
use crate::{CommandEvent, HostEvent, HostFrame, HostInput, QUIT_CHAR, Value, Vm, WindowEnd, quit::{BusyState, QuitSignal, WaitRecord}};
use std::sync::Arc;
use std::time::{Duration, Instant};

const MOMENT: Duration = Duration::from_millis(250);

/// A VM whose host waits for a key, and its input thread's signal. `(run S)`
/// runs for S seconds.
fn host() -> (Vm, Arc<QuitSignal>) {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    vm.share_quit_signal(Arc::new(QuitSignal::new()));
    vm.eval_source_raw("(defun run (s) (let ((end (+ (float-time) s))) (while (< (float-time) end)) 'ran))").unwrap();
    let signal = vm.quit_signal();
    (vm, signal)
}

/// SOURCE as a call of the display's, with C-g typed at each of PRESSES,
/// milliseconds after it began: whether a C-g ended it, and how long it ran.
fn call(vm: &mut Vm, presses: &[u64], source: &str) -> (bool, Duration) {
    let (signal, presses, began) = (vm.quit_signal(), presses.to_vec(), Instant::now());
    let user = std::thread::spawn(move || for at in presses {
        std::thread::sleep(Duration::from_millis(at).saturating_sub(began.elapsed()));
        signal.interrupt();
    });
    let (outcome, ended) = vm.host_lisp(|vm| vm.eval_source_raw(source));
    let ran = began.elapsed();
    user.join().unwrap();
    assert_eq!(outcome.is_err(), ended.quit, "{source}: nothing else ends it");
    (ended.quit, ran)
}

#[test]
fn one_c_g_ends_a_call_that_still_runs_a_moment_later() {
    let (mut vm, _) = host();
    let (quit, ran) = call(&mut vm, &[50], "(run 10)");
    assert!(quit && ran >= MOMENT && ran < Duration::from_secs(3), "{ran:?}");
    assert_eq!(vm.quit_variables()[0], Value::NIL, "and leaves no second one behind");
    assert_eq!(call(&mut vm, &[], "(run 0.6)").0, false, "nor for the next call");
}

/// The moment runs from the press, whichever call it finds: one that began
/// after it, or the next one of the same redisplay.
#[test]
fn a_press_counts_from_when_it_was_typed() {
    let (mut vm, signal) = host();
    assert!(!signal.interrupt(), "a key");
    std::thread::sleep(MOMENT.mul_f32(0.6));
    let (quit, ran) = call(&mut vm, &[], "(run 10)");
    assert!(quit && ran < MOMENT, "{ran:?} after a press before it");
    assert_eq!(call(&mut vm, &[], "(run 0.6)").0, false, "one press, one quit");

    // A key held down does not put it off.
    let pressed = Instant::now();
    assert!(!signal.interrupt());
    std::thread::sleep(MOMENT.mul_f32(0.6));
    assert!(!signal.interrupt());
    assert!(call(&mut vm, &[], "(run 10)").0);
    assert!(pressed.elapsed() < MOMENT.mul_f32(1.5), "{:?}", pressed.elapsed());

    assert_eq!(call(&mut vm, &[10], "(run 0.1)").0, false, "over before the moment");
    let (quit, ran) = call(&mut vm, &[], "(run 10)");
    assert!(quit && ran < MOMENT, "{ran:?} after a press in the call before");
}

/// A host whose only key is C-g.
struct QuitKey;
impl HostInput for QuitKey {
    fn input_pending(&mut self) -> bool { false }
    fn redisplay(&mut self, _: HostFrame) -> Result<Vec<WindowEnd>, String> { Ok(Vec::new()) }
    fn next_event(&mut self, _: Option<Duration>) -> Result<HostEvent, String> { Ok(HostEvent::Key(CommandEvent::Character(QUIT_CHAR))) }
}

/// By a command, by a timer that reads a key, or dropped unread.
#[test]
fn a_press_that_was_read_ends_nothing() {
    let (mut vm, signal) = host();
    vm.set_frame_geometry(800, 600, 20, 10).unwrap();
    vm.set_host_input(Some(Box::new(QuitKey)));
    let in_timer = |vm: &mut Vm, source: &str| {
        vm.enter_non_command_busy();
        vm.eval_source_raw(source).unwrap();
        vm.leave_busy();
    };
    let reads: [&dyn Fn(&mut Vm); 3] = [
        &|vm| { vm.enter_busy(); vm.leave_busy(); },
        &|vm| in_timer(vm, "(romacs--read-host-event)"),
        &|vm| in_timer(vm, "(discard-input)"),
    ];
    for read in reads {
        assert!(!signal.interrupt());
        read(&mut vm);
        assert_eq!(call(&mut vm, &[], "(run 0.6)").0, false);
    }
}

#[test]
fn two_presses_end_a_call_at_once_and_no_other() {
    let (mut vm, _) = host();
    let (quit, ran) = call(&mut vm, &[20, 60], "(run 10)");
    assert!(quit && ran < MOMENT, "{ran:?}");
    assert_eq!(call(&mut vm, &[], "(run 0.6)").0, false);
}

/// `inhibit-quit` keeps the press a key, for a wait as for a loop, and only
/// a second one ends the call.
#[test]
fn inhibit_quit_holds_the_first_press_off() {
    let (mut vm, signal) = host();
    let (quit, ran) = call(&mut vm, &[10], "(let ((inhibit-quit t)) (run 0.6))");
    assert!(!quit && ran >= Duration::from_millis(600), "{ran:?}");
    assert!(signal.poll_word() & FIRST != 0 && !vm.quit_input_pending(), "still that one key");
    signal.first_read();
    assert!(call(&mut vm, &[10, 60], "(let ((inhibit-quit t)) (run 10))").0);
    signal.first_read();
    assert!(call(&mut vm, &[10], "(progn (let ((inhibit-quit t)) (run 0.6)) (run 10))").0, "until it is let go");
}

/// A wait looks at the press too, and one under `inhibit-quit` sleeps on.
#[test]
fn a_wait_ends_for_the_first_press_unless_it_is_protected() {
    let (mut vm, signal) = host();
    for inhibited in [false, true] {
        assert!(!signal.interrupt());
        let held = vm.host_lisp_begins();
        vm.set_quit_variable("inhibit-quit", Value::from_bool(inhibited));
        let began = Instant::now();
        vm.block(&WaitRecord::input(Vec::new(), Some(Duration::from_millis(900)))).unwrap();
        let waited = began.elapsed();
        vm.host_lisp_ends(held, false);
        signal.first_read();
        assert_eq!(waited >= Duration::from_millis(890), inhibited, "{waited:?}");
    }
}

/// A native loop's probes say so once the press has waited, not before, and
/// a search asks for its probe from the press on.
#[test]
fn a_native_loop_stops_for_the_first_press() {
    let (mut vm, signal) = host();
    signal.interrupt();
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
    let (mut vm, _) = host();
    for after in [0, 1] {
        vm.eval_source_raw(&format!("(setq romacs--set-aside-after {after})")).unwrap();
        let signal = vm.quit_signal();
        let user = std::thread::spawn(move || { std::thread::sleep(Duration::from_millis(20)); signal.interrupt(); });
        let (_, ended) = vm.host_lisp(|vm| vm.eval_source_raw("(run 0.45)"));
        user.join().unwrap();
        assert_eq!((ended.quit, ended.stuck), (true, after == 0), "it ran for less than {after} s");
    }
}

#[test]
fn a_timer_still_needs_two() {
    let (mut vm, signal) = host();
    signal.interrupt();
    vm.enter_non_command_busy();
    vm.eval_source_raw("(run 0.6)").expect("one press is a key");
    signal.interrupt();
    signal.interrupt();
    vm.eval_source_raw("(run 10)").expect_err("the second in it quits");
    vm.mutator.quit_unwinding = false;
}
