//! What runs while a command's turn waits, and what is left once it does
//! not: the send it quit, the keyboard macro it plays, and the timers its
//! wait runs.
use super::{host_in_a, polled_until, step_of, text, wait_in_a};
use romacs_core::{TurnId, Wait, Woke};
use romacs_vm::{CommandEvent, CommandStep};
use std::time::{Duration, Instant};

/// The end of input drops what a send that quit left, so the reader sees
/// less than was sent, never a text that looks complete.
#[test]
fn the_end_of_input_drops_the_rest_of_a_send_that_quit() {
    let (mut vm, keys, _) = host_in_a("nil");
    text(&mut vm, "(progn (setq t-count nil)
        (setq t-peer (make-process :name \"peer\" :connection-type 'pipe :noquery t :coding 'no-conversion
                       :command '(\"sh\" \"-c\" \"sleep 0.2; wc -c\")
                       :filter (lambda (_ s) (setq t-count (string-to-number s)))))
        (global-set-key [f8] (lambda () (interactive)
                               (process-send-string t-peer (make-string 1048576 ?z)))))");
    keys.press(CommandEvent::Named("f8".into()));
    let step = vm.run_command_turn(TurnId(2)).unwrap();
    assert!(matches!(step, CommandStep::Waiting(_)), "the send parks: {step:?}");
    let CommandStep::Ended(outcome) = vm.resume_command_turn(TurnId(2), Woke::Quit).unwrap() else { panic!("a quit ends the send") };
    assert_eq!(outcome.signal.map(|signal| signal.condition).as_deref(), Some("quit"));
    text(&mut vm, "(process-send-eof t-peer)");
    text(&mut vm, "(with-timeout (20) (while (not t-count) (accept-process-output t-peer 1)))");
    assert_eq!(text(&mut vm, "(< 0 t-count 1048576)"), "t", "the reader counted {}", text(&mut vm, "t-count"));
}

/// A key typed while a macro's command waits is the user's own: the turn it
/// runs sees no macro, and the macro goes on with its next event after.
#[test]
fn a_key_typed_while_a_macro_waits_takes_none_of_its_events() {
    let (mut vm, keys, _) = host_in_a("(execute-kbd-macro [f8 ?x ?y])");
    text(&mut vm, "(progn (setq t-index nil)
        (global-set-key [f8] (lambda () (interactive)
          (push executing-kbd-macro-index t-index) (sleep-for 0.05) (push executing-kbd-macro-index t-index)))
        (global-set-key [f11] (lambda () (interactive) (setq t-other (list 'typed executing-kbd-macro)))))");
    wait_in_a(&mut vm, &keys);
    keys.press(CommandEvent::Named("f11".into()));
    assert_eq!(step_of(vm.run_command_turn(TurnId(2)).unwrap()), Err(None), "the typed key runs");
    assert_eq!(text(&mut vm, "(list t-other (buffer-string) executing-kbd-macro)"), r#"((typed nil) "xyz" nil)"#);
    let step = vm.resume_command_turn(TurnId(1), Woke::Polled(Vec::new())).unwrap();
    assert_eq!(step_of(polled_until(&mut vm, 1, step, |_| false)), Err(None), "the macro ends");
    assert_eq!(text(&mut vm, "(list t-index (buffer-string) executing-kbd-macro)"), r#"((1 1) "xy!xyz" nil)"#);
}

/// What wakes a turn at STEP now, as the host samples it.
fn woken(step: &CommandStep) -> Option<Woke> {
    let CommandStep::Waiting(Wait::Poll { fds, deadline }) = step else { return None };
    let events = romacs_vm::poll_now(fds).unwrap();
    (events.iter().any(|&event| event != 0) || deadline.is_some_and(|at| at <= Instant::now())).then_some(Woke::Polled(events))
}

/// An older command's wait reads every process, but not the one a request
/// waits for: it ran the answer in its own turn, where the request's throw
/// has no catch and its log is claimed, and the request waited for ever.
#[test]
fn an_older_wait_leaves_a_request_its_answer() {
    let (mut vm, keys, _) = host_in_a("(while (not t-answer) (accept-process-output nil 5))");
    let body = r#"{"jsonrpc":"2.0","id":1,"result":"pong"}"#;
    let server = format!("read line; sleep 0.1; printf 'Content-Length: {}\\r\\n\\r\\n%s' '{body}'; exec sleep 30", body.len());
    text(&mut vm, &format!("(progn (require 'jsonrpc) (setq t-answer nil)
        (setq t-server (make-process :name \"server\" :connection-type 'pipe :noquery t :command (list \"sh\" \"-c\" {})))
        (setq t-conn (make-instance 'jsonrpc-process-connection :name \"server\" :process t-server))
        (global-set-key [f8] (lambda () (interactive) (setq t-answer (jsonrpc-request t-conn 'ping nil)))))",
        serde_json::to_string(&server).unwrap()));
    keys.press(CommandEvent::Named("f12".into()));
    let older = vm.run_command_turn(TurnId(1)).unwrap();
    keys.press(CommandEvent::Named("f8".into()));
    let mut turns = [(TurnId(1), older), (TurnId(2), vm.run_command_turn(TurnId(2)).unwrap())];
    let limit = Instant::now() + Duration::from_secs(5);
    while text(&mut vm, "t-answer") == "nil" && Instant::now() < limit {
        let sample = [woken(&turns[0].1), woken(&turns[1].1)];
        for ((id, step), woke) in turns.iter_mut().zip(sample) {
            if let Some(woke) = woke { *step = vm.resume_command_turn(*id, woke).unwrap(); }
        }
        std::thread::sleep(Duration::from_millis(2));
    }
    assert_eq!(text(&mut vm, "t-answer"), "\"pong\"", "{turns:?}");
    text(&mut vm, "(delete-process t-server)");
}
