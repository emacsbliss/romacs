//! What runs while a command's turn waits, and what is left once it does
//! not: the send it quit, the keyboard macro it plays, and the timers its
//! wait runs.
use super::{host_in_a, polled_until, step_of, text, wait_in_a};
use romacs_core::{TurnId, Woke};
use romacs_vm::{CommandEvent, CommandStep};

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
