//! What runs while a command's turn waits, and what is left once it does
//! not: the send it quit, the keyboard macro it plays, and the timers its
//! wait runs.
use super::{Keys, host_in_a, text};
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
