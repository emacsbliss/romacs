//! Command completion parks a byte prefix and scans a folded prefix in place.
use super::directory::wait_tests::{corpus, parked, resumed, text, vm};
use crate::host::{Since, entries_read_with, take_blocked_by};
use romacs_core::TurnId;
use std::os::unix::fs::{PermissionsExt, symlink};

#[test]
fn parked_command_filter_keeps_executables_and_follows_links() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path().join("held");
    let name = corpus(&dir);
    std::fs::set_permissions(dir.join("a"), std::fs::Permissions::from_mode(0o700)).unwrap();
    symlink("a", dir.join("link")).unwrap();
    symlink("d.txt", dir.join("subdir")).unwrap();
    let mut vm = vm();
    let form = format!(r#"(setq r (romacs--command-completions "" {name} 'file-executable-p nil))"#);
    let step = parked(&mut vm, TurnId(1), &form, &dir);
    std::fs::write(tmp.path().join("release"), "").unwrap();
    resumed(&mut vm, TurnId(1), step);
    assert_eq!(text(&mut vm, "(sort r #'string-lessp)"), r#"("a" "link")"#);
}

#[test]
fn folded_command_quit_precedes_the_next_access() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("foo"), "").unwrap();
    let mut vm = vm();
    let signal = vm.quit_signal();
    let form = format!(r#"(let ((completion-ignore-case t))
        (condition-case nil (progn (romacs--command-completions "F" {:?} 'file-executable-p nil)
                                   'finished) (quit 'quit)))"#, dir.path());
    let read = entries_read_with(1, move || {
        drop(take_blocked_by(Since::Take));
        signal.interrupt();
    }, || {
        let answer = text(&mut vm, &form);
        assert!(!take_blocked_by(Since::Take).iter().any(|t| t.api == "access"), "access after C-g");
        assert_eq!(answer, "quit");
    });
    assert_eq!(read, 1);
}
