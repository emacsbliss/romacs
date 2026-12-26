//! What is named without a host is local, and what is not local stays alone.
use romacs_vm::Vm;
include!("support/eval_or_error.rs");

/// A program in a remote directory names its own files so: written to the
/// host instead, a history or a backup lands on the wrong machine.
#[test]
fn an_absolute_name_in_a_remote_directory_is_local() {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    let source = r#"(progn
      (setq romacs-remote-mode t
            file-name-handler-alist '(("\\`/mock:" . romacs-remote-file-name-handler))
            default-directory "/mock:h:/tmp/")
      (list (expand-file-name "/etc/hosts")
            (expand-file-name "/a/../etc/hosts" "/mock:h:/tmp/")
            (equal (expand-file-name "~/x") (expand-file-name "~/x" "/"))
            (expand-file-name "x")
            (expand-file-name "/mock:other:/x")))"#;
    assert_eq!(eval(&mut vm, source), r#"("/etc/hosts" "/etc/hosts" t "/mock:h:/tmp/x" "/mock:other:/x")"#);
}

/// What a command typed in Eshell names is on the host of its directory.
#[test]
fn an_absolute_name_is_the_hosts_where_lisp_says_so() {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    let source = r#"(progn
      (setq romacs-remote-mode t
            file-name-handler-alist '(("\\`/mock:" . romacs-remote-file-name-handler))
            absolute-file-names-on-host t
            default-directory "/mock:h:/tmp/")
      (list (expand-file-name "/a/../etc/hosts")
            (equal (expand-file-name "~/x") (expand-file-name "/mock:h:~/x"))
            (expand-file-name "x")
            (expand-file-name "/mock:other:/x")
            (expand-file-name "/x" "/")))"#;
    assert_eq!(eval(&mut vm, source), r#"("/mock:h:/etc/hosts" t "/mock:h:/tmp/x" "/mock:other:/x" "/x")"#);
}

/// The id may be anyone's here: this test's own process, say.
#[test]
fn a_process_id_of_another_host_is_not_signalled_here() {
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    let source = r#"(list (internal-default-signal-process (emacs-pid) 0)
                          (condition-case err (internal-default-signal-process (emacs-pid) 0 "/ssh:h:") (error (car err))))"#;
    assert_eq!(eval(&mut vm, source), "(0 error)");
}
