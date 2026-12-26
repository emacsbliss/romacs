//! An absolute name without a host is a local file, whatever the directory.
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
