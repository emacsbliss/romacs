;;; blood-mode-tests.el --- Editing Blood source and manifests  -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'blood-mode)

(defvar eglot-lsp-context)

(ert-deftest blood-mode-electric-headers-and-branches ()
  (with-temp-buffer
    (blood-mode)
    (let ((electric-indent-mode t)
          (source "fn f()
    needs { Fs }
    fails { Io } {
    // note
    if x > 1
        && y.a > 2 {
        work()
    } else if a {
        stop()
    }
    else if b { 2 }
    else if c { 3 }
    else { 4 }
}"))
      (add-hook 'post-self-insert-hook #'electric-indent-post-self-insert-function nil t)
      (dolist (ch (string-to-list (replace-regexp-in-string "^ +" "" source)))
        (let ((last-command-event ch))
          (if (= ch ?\n)
              (call-interactively (key-binding (kbd "RET")))
            (self-insert-command 1))))
      (should (equal (buffer-string) source))
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string) source)))))

(ert-deftest blood-mode-enter-without-closing-delimiters ()
  (with-temp-buffer
    (blood-mode)
    (dolist (step '(("fn f() {" . 4)
                    ("if ready { // go" . 8)
                    ("let data = [" . 12)
                    ("1," . 12)
                    ("]" . 8)
                    ("let n = // initial value" . 12)
                    ("1" . 8)
                    ("let text = \"\"\"" . 0)))
      (insert (car step))
      (indent-according-to-mode)
      (let ((last-command-event 13)
            (electric-indent-mode t))
        (call-interactively (key-binding (kbd "RET"))))
      (should (= (current-column) (cdr step))))))

(defconst blood-mode-tests--header
  "@derive(Copy)
pub struct Request {
    @tag
    path: str,
}
@inline
pub fn header(
    path: str,
) -> str
    needs { std.sys.Fs } {
    let text = \"\"\"
|        a \" // {
|\t  one
|        \"\"\"
    let raw = r##\"
|  \"# // {
|\"##
    let tail = r\"path\\\" // after raw string
    let value = \"hi ${g(\"}\")}
|\ta tab \"
    match path {
        \"one\" =>
            text.trim(),
        _ => raw,
    }
}"
  "Header with | marking literal whitespace as in editors/nvim/test/indent.lua.")

(ert-deftest blood-mode-reindent-code-around-string-contents ()
  (with-temp-buffer
    (let* ((source blood-mode-tests--header)
           (expected (replace-regexp-in-string "^|" "" source)))
      (insert (replace-regexp-in-string (rx bol (or (+ " ") "|")) "" source))
      (blood-mode)
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string) expected))
      (goto-char (point-min))
      (dolist (text '("a \"" "\"# //"))
        (search-forward text)
        (should (nth 3 (syntax-ppss)))
        (should-not (nth 4 (syntax-ppss))))
      (search-forward "after raw string")
      (should (nth 4 (syntax-ppss)))
      (search-forward "a tab")
      (should (nth 3 (syntax-ppss)))
      (search-forward "match")
      (should-not (nth 8 (syntax-ppss))))))

(ert-deftest blood-mode-syntax-across-slices-and-edits ()
  (with-temp-buffer
    (let ((syntax-propertize-slice-size 10)
          (syntax-propertize-chunk-size 3))
      (insert "fn f() {
    let x = \"prefix
    ${
        display(\"world\")
    } suffix
    end\" // comment
    let y = r##\"
    \"# // raw
    \"## // done
}")
      (blood-mode)
      (goto-char (point-min))
      (search-forward "prefix")
      (should (nth 3 (syntax-ppss)))
      (search-forward "display")
      (should-not (nth 8 (syntax-ppss)))
      (search-forward "world")
      (should (nth 3 (syntax-ppss)))
      (search-forward "suffix")
      (should (nth 3 (syntax-ppss)))
      (search-forward "comment")
      (should (nth 4 (syntax-ppss)))
      (search-forward "raw")
      (should (nth 3 (syntax-ppss)))
      (search-forward "done")
      (should (nth 4 (syntax-ppss)))
      (search-backward "display")
      (insert "ns.")
      (search-forward "suffix")
      (should (nth 3 (syntax-ppss)))
      (search-forward "comment")
      (should (nth 4 (syntax-ppss)))
      (search-forward "raw")
      (insert " text")
      (search-forward "done")
      (should (nth 4 (syntax-ppss))))))

(ert-deftest blood-mode-toggle-multiline-interpolation ()
  (with-temp-buffer
    (insert "fn f() {\n    let x = \"prefix\n      word\n    tail\" // done\n}")
    (blood-mode)
    (syntax-ppss (point-max))
    (dolist (replacement '("wording" "${wording}" "word"))
      (goto-char (point-min))
      (forward-line 2)
      (back-to-indentation)
      (delete-region (point) (line-end-position))
      (insert replacement)
      (search-backward "word")
      (should (eq (not (nth 3 (syntax-ppss))) (string-prefix-p "$" replacement)))
      (search-forward "done")
      (should (nth 4 (syntax-ppss))))))

(ert-deftest blood-mode-declarations-and-methods ()
  (with-temp-buffer
    (insert "namespace demo
@derive(Copy)
pub struct Conn { fd: u64 }
/// Opens a connection.
pub fn Conn.new() -> Conn {
    let fd = open(1)
    Conn { fd: fd }
}
impl Show for Conn {}
test \"connect\" { Conn.new() }
")
    (blood-mode)
    (should-not (treesit-node-check (treesit-buffer-root-node 'blood) 'has-error))
    (let ((index (funcall imenu-create-index-function)))
      (dolist (entry '(("Namespace" . "demo") ("Struct" . "Conn")
                       ("Function" . "new") ("Implementation" . "Show for Conn")
                       ("Test" . "\"connect\"")))
        (should (assoc (cdr entry) (cdr (assoc (car entry) index))))))
    (goto-char (point-min))
    (search-forward "open(1)")
    (should (beginning-of-defun))
    (should (looking-at-p "pub fn Conn"))
    (end-of-defun)
    (should (looking-at-p "impl Show"))
    (search-backward "new")
    (replace-match "open_fd")
    (font-lock-ensure)
    (should (eq (get-text-property (1- (point)) 'face)
                'font-lock-function-name-face))
    (should (assoc "open_fd" (cdr (assoc "Function" (funcall imenu-create-index-function)))))))

(ert-deftest blood-mode-highlights-blood-roles ()
  (with-temp-buffer
    (insert "/// Send a message.
pub fn Conn.send(name: str) {
    let message = \"hi $name\\n\"
    write(b\"bytes\", c\"msg\", message, 42) // send
}")
    (let ((treesit-font-lock-level 4))
      (blood-mode)
      (font-lock-ensure))
    (goto-char (point-min))
    (dolist (entry '(("///" . font-lock-doc-face) ("pub" . font-lock-keyword-face)
                     ("send" . font-lock-function-name-face)
                     ("name" . font-lock-variable-name-face)
                     ("str" . font-lock-type-face)
                     ("message" . font-lock-variable-name-face)
                     ("hi" . font-lock-string-face)
                     ("$name" . font-lock-variable-use-face)
                     ("\\n" . font-lock-escape-face)
                     ("write" . font-lock-function-call-face)
                     ("bytes" . font-lock-string-face) ("msg" . font-lock-string-face)
                     ("42" . font-lock-number-face) ("//" . font-lock-comment-face)))
      (search-forward (car entry))
      (should (eq (get-text-property (match-beginning 0) 'face) (cdr entry))))))

(ert-deftest blood-mode-project-precedence-is-local ()
  (ert-with-temp-directory dir :suffix "-blood"
    (let* ((root (file-name-as-directory dir))
           (pkg (expand-file-name "lib/" root))
           (src (expand-file-name "src/" pkg))
           (project-find-functions (list (lambda (_) (cons 'transient src)))))
      (make-directory src t)
      (with-temp-buffer
        (setq default-directory src)
        (blood-mode)
        (let ((eglot-lsp-context t))
          (should (equal (project-root (project-current)) src))
          (write-region "Package {}" nil (expand-file-name "package.blood" pkg))
          (should (equal (project-root (project-current)) pkg))
          (write-region "Workspace {}" nil (expand-file-name "workspace.blood" root))
          (should (equal (project-root (project-current)) root)))
        (should (equal (project-root (project-current)) src)))
      (let ((eglot-lsp-context t))
        (should (equal (project-root (project-current nil src)) src))))))

(provide 'blood-mode-tests)
;;; blood-mode-tests.el ends here
