;;; nix-tools-tests.el --- Tests for the Nix commands  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The commands run against a fake Nix, a script that writes what Nix 2.36
;; wrote for the same request, and once against an installed Nix, offline
;; and building nothing.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'nix-tools)
(require 'romacs-term-compat)

(defvar romacs-term-open-function)

(defun nix-tools-tests--wait (predicate)
  "Handle process output until PREDICATE holds; fail after 20 seconds."
  (with-timeout (20 (ert-fail "Nix did not get there in time"))
    (while (not (funcall predicate)) (accept-process-output nil 0.05))))

(defun nix-tools-tests--finish (buffer)
  "Wait for the process of BUFFER to end and return BUFFER's text."
  (nix-tools-tests--wait (lambda () (not (get-buffer-process buffer))))
  (with-current-buffer buffer (buffer-string)))

(defun nix-tools-tests--write (name text)
  "Write TEXT to NAME in `default-directory' and return its full name."
  (let ((file (expand-file-name name)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert text))
    file))

(defmacro nix-tools-tests--with-nix (script &rest body)
  "Run BODY in a new directory where Nix is the shell SCRIPT.
SCRIPT finds its arguments, one a line, in the file argv.  A run that is
still going is replaced without a question."
  (declare (indent 1))
  `(let* ((directory (file-name-as-directory (file-truename (make-temp-file "nix tools" t))))
          (default-directory directory)
          (nix-executable (nix-tools-tests--write "bin/nix" (concat "#!/bin/sh\nprintf '%s\\n' \"$@\" > '"
                                                                    directory "argv'\n" ,script "\n")))
          (nix-build-executable nix-executable)
          (compilation-always-kill t)
          (before (buffer-list)))
     (set-file-modes nix-executable #o755)
     (unwind-protect (save-window-excursion ,@body)
       (dolist (buffer (seq-difference (buffer-list) before))
         (when-let* ((process (get-buffer-process buffer))) (delete-process process))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory directory t))))

(defun nix-tools-tests--argv ()
  "The arguments the last fake Nix got."
  (with-temp-buffer
    (insert-file-contents "argv")
    (split-string (buffer-string) "\n" t)))

(ert-deftest nix-tools-arguments-reach-nix-whole ()
  "What a person types is never shell syntax, nor an option of Nix."
  (nix-tools-tests--with-nix "true"
    (let ((file (expand-file-name "a $(touch pwned); b.nix")))
      (nix-tools-tests--finish (nix-build file "x y;z"))
      (should (equal (nix-tools-tests--argv) (list file "-A" "x y;z")))
      (nix-tools-tests--finish (nix-log file "--impure"))
      (should (equal (nix-tools-tests--argv) (list "log" "-f" file "--" "--impure")))
      (nix-tools-tests--finish (nix-build "<nixpkgs>" "hello"))
      (should (equal (nix-tools-tests--argv) '("<nixpkgs>" "-A" "hello")))
      (nix-tools-tests--finish (nix-search "--json  vim|$HOME" "nixpkgs"))
      (should (equal (nix-tools-tests--argv) '("search" "--" "nixpkgs" "--json" "vim|$HOME")))
      (should-not (file-exists-p "pwned")))))

(ert-deftest nix-tools-flake-runs-at-its-root ()
  "A flake command works from a subdirectory, with the options switched on."
  (nix-tools-tests--with-nix "pwd"
    (should-error (nix-flake) :type 'user-error)
    (nix-tools-tests--write "flake.nix" "{ }")
    (let ((root default-directory)
          (default-directory (file-name-directory (nix-tools-tests--write "src/a/b" ""))))
      (with-temp-buffer
        (should (string-search (concat "\n" (directory-file-name root) "\n")
                               (nix-tools-tests--finish (nix-flake-show))))
        (should (equal (let ((default-directory root)) (nix-tools-tests--argv)) '("flake" "show" ".")))
        (setq-local nix-flake--impure t)
        (nix-tools-tests--finish (nix-flake-build "a b"))
        (should (equal (let ((default-directory root)) (nix-tools-tests--argv))
                       '("build" "--impure" ".#a b")))
        (nix-tools-tests--finish (nix-flake-update '("nixpkgs")))
        (should (equal (let ((default-directory root)) (nix-tools-tests--argv))
                       '("flake" "update" "--impure" "--" "nixpkgs")))))))

(ert-deftest nix-tools-update-refuses-a-kept-lock-file ()
  "Nix has no such option for an update, which is there to change that file."
  (nix-tools-tests--with-nix "true"
    (nix-tools-tests--write "flake.nix" "{ }")
    (with-temp-buffer
      (setq-local nix-flake--no-update-lock-file t)
      (should-error (nix-flake-update) :type 'user-error)
      (should-error (nix-flake-update '("nixpkgs")) :type 'user-error)
      (should-not (file-exists-p "argv")))))

(ert-deftest nix-tools-output-spares-a-namesake ()
  "A person's buffer of the same name is kept, and so is renamed output.
Nix's own buffer is used again."
  (nix-tools-tests--with-nix "true"
    (let ((notes (generate-new-buffer "*nix-build*")) (buffer nil) (name nil))
      (cl-flet ((build () (let ((made (nix-build "default.nix"))) (nix-tools-tests--finish made) made)))
        (with-current-buffer notes (insert "my notes"))
        (setq buffer (build) name (buffer-name buffer))
        (should-not (eq buffer notes))
        (should (eq (build) buffer))
        (with-current-buffer buffer (rename-uniquely))
        (with-current-buffer notes (rename-buffer name))
        (should-not (memq (build) (list buffer notes)))
        (should (equal (with-current-buffer notes (buffer-string)) "my notes"))
        (should (string-search "Nix finished" (with-current-buffer buffer (buffer-string))))))))

(ert-deftest nix-tools-project-file-is-found-from-below ()
  "A relative `nix-file' from .dir-locals.el holds in subdirectories, unasked."
  (nix-tools-tests--with-nix "true"
    (let ((file (nix-tools-tests--write "nix/release.nix" "{ }")))
      (nix-tools-tests--write ".dir-locals.el" "((nil . ((nix-file . \"nix/release.nix\"))))")
      (with-current-buffer (find-file-noselect (nix-tools-tests--write "src/a.txt" ""))
        (should (equal nix-file "nix/release.nix"))
        (should (equal (nix-tools--default-file) file))))))

(ert-deftest nix-tools-errors-lead-to-the-source ()
  "Nix colours a place it writes to anything but a dumb terminal."
  (nix-tools-tests--with-nix
      "test $TERM = dumb || c=$(printf '\\033[35;1m')
echo \"error: undefined variable 'nope'\"; echo \"       at $c$PWD/bad.nix:2:5:\"; exit 1"
    (nix-tools-tests--write "bad.nix" "{\n  b = nope;\n}\n")
    (let* ((buffer (nix-build "bad.nix")) (text (nix-tools-tests--finish buffer)))
      (should (string-search "exited abnormally with code 1" text))
      (with-current-buffer buffer (next-error 1 t))
      (should (equal (buffer-name (window-buffer)) "bad.nix"))
      (with-current-buffer "bad.nix"
        (should (equal (list (line-number-at-pos) (current-column)) '(2 4)))))))

(ert-deftest nix-tools-edit-visits-the-definition ()
  "Nix gives the line to an editor named emacs, and warnings around it."
  (nix-tools-tests--with-nix
      "echo 'warning: dirty'; case $EDITOR in *emacs*) echo \"$EDITOR +2 $PWD/pkg.nix\" | cut -c6-;; *) echo \"$PWD/pkg.nix\";; esac"
    (nix-tools-tests--write "pkg.nix" "{\n  hello = 1;\n}\n")
    (switch-to-buffer (get-buffer-create "origin"))
    (let ((buffer (nix-edit "default.nix" "hello")))
      (should-not (get-buffer-window buffer))
      (nix-tools-tests--finish buffer)
      (should (equal (buffer-name (window-buffer)) "pkg.nix"))
      (should (= (with-current-buffer "pkg.nix" (line-number-at-pos)) 2)))))

(ert-deftest nix-tools-edit-leaves-a-person-who-moved-on ()
  (nix-tools-tests--with-nix "echo \"emacs +2 $PWD/pkg.nix\""
    (switch-to-buffer (get-buffer-create "origin"))
    (let ((buffer (nix-edit "default.nix" "hello")))
      (switch-to-buffer (get-buffer-create "elsewhere"))
      (nix-tools-tests--finish buffer)
      (should (equal (buffer-name (window-buffer)) "elsewhere")))))

(ert-deftest nix-tools-edit-failure-shows-its-output ()
  "A failed run visits nothing, even when it wrote a place."
  (nix-tools-tests--with-nix "echo \"emacs +2 $PWD/pkg.nix\"; exit 1"
    (switch-to-buffer (get-buffer-create "origin"))
    (let ((buffer (nix-edit "default.nix" "hello")))
      (nix-tools-tests--finish buffer)
      (should-not (get-buffer "pkg.nix"))
      (should (get-buffer-window buffer)))))

(ert-deftest nix-tools-edit-stopped-or-replaced-visits-nothing ()
  "Only the last run visits, and a stopped one shows nothing.
Nix catches the interrupt and exits 1, as after an error."
  (nix-tools-tests--with-nix
      "trap 'echo error: interrupted; kill $!; exit 1' INT
for name; do :; done
test $name = quick || { sleep 20 > /dev/null 2>&1 & }
echo \"emacs +1 $PWD/$name.nix\"; wait"
    (switch-to-buffer (get-buffer-create "origin"))
    (cl-flet ((start-slow ()
                (let ((buffer (nix-edit "default.nix" "slow")))
                  (nix-tools-tests--wait
                   (lambda () (with-current-buffer buffer (string-search "slow.nix" (buffer-string)))))
                  buffer)))
      (let ((buffer (start-slow)))
        (with-current-buffer buffer (kill-compilation))
        (nix-tools-tests--finish buffer)
        (should (equal (buffer-name (window-buffer)) "origin"))
        (should-not (get-buffer-window buffer)))
      ;; As `list-processes' deletes one: no interrupt comes before it.
      (let ((buffer (start-slow)))
        (delete-process (get-buffer-process buffer))
        (nix-tools-tests--finish buffer)
        (should (equal (buffer-name (window-buffer)) "origin"))
        (should-not (get-buffer-window buffer)))
      (start-slow)
      (let ((buffer (nix-edit "default.nix" "quick")))
        (should-not (get-buffer-window buffer))
        (nix-tools-tests--finish buffer))
      (should (equal (buffer-name (window-buffer)) "quick.nix"))
      (should-not (get-buffer "slow.nix"))
      (switch-to-buffer "origin")
      (let* ((buffer (start-slow)) (process (get-buffer-process buffer)))
        (kill-buffer buffer)
        (nix-tools-tests--wait (lambda () (not (process-live-p process))))
        (should (equal (buffer-name (window-buffer)) "origin"))))))

(ert-deftest nix-tools-terminals-run-nix ()
  "The REPL is one terminal, started again once it ended; run gets its own.
A buffer that only has the REPL's name is left alone.
Without a terminal host, a list of the scripts it is given stands for it."
  (nix-tools-tests--with-nix "true"
    (nix-tools-tests--write "flake.nix" "{ }")
    (let* ((root default-directory) (started nil) (running t) (nix-tools--repl nil)
           (other (get-buffer-create "*nix repl*"))
           (romacs-term-open-function
            (lambda (script directory) (push (list script directory (current-buffer)) started)
              (length started))))
      (cl-letf (((symbol-function 'romacs-select-buffer) #'switch-to-buffer)
                ((symbol-function 'romacs--term-running-p) (lambda (_) running))
                ((symbol-function 'romacs--term-state) (lambda (_) (list :running running)))
                ((symbol-function 'romacs--term-close) #'ignore))
        (unwind-protect
            (progn
              (nix-repl)
              (let ((repl (current-buffer)))
                (should-not (eq repl other))
                (call-process (caar started))
                (should (equal (nix-tools-tests--argv) '("repl")))
                (switch-to-buffer (get-buffer-create "origin"))
                (nix-repl)
                (should (eq (window-buffer) repl))
                (should (= (length started) 1))
                (setq running nil)
                (nix-repl)
                (should (= (length started) 2))
                (should-not (eq (window-buffer) repl))
                (should (buffer-live-p repl))
                (should (buffer-live-p other)))
              (let ((default-directory (file-name-directory (nix-tools-tests--write "src/a" ""))))
                (nix-flake-run "a $(b)"))
              (should (equal (cadar started) root))
              (call-process (caar started))
              (should (equal (nix-tools-tests--argv) '("run" ".#a $(b)"))))
          (setq running nil)
          (mapc (lambda (start) (kill-buffer (nth 2 start))) started))))))

(ert-deftest nix-tools-real-nix-offline ()
  "An installed Nix takes these command lines and its answers are understood."
  (let ((nix (executable-find "nix")))
    (skip-unless nix)
    (nix-tools-tests--with-nix
        (format "HOME=$PWD/home exec %s --offline --extra-experimental-features 'nix-command flakes' \"$@\"" nix)
      (nix-tools-tests--write "flake.nix" "{ outputs = _: { greeting = \"hi\"; }; }")
      (nix-tools-tests--write
       "default.nix"
       (format "{\n  hello = derivation { name = \"hello\"; system = \"any\"; builder = \"none\"; }
    // { meta.position = \"%s:2\"; };\n}\n" (expand-file-name "default.nix")))
      (should (string-search "greeting" (nix-tools-tests--finish (nix-flake-show))))
      (let ((text (nix-tools-tests--finish (nix-log "default.nix" "hello"))))
        ;; It read the file, so what it names is the build it has no log of.
        (should (string-match "-- hello\n\\(\\(?:.*\n\\)*\\)\nNix exited abnormally" text))
        (should (string-search "hello" (match-string 1 text)))
        (should-not (string-search "default.nix" (match-string 1 text))))
      (switch-to-buffer (get-buffer-create "origin"))
      (nix-tools-tests--finish (nix-edit "default.nix" "hello"))
      (should (equal (buffer-name (window-buffer)) "default.nix"))
      (should (= (with-current-buffer "default.nix" (line-number-at-pos)) 2)))))

(provide 'nix-tools-tests)
;;; nix-tools-tests.el ends here
