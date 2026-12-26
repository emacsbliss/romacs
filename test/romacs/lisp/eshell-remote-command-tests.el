;;; eshell-remote-command-tests.el --- Explicit local and remote Eshell commands -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'tramp)
(require 'eshell)
(require 'esh-proc)

(defvar eshell-rm-interactive-query)
(defvar eshell-cp-interactive-query)
(defvar eshell-last-output-end)
(defvar eshell-history-file-name)

(defconst eshell-remote-command-tests--marker-script
  "printf '%s|%s' \"$INSIDE_EMACS\" \"$ESHELL_REMOTE_TEST_LOCAL\""
  "Shell code printing INSIDE_EMACS and a variable that must stay local.")

(defmacro eshell-remote-command-tests--with-mock-dir (&rest body)
  "Run BODY with `default-directory' a fresh `/mock:' directory."
  (declare (indent 0))
  `(let* ((tmp (make-temp-file "eshell-remote-command-" t))
          (default-directory (concat "/mock:local:" tmp "/"))
          (process-environment
           (append '("INSIDE_EMACS=probe,eshell" "ESHELL_REMOTE_TEST_LOCAL=secret")
                   process-environment)))
     (unwind-protect (progn ,@body)
       (ignore-errors (delete-directory tmp t)))))

(defun eshell-remote-command-tests--expected ()
  "The marker output a remote process should print."
  (format "probe,eshell,tramp:%s|" tramp-version))

(ert-deftest eshell-remote-command-inside-emacs-tagged-once ()
  (should (equal (romacs-remote--inside-emacs "30.1,eshell" "v1")
                 "30.1,eshell,tramp:v1"))
  (should (equal (romacs-remote--inside-emacs "30.1,eshell,tramp:v1" "v1")
                 "30.1,eshell,tramp:v1")))

(ert-deftest eshell-remote-command-process-file-carries-only-inside-emacs ()
  (eshell-remote-command-tests--with-mock-dir
    (with-temp-buffer
      (should (eql 0 (process-file "sh" nil t nil "-c"
                                   eshell-remote-command-tests--marker-script)))
      (should (equal (buffer-string) (eshell-remote-command-tests--expected))))))

(ert-deftest eshell-remote-command-make-process-carries-only-inside-emacs ()
  (eshell-remote-command-tests--with-mock-dir
    (let* ((out "")
           (proc (make-process
                  :name "eshell-remote-env"
                  :command (list "sh" "-c" eshell-remote-command-tests--marker-script)
                  :connection-type 'pipe
                  :file-handler t
                  :filter (lambda (_p chunk) (setq out (concat out chunk)))
                  :sentinel #'ignore))
           (deadline (+ (float-time) 5)))
      (while (and (process-live-p proc) (< (float-time) deadline))
        (accept-process-output proc 0.05))
      (should (eq (process-status proc) 'exit))
      (should (equal out (eshell-remote-command-tests--expected))))))

(ert-deftest eshell-remote-command-kill-signals-on-the-host ()
  "In a remote directory `kill' never signals the local process of that id."
  (eshell-remote-command-tests--with-mock-dir
    (let ((process (let ((default-directory "/")) (make-process :name "sleeper" :command '("sleep" "60") :noquery t)))
          (here nil))
      (unwind-protect
          (cl-letf (((symbol-function 'internal-default-signal-process) (lambda (&rest args) (push args here) 0)))
            (eshell/kill "-TERM" (process-id process))
            (with-timeout (5) (while (process-live-p process) (accept-process-output process 0.05)))
            (should-not here)
            (should (equal (list (process-status process) (process-exit-status process)) '(signal 15)))
            (should-error (eshell/kill "-TERM" 999999999)))
        (when (process-live-p process) (kill-process process))))))

(ert-deftest eshell-remote-command-local-prefix-runs-locally ()
  "\"/local:\" names Eshell's local host from a local or remote directory."
  (let* ((tmp (make-temp-file "eshell-remote-command-" t))
         (local (format "%s,eshell\n" emacs-version)))
    (unwind-protect
        (dolist (dir (list (file-name-as-directory tmp)
                           (concat "/mock:local:" tmp "/")))
          (let ((default-directory dir))
            (should (equal (list dir (eshell-command-result
                                      "/local:sh -c 'echo $INSIDE_EMACS'"))
                           (list dir local)))))
      (ignore-errors (delete-directory tmp t)))))

;; The host "local" is this machine, so what is recorded is the name that
;; reaches each file operation, and nothing is deleted or written by it.
(defun eshell-remote-command-tests--names (dir &rest commands)
  "Run Eshell COMMANDS in DIR; return the names given to delete and copy files."
  (let ((default-directory dir) (names nil) (eshell-rm-interactive-query nil) (eshell-cp-interactive-query nil))
    (eshell-command-result "echo")      ; Loads the modules first.
    (cl-letf (((symbol-function 'delete-file) (lambda (file &rest _) (push file names)))
              ((symbol-function 'copy-file) (lambda (from to &rest _) (push from names) (push to names))))
      (mapc #'eshell-command-result commands))
    (mapcar #'substring-no-properties (nreverse names))))

(ert-deftest eshell-remote-command-absolute-names-are-the-hosts ()
  "`rm /tmp/x' in a remote directory means the file that `cat /tmp/x' shows."
  (eshell-remote-command-tests--with-mock-dir
    (let* ((local (concat tmp "/")) (x (concat tmp "/x")))
      (dolist (name '("x" "y")) (write-region name nil (concat local name) nil 'silent))
      (dolist (host '("/mock:local:" ""))
        (let ((far (lambda (name) (concat host name)))
              (home (file-local-name (expand-file-name (concat host "~/x")))))
          (should (equal (eshell-remote-command-tests--names
                          (concat host local) (concat "rm " x) "rm ~/x" (concat "rm " tmp "/*") (concat "rm " tmp "/x*(.)")
                          (format "cp %s ~/y" x) (format "cp /mock:other:%s y" x))
                         (append (mapcar far (list x home x (concat tmp "/y") x x (concat (file-name-directory home) "y")))
                                 (list (concat "/mock:other:" x) "y"))))
          ;; What programs are given has no host, whether typed, from ~ or a glob.
          (let ((default-directory (concat host local)))
            (should (equal (eshell-command-result (format "*echo %s ~/x %s/x*" x tmp)) (concat (string-join (list x home x) " ") "\n")))
            (should (equal (eshell-command-result "*echo ~/none*") (concat (file-name-directory home) "none*\n")))
            (should (equal (eshell-command-result (format "cat %s | cat" x)) "x"))))))))

(ert-deftest eshell-remote-command-output-file-is-the-hosts ()
  "The file of $<COMMAND> is made, read and deleted on the host."
  (eshell-remote-command-tests--with-mock-dir
    (eshell-command-result "echo")
    (let ((made nil) (make (symbol-function 'make-temp-file)) (deleted nil) (delete (symbol-function 'delete-file)))
      (cl-letf (((symbol-function 'make-temp-file) (lambda (&rest args) (car (push (apply make args) made))))
                ((symbol-function 'delete-file) (lambda (file &rest args) (push (substring-no-properties file) deleted) (apply delete file args))))
        (should (equal (eshell-command-result "cat $<echo text>") "text"))
        (let ((name (string-trim (eshell-command-result "*echo $<echo text>"))))
          (should (equal (car deleted) (concat "/mock:local:" name)))
          (should (equal made deleted))
          (should-not (seq-filter #'file-exists-p deleted))
          ;; As part of an argument too, and Lisp is given the host's name.
          (write-region "text\n" nil (concat tmp "/file") nil 'silent)
          (should (equal (eshell-command-result "*grep -f$<echo text> file") "text\n"))
          (let ((given (eshell-remote-command-tests--arguments 'message "message $<echo text>")))
            (should (equal given (list (substring-no-properties (car made)))))
            (should (file-remote-p (car given)))))))))

(ert-deftest eshell-remote-command-writes-goes-and-links-on-the-host ()
  "A redirection, `cd' and `ln -s' mean the host's names too."
  (eshell-remote-command-tests--with-mock-dir
    (eshell-command-result "echo")
    (let ((written nil) (find (symbol-function 'find-file-noselect)))
      (cl-letf (((symbol-function 'find-file-noselect) (lambda (file &rest args) (push file written) (apply find file args))))
        (eshell-command-result (format "echo text > %s/out" tmp))
        (eshell-command-result "echo text > /dev/null"))
      (should (equal written (list (concat "/mock:local:" tmp "/out")))))
    (eshell-command-result (format "ln -s %s/out link" tmp))
    (should (equal (file-symlink-p (concat tmp "/link")) (concat tmp "/out")))
    (let ((names nil))
      (cl-letf (((symbol-function 'cd) (lambda (dir) (push (substring-no-properties dir) names) dir)))
        (dolist (command '("cd /usr" "cd" "cd /:/usr")) (eshell-command-result command)))
      (should (equal names '("/:/usr" "/mock:local:~" "/mock:local:/usr"))))))

;; Each function is replaced while its command runs: only its arguments matter.
(defun eshell-remote-command-tests--arguments (function command)
  "Return the arguments that the Eshell COMMAND calls FUNCTION with."
  (let ((given nil))
    (cl-letf (((symbol-function function) (lambda (&rest args) (setq given args) nil)))
      (eshell-command-result command))
    (mapcar (lambda (arg) (if (stringp arg) (substring-no-properties arg) arg)) given)))

(ert-deftest eshell-remote-command-lisp-functions-take-the-hosts-names ()
  "A Lisp function typed as a command acts on the host's files, not on this machine's."
  (eshell-remote-command-tests--with-mock-dir
    (eshell-command-result "echo")
    (dolist (case '((delete-file "delete-file /tmp/x" "/mock:local:/tmp/x")
                    (delete-file "funcall delete-file /tmp/x" "/mock:local:/tmp/x")
                    (delete-directory "delete-directory /tmp/x t" "/mock:local:/tmp/x" "t")
                    (make-directory "make-directory /tmp/x" "/mock:local:/tmp/x")
                    (copy-file "copy-file /tmp/x /mock:other:/y" "/mock:local:/tmp/x" "/mock:other:/y")
                    (rename-file "rename-file x /tmp/y" "x" "/mock:local:/tmp/y")
                    (add-name-to-file "add-name-to-file /tmp/x /tmp/y" "/mock:local:/tmp/x" "/mock:local:/tmp/y")
                    (set-file-modes "set-file-modes /tmp/x 420" "/mock:local:/tmp/x" 420)
                    (insert-file-contents "insert-file-contents /tmp/x" "/mock:local:/tmp/x")
                    (load "load /tmp/x" "/mock:local:/tmp/x")
                    (write-file "write-file /tmp/x" "/mock:local:/tmp/x")
                    (vc-delete-file "vc-delete-file /tmp/x" "/mock:local:/tmp/x")
                    (vc-rename-file "vc-rename-file /tmp/x /tmp/y" "/mock:local:/tmp/x" "/mock:local:/tmp/y")
                    (dired-create-directory "dired-create-directory /tmp/x" "/mock:local:/tmp/x")
                    (dired-create-empty-file "dired-create-empty-file /tmp/x" "/mock:local:/tmp/x")
                    ;; Only some arguments are files; the rest is text, and stays as typed.
                    (write-region "write-region /text nil /tmp/x" "/text" "nil" "/mock:local:/tmp/x")
                    (append-to-file "append-to-file 1 2 /tmp/x" 1 2 "/mock:local:/tmp/x")
                    (make-symbolic-link "make-symbolic-link /tmp/x /tmp/link" "/tmp/x" "/mock:local:/tmp/link")
                    (message "message /tmp/x" "/tmp/x")
                    (message "message /tmp/no-such*" "/tmp/no-such*")))
      (should (equal (cons (cadr case) (eshell-remote-command-tests--arguments (car case) (cadr case))) (cdr case))))
    (let ((home (file-local-name (expand-file-name "/mock:local:~/x"))))
      (should (equal (eshell-remote-command-tests--arguments 'make-symbolic-link "make-symbolic-link ~/x link") (list home "link"))))
    (let ((eshell-history-file-name (concat tmp "/history")))
      (write-region "ls\n" nil eshell-history-file-name nil 'silent)
      (should (equal (eshell-remote-command-tests--arguments 'eshell-write-history "history -w /tmp/h") '("/mock:local:/tmp/h"))))))

(defun eshell-remote-command-tests--complete (&rest commands)
  "Complete COMMANDS in an Eshell; return them and the names looked up."
  (let ((asked nil) (complete (symbol-function 'completion-file-name-table)))
    (with-temp-buffer
      (eshell-mode)
      (cl-letf (((symbol-function 'completion-file-name-table)
                 (lambda (name pred action)
                   (when (memq action '(nil t lambda)) (push name asked)) ; Others read no file.
                   (funcall complete name pred action))))
        (list (mapcar (lambda (command)
                        (goto-char (point-max))
                        (insert command)
                        (completion-at-point)
                        (substring-no-properties
                         (string-trim-right (delete-and-extract-region eshell-last-output-end (point-max)))))
                      commands)
              asked)))))

(ert-deftest eshell-remote-command-completes-absolute-names-on-the-host ()
  "They complete as they are typed, for programs and for Eshell's commands."
  (eshell-remote-command-tests--with-mock-dir
    (write-region "" nil (concat default-directory "a-long-name") nil 'silent)
    (pcase-let ((`(,completed ,asked) (eshell-remote-command-tests--complete (concat "*cat " tmp "/a-lo") (concat "rm " tmp "/a-lo"))))
      (should (equal completed (list (concat "*cat " tmp "/a-long-name") (concat "rm " tmp "/a-long-name"))))
      (should asked)
      (should-not (seq-remove #'file-remote-p asked)))))

(ert-deftest eshell-remote-command-completes-names-that-have-a-host ()
  "A name from ~ or on another host is looked up as it is."
  (eshell-remote-command-tests--with-mock-dir
    (let* ((home (file-local-name (expand-file-name "/mock:local:~/")))
           (file (let ((default-directory "/")) (make-temp-file (concat home "eshell-long-name-"))))
           (typed (substring (file-name-nondirectory file) 0 -2)))
      (unwind-protect
          (pcase-let ((`(,completed ,asked)
                       (eshell-remote-command-tests--complete (concat "cat ~/" typed) (concat "cat /mock:other:" home typed))))
            (should (equal completed (list (concat "cat ~/" (file-name-nondirectory file)) (concat "cat /mock:other:" file))))
            (should-not (seq-filter (lambda (name) (file-remote-p (file-local-name name))) asked)))
        (delete-file file)))))

;;; eshell-remote-command-tests.el ends here
