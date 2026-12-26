;;; eshell-remote-command-tests.el --- Explicit local and remote Eshell commands -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'tramp)
(require 'eshell)
(require 'esh-proc)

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

;;; eshell-remote-command-tests.el ends here
