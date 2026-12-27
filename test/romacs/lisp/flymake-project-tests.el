;;; flymake-project-tests.el --- Project diagnostic aggregation  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'project)
(require 'flymake)

(ert-deftest flymake-project-diagnostics-preserve-precedence-and-order ()
  (with-temp-buffer
    (insert "abc")
    (setq default-directory (expand-file-name "flymake-project/" temporary-file-directory)
          buffer-file-name (expand-file-name "main.c")
          flymake-mode t)
    (romacs-problems-show)
    (let* ((project (cons 'transient default-directory))
           (other (expand-file-name "other.c"))
           (extra (expand-file-name "extra.c"))
           (local (flymake-make-diagnostic (current-buffer) 1 2 :error "local"))
           (first (flymake-make-diagnostic other '(1 . 0) nil :error "first"))
           (second (flymake-make-diagnostic other '(2 . 0) nil :error "second"))
           (last (flymake-make-diagnostic extra '(1 . 0) nil :error "last"))
           (flymake-list-only-diagnostics
            (list (list (copy-sequence buffer-file-name) first)
                  (list (propertize other 'eglot--server t) last)
                  (list (expand-file-name "../outside.c") second)
                  (list extra last))))
      (romacs-problems--settle-looks (list local first second))
      (romacs-problems-publish 'backend (list local first second))
      (dotimes (_ 2)
        (should (equal (romacs-problems-project-diagnostics project)
                       (list local first second last)))))))

(ert-deftest flymake-project-diagnostics-for-eca-and-consult ()
  "ECA can collect a project problem and Consult can label and rank it."
  (let* ((root (expand-file-name "flymake-eca/" temporary-file-directory))
         (file (expand-file-name "main.c" root))
         (project (cons 'transient root))
         (problem (flymake-make-diagnostic file '(1 . 0) nil :warning "unused"))
         (flymake-list-only-diagnostics (list (list file problem)))
         (found (car (flymake--project-diagnostics project)))
         (type (flymake-diagnostic-type found)))
    (should (eq problem found))
    (should (equal (flymake--lookup-type-property type 'flymake-type-name) "warning"))
    (should (= (flymake--severity type) (warning-numeric-level :warning)))))

(ert-deftest flymake-project-next-error-reads-a-burst-of-checks ()
  "Checks across buffers leave one project rebuild for next-error."
  (save-window-excursion
    (let* ((dir (file-name-as-directory (make-temp-file "checks" t)))
           (default-directory dir)
           (sources nil) (rebuilds 0)
           (flymake-start-on-flymake-mode nil))
      (unwind-protect
          (with-temp-buffer
            (flymake-project-diagnostics-mode)
            (setq romacs-problems--project (cons 'transient default-directory))
            (dotimes (i 8)
              (push (generate-new-buffer "checked") sources)
              (with-current-buffer (car sources)
                (insert "abc")
                (setq buffer-file-name (expand-file-name (format "%d.c" i)))
                (setq-local trusted-content :all
                            flymake-diagnostic-functions
                            (list (lambda (report &rest _)
                                    (funcall report (list (flymake-make-diagnostic
                                                           (current-buffer) 2 3 :error "check"))))))
                (flymake-mode 1)))
            (revert-buffer)
            (add-hook 'tabulated-list-revert-hook (lambda () (cl-incf rebuilds)) nil t)
            (dolist (source sources)
              (with-current-buffer source (flymake-start)))
            (should (zerop rebuilds))
            (let ((next-error-last-buffer (current-buffer)))
              (next-error 1 t)
              (should (memq (window-buffer) sources))
              (should (= (window-point) 2))
              (should (= rebuilds 1))
              (should (= (length tabulated-list-entries) (length sources)))))
        (mapc #'kill-buffer sources)
        (delete-directory dir)))))

(defmacro flymake-project-tests--with-list (&rest body)
  "Run BODY with a project listing and a reporter for one unvisited file."
  `(save-window-excursion
     (let* ((root (expand-file-name "flymake-list/" temporary-file-directory))
            (file (expand-file-name "main.c" root))
            (listing (generate-new-buffer "project problems"))
            (flymake-list-only-diagnostics nil))
       (unwind-protect
           (with-current-buffer listing
             (flymake-project-diagnostics-mode)
             (setq romacs-problems--project (cons 'transient root))
             (revert-buffer)
             (switch-to-buffer listing)
             (romacs--run-window-change-functions)
             (cl-flet ((report (text)
                         (romacs-problems-set-list-only
                          file (list (flymake-make-diagnostic file '(1 . 0) nil :error text)))))
               ,@body))
         (kill-buffer listing)))))

(ert-deftest flymake-project-restored-before-redisplay ()
  "A later push wakes a list hidden and restored within one command."
  (flymake-project-tests--with-list
   (save-window-excursion
     (switch-to-buffer (other-buffer listing))
     (report "hidden"))
   (romacs--run-window-change-functions)
   (should (eq (window-buffer) listing))
   (report "visible")
   (should (memq romacs-problems--list-refresh timer-list))
   (timer-event-handler romacs-problems--list-refresh)
   (should (string-match-p "visible" (buffer-string)))))

(ert-deftest flymake-project-retries-an-interrupted-rebuild ()
  "A failed refresh keeps its hook and a report during the retry survives."
  (flymake-project-tests--with-list
   (let ((attempt 0))
     (add-hook 'tabulated-list-revert-hook
               (lambda ()
                 (pcase (cl-incf attempt)
                   (1 (error "Project unavailable"))
                   (2 (signal 'quit nil))
                   (3 (report "during retry"))))
               90 t)
     (report "initial")
     (dotimes (_ 3) (romacs--safe-run-hooks 'pre-command-hook))
     (should (string-match-p "initial" (buffer-string)))
     (should (memq romacs-problems--list-refresh timer-list))
     (timer-event-handler romacs-problems--list-refresh)
     (should (string-match-p "during retry" (buffer-string)))
     (romacs--safe-run-hooks 'pre-command-hook)
     (should (= attempt 4)))))

(provide 'flymake-project-tests)
;;; flymake-project-tests.el ends here
