;;; romacs-debug-header-tests.el --- Debugger explanations  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Code:

(require 'ert)
(require 'debug)
(require 'romacs-debug-explain)

(defun romacs-debug-header-tests--setup (reason source)
  "Enter debugger mode for REASON from SOURCE with the caller as frame zero."
  (let ((debugger-old-buffer source)
        (debugger-args (append reason '(:backtrace-base romacs-debug-header-tests--setup))))
    (debugger-mode)
    (debugger-setup-buffer debugger-args)))

(defun romacs-debug-header-tests--caller (reason source)
  (romacs-debug-header-tests--setup reason source))

(ert-deftest romacs-debug-header-original-context-and-frames ()
  (let ((source (current-buffer))
        (err '(wrong-number-of-arguments (2 . 2) 1))
        calls)
    (with-temp-buffer
      (cl-letf (((symbol-function 'romacs-debug-explain)
                 (lambda (error-data &optional callee _args)
                   (push (list (current-buffer) error-data callee) calls)
                   '(:cause "Two arguments required." :next "Supply both."
                     :guide "hidden"))))
        (romacs-debug-header-tests--caller (list 'error err) source)
        (goto-char (point-min))
        (forward-line)
        (should (looking-at "  Two arguments required\\.\n  Next: Supply both\\.\n"))
        (should-not (backtrace-get-index))
        (backtrace-forward-frame)
        (should (eq 0 (backtrace-get-index)))
        (backtrace-forward-frame)
        (should (eq 1 (backtrace-get-index)))
        (backtrace-backward-frame)
        (should (eq 0 (backtrace-get-index)))
        (backtrace-revert)
        (should (eq 0 (backtrace-get-index)))
        (should (string-search "Supply both." (buffer-string)))
        (should (equal calls (list (list source err 'romacs-debug-header-tests--caller))))))))

(ert-deftest romacs-debug-header-first-nonsignal ()
  (let ((signal-frame (backtrace-make-frame :fun 'signal))
        (named (backtrace-make-frame :fun 'example))
        (anonymous (backtrace-make-frame :fun '(lambda () nil))))
    (should (eq (romacs-debug-header--frame (list signal-frame named)) named))
    (should-not (romacs-debug-header--frame (list signal-frame anonymous named)))
    (should-not (romacs-debug-header--frame nil))))

(ert-deftest romacs-debug-header-fallback ()
  (let (calls)
    (cl-letf (((symbol-function 'romacs-debug-explain)
               (lambda (err &optional _callee _args)
                 (push err calls)
                 (when (eq (car err) 'error) (error "Unavailable")))))
      (dolist (reason '((error (void-variable x)) (error (error "oops")) (debug)))
        (with-temp-buffer
          (romacs-debug-header-tests--caller reason (current-buffer))
          (goto-char (point-min))
          (forward-line)
          (should (eq 0 (backtrace-get-index)))))
      (should (equal calls '((error "oops") (void-variable x)))))))

(ert-deftest romacs-debug-header-caller-in-debugger-buffer ()
  (let ((source (current-buffer)))
    (with-temp-buffer
      (let* ((frame (backtrace-make-frame :evald t :fun 'cons :args '(1)))
             (caller (backtrace-make-frame :evald t :fun 'mapcar :args '(cons (1))))
             (backtrace-frames (list frame caller))
             (err '(wrong-number-of-arguments cons 1)))
        (should (string-search "mapcar passes one argument"
                               (romacs-debug-header--hint err source frame)))
        (setf (backtrace-frame-evald caller) nil)
        (should-not (string-search "mapcar" (romacs-debug-header--hint err source frame)))))))

(ert-deftest romacs-debug-header-enclosing-call ()
  (let* ((frame (backtrace-make-frame :evald t :fun 'eval
                                      :args '((funcall (plist-get opts :on-done) nil 3))))
         (backtrace-frames (list frame))
         (hint (romacs-debug-header--hint '(void-function nil) (current-buffer) frame)))
    (should (string-search "Enclosing call: funcall via (plist-get opts :on-done)" hint))))

(defun romacs-debug-header-tests--rows ()
  "The current buffer's header as its breaks show it, a list of rows."
  (let ((end (next-single-property-change (point-min) 'backtrace-index)) (from (point-min)) pieces)
    (dolist (break (sort (overlays-in (point-min) (point-max)) :key #'overlay-start))
      (should (< (overlay-start break) end))
      (push (buffer-substring-no-properties from (overlay-start break)) pieces)
      (push (overlay-get break 'before-string) pieces)
      (setq from (overlay-start break)))
    (split-string (string-join (nreverse (cons (buffer-substring-no-properties from (1- end)) pieces))) "\n")))

(ert-deftest romacs-debug-header-breaks-at-the-window-edge ()
  "The error shows whole and a very long one leaves room, in the same text."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((width (window-max-chars-per-line))
             (value (string-join (make-list (/ width 12) "Ένα μεγάλο κείμενο, 日本語の長い文章です") " ")))
        (cl-flet ((rows (err)
                    (romacs-debug-header-tests--caller (list 'error err) (current-buffer))
                    (romacs-debug-header-tests--rows)))
          (let ((rows (rows `(error ,value))))
            (should (length> rows 1))
            (should-not (seq-some (lambda (row) (> (string-width row) width)) rows))
            (should (equal (concat "Debugger entered--Lisp error: (error \"" value "\")")
                           (buffer-substring-no-properties (point-min) (pos-eol))))
            ;; Back from a debugger entered in this one.
            (let ((state (debugger--save-buffer-state)))
              (rows '(error "oops"))
              (debugger--restore-buffer-state state)
              (should (equal rows (romacs-debug-header-tests--rows)))))
          ;; The window cuts the last row of one that is too long.
          (let ((rows (rows (list 'error (make-string 4000 ?x)))))
            (should (length= rows romacs-debug-header--rows))
            (should-not (seq-some (lambda (row) (> (string-width row) width)) (butlast rows)))))
        ;; The end of a line is no place to break it, however little room there is.
        (should-not (romacs-debug-header--breaks "語" 1))))))

(ert-deftest romacs-debug-header-fits-the-windows-that-show-it ()
  "Drawn beside the selected window it comes before the frames, and it takes
the room there is once a narrower window has gone."
  (save-window-excursion
    (let ((source (current-buffer)) (narrow (split-window nil -34 'left)))
      (with-temp-buffer
        (set-window-buffer narrow (current-buffer))
        (romacs-debug-header-tests--caller '(error (error "one two three four five six seven")) source)
        (should (equal (romacs-debug-header-tests--rows)
                       '("Debugger entered--Lisp error: " "    (error \"one two three four " "    five six seven\")")))
        (set-window-buffer (split-window (frame-root-window) nil 'below) (current-buffer))
        (romacs--run-window-change-functions)
        (delete-window narrow)
        (romacs--run-window-change-functions)
        (should (length= (romacs-debug-header-tests--rows) 1))
        ;; Once the debugger is left nothing fits it any more.
        (let ((shown (get-buffer-window)))
          (set-window-buffer (split-window shown -34 'left) (current-buffer)))
        (romacs--run-window-change-functions)
        (should (length= (romacs-debug-header-tests--rows) 3))
        (backtrace-mode)
        (should-not (overlays-in (point-min) (point-max)))))))

(provide 'romacs-debug-header-tests)
;;; romacs-debug-header-tests.el ends here
