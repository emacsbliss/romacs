;;; ansi-color-tests.el --- Streaming program output -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A change hook can move later escapes after the scanner has already
;; computed their positions.  Exercise this across a process chunk boundary.

;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'ert)

(ert-deftest ansi-color-hook-moves-reset-after-split-rgb ()
  "A hook inserting text after stripping a split CSI moves the next reset."
  (with-temp-buffer
    (let ((ansi-color-apply-face-function #'ansi-color-apply-text-property-face)
          inserted)
      (insert "prompt> \e[1;38;2;1;2")
      (ansi-color-apply-on-region 9 (point-max))
      (let ((start (point-max)))
        (insert ";3mword\e[0m plain")
        (let ((after-change-functions
               (list (lambda (beg end old)
                       (when (and (> old 0) (= beg end) (not inserted))
                         (setq inserted t)
                         (save-excursion (goto-char beg) (insert "X")))))))
          (ansi-color-apply-on-region start (point-max))))
      (should (equal (buffer-string) "prompt> Xword plain"))
      (should (equal (get-text-property 13 'font-lock-face)
                     '(ansi-color-bold (:foreground "#010203"))))
      (should-not (get-text-property 14 'font-lock-face)))))

(ert-deftest ansi-color-rejects-backwards-section ()
  "A later section's active colour must never shift deletes past END."
  (with-temp-buffer
    (insert "one\e[32mg\e[0m\n")
    (let ((end (point)))
      (insert "two\e[34mb\e[0m\n")
      (let ((beg (point)))
        (insert "\e[31mred")
        (let ((limit (point)))
          (insert " unrelated text after the coloured section")
          (ansi-color-apply-on-region beg limit)))
      (let ((before (buffer-string)))
        (should (equal (should-error (ansi-color-apply-on-region 1 end))
                       '(error "Invalid search bound (wrong side of point)")))
        (should (equal-including-properties before (buffer-string)))))))

(ert-deftest ansi-color-quit-during-deletion-can-resume ()
  "A quit at the native deletion poll must leave resumable colours."
  (with-temp-buffer
    (let ((ansi-color-apply-face-function #'ansi-color-apply-text-property-face)
          (delete (symbol-function 'romacs--line-events-delete))
          interrupted)
      (insert "a\e[1mred\e[0m-\e[4mgreen\e[0m.")
      (condition-case nil
          (cl-letf (((symbol-function 'romacs--line-events-delete)
                     (lambda (spans from)
                       (let ((inhibit-quit t)) (setq quit-flag t))
                       (funcall delete spans from))))
            (ansi-color-apply-on-region 1 (point-max))
            (romacs--maybe-quit))
        (quit (setq interrupted t)))
      (should interrupted)
      (ansi-color-apply-on-region 1 (point-max))
      (should (equal (buffer-string) "ared-green."))
      (should (eq (get-text-property 2 'font-lock-face) 'ansi-color-bold))
      (should-not (get-text-property 5 'font-lock-face))
      (should (eq (get-text-property 6 'font-lock-face) 'ansi-color-underline)))))

(ert-deftest ansi-color-split-palette-in-narrowed-output ()
  "The batch origin is the accessible start, even if BEGIN precedes it."
  (with-temp-buffer
    (let ((ansi-color-apply-face-function #'ansi-color-apply-text-property-face))
      (insert "old|\e[38;5;19")
      (narrow-to-region 5 (point-max))
      (ansi-color-apply-on-region 1 (point-max))
      (let ((beg (point)))
        (insert "6mλ\e[0m.")
        ;; Cross the 128-escape boundary with another styled word.
        (dotimes (_ 64) (insert "\e[1mx\e[0m"))
        ;; Replaying the first group would silently delete this suffix.
        (insert (make-string 600 ?-))
        (ansi-color-apply-on-region beg (point-max)))
      (widen)
      (should (equal (buffer-string) (concat "old|λ." (make-string 64 ?x) (make-string 600 ?-))))
      (should (eq (get-text-property 70 'font-lock-face) 'ansi-color-bold))
      (should (equal (get-text-property 5 'font-lock-face) '(:foreground "#FF0000")))
      (should-not (get-text-property 6 'font-lock-face)))))

(ert-deftest ansi-color-strip-around-read-only-prompt ()
  "A protected prompt between two escapes must survive stripping."
  (dolist (strip '(ansi-color-filter-region ansi-color-apply-on-region))
    (with-temp-buffer
      (insert "out\e[0m$ \e[Knext")
      (put-text-property 8 10 'read-only t)
      (funcall strip 1 (point-max))
      (should (equal (buffer-string) "out$ next"))
      (should (get-text-property 4 'read-only)))))

(ert-deftest ansi-color-resume-after-narrowing-above-output ()
  "A hidden output chunk must not move the active colour into older text."
  (with-temp-buffer
    (let ((ansi-color-apply-face-function #'ansi-color-apply-text-property-face))
      (insert "old text\n\e[1mone")
      (ansi-color-apply-on-region 1 (point-max))
      (let ((beg (point)))
        (insert " two\e[0m")
        (let ((end (point)))
          (save-restriction
            (narrow-to-region 1 4)
            (should-error (ansi-color-apply-on-region beg end) :type 'args-out-of-range))
          (goto-char end)
          (insert " plain")
          (ansi-color-apply-on-region end (point-max)))
        (should (equal (buffer-string) "old text\none two plain"))
        (should-not (get-text-property 5 'font-lock-face))
        (should (eq (get-text-property beg 'font-lock-face) 'ansi-color-bold))
        (should-not (get-text-property (1- (point-max)) 'font-lock-face))))))

;;; ansi-color-tests.el ends here
