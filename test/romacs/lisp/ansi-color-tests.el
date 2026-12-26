;;; ansi-color-tests.el --- Streaming program output -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A change hook can move later escapes after the scanner has already
;; computed their positions.  Exercise this across a process chunk boundary.

;;; Code:

(require 'ansi-color)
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

;;; ansi-color-tests.el ends here
