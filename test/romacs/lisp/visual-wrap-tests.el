;;; visual-wrap-tests.el --- Narrowed-buffer tests for visual-wrap -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'jit-lock)
(require 'visual-wrap)

(ert-deftest visual-wrap-narrowed-unsafe-display-terminates ()
  "Stop scanning unsafe display properties at narrowed `point-max'."
  (with-temp-buffer
    (insert (propertize "actual text" 'display "replacement"))
    (narrow-to-region 2 4)
    (should (equal (visual-wrap-prefix-function (point-min) (point-max))
                   '(jit-lock-bounds 2 . 4)))
    (should-not (get-text-property (point-min) 'wrap-prefix))
    (should (equal (get-text-property (point-min) 'display) "replacement"))))

(ert-deftest visual-wrap-narrowed-unsafe-display-via-mode ()
  "Enabling `visual-wrap-prefix-mode' in a narrowed display span does not hang."
  (with-temp-buffer
    (insert (propertize "actual text" 'display "replacement"))
    (narrow-to-region 2 4)
    (visual-wrap-prefix-mode 1)
    (unwind-protect
        (progn
          (jit-lock-fontify-now (point-min) (point-max))
          (should-not (get-text-property (point-min) 'wrap-prefix)))
      (visual-wrap-prefix-mode -1))))

(ert-deftest visual-wrap-narrowed-safe-line-before-unsafe-eob ()
  "Apply `wrap-prefix' to safe lines before an unsafe display span at narrowed EOB."
  (with-temp-buffer
    (insert "* hello\n")
    (insert (propertize "* world\n* more" 'display "replacement"))
    (narrow-to-region (point-min) 13)
    (visual-wrap-prefix-function (point-min) (point-max))
    (should (equal (get-text-property 1 'wrap-prefix)
                   `(space :align-to (+ (,(string-pixel-width "* " (current-buffer)))
                                        (0 . width)))))
    (should-not (get-text-property 9 'wrap-prefix))))

(ert-deftest visual-wrap-narrowed-unsafe-overlay-eob ()
  "Stop scanning when an unsafe overlay display property extends past narrowed EOB."
  (with-temp-buffer
    (insert "actual text")
    (let ((ov (make-overlay (point-min) (point-max))))
      (overlay-put ov 'display "replacement"))
    (narrow-to-region 2 4)
    (should (equal (visual-wrap-prefix-function (point-min) (point-max))
                   '(jit-lock-bounds 2 . 4)))
    (should-not (get-text-property (point-min) 'wrap-prefix))))

(ert-deftest visual-wrap-shares-the-prefix-of-lines-as-wide ()
  "Redisplay reads one prefix a frame, not one a line."
  (with-temp-buffer
    (insert "- one\n- two\n")
    (visual-wrap-prefix-mode 1)
    (jit-lock-fontify-now (point-min) (point-max))
    (should (consp (get-text-property 1 'wrap-prefix)))
    (should (eq (get-text-property 1 'wrap-prefix) (get-text-property 7 'wrap-prefix)))))

(ert-deftest visual-wrap-leaves-lines-with-a-prefix-of-their-own ()
  "A prefix someone else gave a line stays theirs, shown or copied, with a
`line-prefix' or without.  Ours never leave with copied text."
  (with-temp-buffer
    (insert "- ours\n" (propertize "- theirs\n" 'wrap-prefix "    ")
            (propertize "- card\n" 'line-prefix "  "))
    (visual-wrap-prefix-mode 1)
    (jit-lock-fontify-now (point-min) (point-max))
    (should (get-text-property 1 'wrap-prefix))
    (should (equal (get-text-property 8 'wrap-prefix) "    "))
    (should-not (get-text-property 17 'wrap-prefix))
    (let ((copied (filter-buffer-substring (point-min) (point-max))))
      (should-not (get-text-property 0 'wrap-prefix copied))
      (should (equal (get-text-property 7 'wrap-prefix copied) "    ")))
    ;; One given to a line of ours takes its place.
    (put-text-property 1 7 'wrap-prefix "> ")
    (visual-wrap-prefix-function 1 7)
    (should (equal (get-text-property 1 'wrap-prefix) "> "))
    (put-text-property 1 7 'wrap-prefix nil)
    (visual-wrap-prefix-function 1 7)
    (visual-wrap-prefix-mode -1)
    (should-not (get-text-property 1 'wrap-prefix))
    (should (equal (get-text-property 8 'wrap-prefix) "    "))
    (should-not (get-text-property 0 'wrap-prefix (filter-buffer-substring 1 7)))))

(provide 'visual-wrap-tests)
;;; visual-wrap-tests.el ends here
