;;; winner-tests.el --- Undoing a window change  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'winner)

;; Defect: two windows on one buffer that changed places look like no change, so an undo skips it
;; and removes the split before it.
(ert-deftest winner-undo-turns-back-two-windows-on-one-buffer ()
  (save-window-excursion
    (delete-other-windows)
    (let ((mode winner-mode) (winner-ring-alist nil) (winner-currents nil) (winner-modified-list nil)
          (winner-last-command nil) (winner-last-frames nil))
      (unwind-protect
          (cl-flet ((command (name)
                      (let ((this-command name))
                        (call-interactively name)
                        (romacs--run-window-change-functions)
                        (run-hooks 'post-command-hook)
                        (setq last-command name))))
            (romacs--run-window-change-functions)
            (winner-mode 1)
            (command 'split-window-below)
            (let ((before (window-list nil 'never (frame-first-window))))
              (command 'rotate-windows)
              (should (equal (window-list nil 'never (frame-first-window)) (reverse before)))
              (command 'winner-undo)
              (should (equal (window-list nil 'never (frame-first-window)) before))
              (command 'winner-undo)
              (should (one-window-p t))
              (command 'winner-redo)
              (should (equal (window-list nil 'never (frame-first-window)) (reverse before)))))
        (unless mode (winner-mode -1))))))

(provide 'winner-tests)
;;; winner-tests.el ends here
