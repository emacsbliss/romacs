;;; gnosis-test-journal-capture.el --- Capture from other windows  -*- lexical-binding: t; -*-
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Exercise journal capture and draft recovery from a split workspace.

;;; Code:

(require 'gnosis-test-journal-templates)

(ert-deftest gnosis-test-journal-capture-keeps-the-split ()
  "A thought on an untemplated day leaves both panes and their buffers alone."
  (gnosis-test-journal-templates--with-layouts
    (delete-other-windows)
    (split-window-right)
    (let ((windows (window-list))
          (buffers (mapcar #'window-buffer (window-list)))
          notices)
      (cl-letf (((symbol-function 'romacs-input-read-string)
                 (lambda (&rest _) "Mason bees"))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) notices))))
        (call-interactively #'gnosis-journal-capture))
      (should (equal windows (window-list)))
      (should (equal buffers (mapcar #'window-buffer windows)))
      (should-not (member "No thoughts journal role; using the date body" notices))
      (let ((entry (gnosis-journal--unique-entry (format-time-string "%Y-%m-%d"))))
        (with-current-buffer (find-buffer-visiting (nth 2 entry))
          (should (string-match-p "Mason bees" (buffer-string)))
          (goto-char (point-min))
          (search-forward "Mason")
          (let ((start (point)))
            (gnosis-journal-capture "Second sighting")
            (should (= (point) start))
            (should (string-match-p "Second sighting" (buffer-string)))))))))

(provide 'gnosis-test-journal-capture)
;;; gnosis-test-journal-capture.el ends here
