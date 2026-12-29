;;; org-inlinetask-tests.el --- Org with inline tasks loaded  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Its own file: the library changes what a heading is for the whole session.

;;; Code:

(require 'ert)
(require 'org)
(require 'org-inlinetask)

(ert-deftest org-inlinetask-read-only-tab-above-the-first-heading ()
  "TAB goes past an inline task to the first heading, and in one to its top."
  (with-temp-buffer
    (org-mode)
    (let ((stars (make-string org-inlinetask-min-level ?*)))
      (insert "Intro\n" stars " Task\nBody\n" stars " END\n* One\n"))
    (setq buffer-read-only t)
    (goto-char (point-min))
    (org-cycle)
    (should (looking-at-p "\\* One"))
    (goto-char (point-min))
    (search-forward "Body")
    (org-cycle)
    (should (looking-at-p "\\*+ Task"))))

;;; org-inlinetask-tests.el ends here
