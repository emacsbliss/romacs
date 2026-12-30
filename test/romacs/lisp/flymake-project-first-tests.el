;;; flymake-project-first-tests.el --- Open project problems first  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'flymake)

;; A separate suite starts fresh.  Opening buffer diagnostics can set
;; the shared map's parent and mask a missing one in the project list.
(ert-deftest flymake-project-first-has-list-keys ()
  (with-temp-buffer
    (flymake-project-diagnostics-mode)
    (should (eq (key-binding "q") #'quit-window))
    (should (eq (key-binding "g") #'revert-buffer))))

;;; flymake-project-first-tests.el ends here
