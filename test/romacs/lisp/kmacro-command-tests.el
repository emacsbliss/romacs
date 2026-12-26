;;; kmacro-command-tests.el --- Recording and editing keyboard macros  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'kmacro)

(ert-deftest kmacro-cycle-preserves-full-ring ()
  (let ((last-kbd-macro [?c]) (kmacro-ring-max 2)
        (kmacro-ring (list (kmacro [?b]) (kmacro [?a])))
        (kmacro-repeat-no-prefix nil)
        (kmacro-counter 0) (kmacro-counter-format-start "%d"))
    (kmacro-cycle-ring-next)
    (should (equal (cons last-kbd-macro (mapcar #'kmacro--keys kmacro-ring))
                   '([?a] [?c] [?b])))))

;;; kmacro-command-tests.el ends here
