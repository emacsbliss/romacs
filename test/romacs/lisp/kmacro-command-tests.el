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

(ert-deftest kmacro-menu-transpose-keeps-only-macro ()
  (let ((last-kbd-macro [?a]) (kmacro-ring nil)
        (kmacro-counter 0) (kmacro-counter-format-start "%d"))
    (with-temp-buffer
      (kmacro-menu-mode)
      (tabulated-list-revert)
      (goto-char (point-min))
      (should (tabulated-list-get-id))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
        (condition-case nil (kmacro-menu-transpose) (user-error nil)))
      (should (equal last-kbd-macro [?a])))))

;;; kmacro-command-tests.el ends here
