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

(ert-deftest kmacro-menu-marks-an-unchanged-table-without-asking ()
  "The newest macro is made anew from its variables each time it is asked for."
  (let ((last-kbd-macro [?b]) (kmacro-ring (list (kmacro [?a])))
        (kmacro-counter 0) (kmacro-counter-format-start "%d"))
    (with-temp-buffer
      (kmacro-menu-mode)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (ert-fail prompt))))
        (dotimes (_ 2) (kmacro-menu-mark)))
      (should (equal (buffer-substring-no-properties (point-min) (1+ (point-min))) "*"))
      ;; One changed since is asked about.
      (setq last-kbd-macro [?c])
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (throw 'asked t))))
        (should (catch 'asked (kmacro-menu-mark) nil))))))

(ert-deftest kmacro-finish-with-universal-argument ()
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (let ((unread-command-events (list 'f3 ?a 21 'f4))
            ;; An unread exit key would take precedence over macro playback.
            (kbd-macro-termination-hook (list #'exit-recursive-edit))
            (last-kbd-macro nil) (kmacro-ring nil)
            (kmacro-counter 0) (kmacro-counter-format-start "%d")
            (kmacro-counter-format "%d")
            (command-error-function
             (lambda (data &rest _) (ert-fail data))))
        (recursive-edit)
        (should (equal (buffer-string) "aaaa"))))))

;;; kmacro-command-tests.el ends here
