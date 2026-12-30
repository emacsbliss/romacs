;;; completion-native-tests.el --- Native completion contracts -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-fzf)

(ert-deftest completion-prefix-and-exact-results ()
  (should (equal (try-completion "al" '("alpha" "alpine" "beta")) "alp"))
  (should (eq (try-completion "alpha" '("alpha" "beta")) t))
  (should (equal (all-completions "al" '("alpha" "alpine" "beta"))
                 '("alpha" "alpine"))))

(ert-deftest completion-predicates-survive-collection ()
  (let ((calls nil))
    (should
     (equal (all-completions "a" '("ab" "ac")
                             (lambda (entry)
                               (garbage-collect)
                               (setq calls (cons entry calls))
                               t))
            '("ab" "ac")))
    (should (equal calls '("ac" "ab")))))

(ert-deftest completion-fzf-filters-computed-names-on-either-listing ()
  (let ((completion-styles '(fzf)) (completion-ignore-case t))
    (dolist (query '("!foo" "FOO"))
      (dolist (needs-input '(nil t))
        (let* (calls
               (table (completion-table-dynamic
                       (lambda (input)
                         (push input calls)
                         (unless (and needs-input (equal input ""))
                           '("!foo" "foo"))))))
          (should-not (completion-all-completions query table nil (length query)))
          (should (equal (reverse calls) (if needs-input (list "" query) '("")))))))))

;;; completion-native-tests.el ends here
