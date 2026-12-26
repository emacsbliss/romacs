;;; romacs-mail-search-state-tests.el --- What a mail search is asked, and shows -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'romacs-mail-search-state)

(defun romacs-mail-search-state-tests--after (steps)
  "The state after STEPS, from that of a preview: each (EVENT . ARGUMENTS), or a
query typed.  `next' asks again as the list does, its slot the daemon's."
  (let ((state (romacs-mail-search-state-new)))
    (dolist (step steps state)
      (setq state
            (pcase step
              ((pred stringp) (romacs-mail-search-state-asking state (list step nil t) t))
              ('next (romacs-mail-search-state-asking state (romacs-mail-search-state-next state) t))
              (`(ask ,query ,filter) (romacs-mail-search-state-asking state (list query filter nil) t))
              (`(,event . ,arguments)
               (apply (intern (format "romacs-mail-search-state-%s" event)) state arguments)))))))

;; Red when a count, rows or an error stand by a query they are not the answer
;; to, or a list ends up asking for one that nobody wants.
(ert-deftest romacs-mail-search-state-follows-what-is-asked-and-answered ()
  "After STEPS, what is SAID of the query typed, the query whose rows show, the
one asked next, and whether `*' or RET may take those rows for the wanted ones."
  (pcase-dolist
      (`(,steps ,said ,shown ,next ,settled)
       '((("a") "..." nil nil nil)
         (("a" (answered 1 nil)) "1 thread" "a" nil t)
         ;; Some, not how many: `tag:' and `*' are answered so.
         (("*" (answered nil nil)) "" "*" nil t)
         (("a" (answered 1 nil) "ab") "..." "a" nil nil)
         (("a" (answered 1 nil) "ab" (answered 2 nil)) "2 threads" "ab" nil t)
         ;; Cleared while asked, or typed back: the rows may be replaced by now.
         (("a" (answered 1 nil) "ab" (dropped)) "" "a" nil nil)
         (("a" (answered 1 nil) "ab" (dropped) "a" (answered 1 nil)) "1 thread" "a" nil t)
         ;; Refused while typed: neither the rows nor the count are its own.
         (("a" (answered 1 nil) "a (" (failed "no")) "no" "a" nil nil)
         (("a" (answered 1 nil) "a (" (failed "no") (changed)) "no" "a" nil nil)
         (("a" (answered 1 nil) "a (" (changed) (failed "no")) "no" "a" nil nil)
         (("a" (answered 1 nil) "a (" (failed "no") "a" (answered 1 nil)) "1 thread" "a" nil t)
         ;; Changed mail asks the wanted query again, as it was asked, once.
         (("a" (answered 1 nil) (changed)) "1 thread" "a" ("a" nil t) nil)
         (("a" (changed) (answered 1 nil)) "1 thread" "a" ("a" nil t) nil)
         (("a" (changed) (answered 1 nil) next (answered 2 nil)) "2 threads" "a" nil t)
         ;; The daemon left: the query typed last waits for the next one.
         (("a" (answered 1 nil) "ab" (disconnected "gone")) "gone" "a" nil nil)
         ;; A list's own: a filter refused goes back to what shows, asked again
         ;; where that may be gone, and a refresh that fails changes nothing.
         (((of "a") (ask "a" nil) (answered 3 nil) (ask "a b" "b") (failed "no")) "3 threads" "a" ("a" nil nil) nil)
         (((of "a") (ask "a" nil) (failed "no")) "no" nil nil nil)
         (((of "a") (ask "a b" "b") (failed "no")) "..." nil ("a" nil nil) nil)
         (((of "a") (ask "a b" "b") (failed "no") next (failed "no")) "no" nil nil nil)
         (((of "a") (ask "a b" "b") (failed "no" t)) "no" nil nil nil)
         (((of "a") (ask "a" nil) (answered 3 nil) (ask "a" nil) (failed "no")) "3 threads" "a" nil nil)
         (((of "a") (ask "a" nil) (answered 3 nil) (ask "a b" "b") (disconnected "gone")) "..." "a" nil nil)))
    (let ((state (romacs-mail-search-state-tests--after steps)))
      (should (equal (list steps (romacs-mail-search-state-says state) (car (romacs-mail-search-state-shown state))
                           (romacs-mail-search-state-next state) (and (romacs-mail-search-state-settled-p state) t))
                     (list steps said shown next settled)))))
  ;; What waits for a daemon is what was typed last, as it was asked.
  (should (equal (romacs-mail-search-state-wanted
                  (romacs-mail-search-state-tests--after '("a" (answered 1 nil) "ab" (disconnected "gone"))))
                 '("ab" nil t))))

(ert-deftest romacs-mail-search-state-adopts-only-the-rows-of-the-query-taken ()
  (pcase-dolist (`(,steps ,query ,adopted)
                 '((("a" (answered 1 nil)) "a" t)
                   (("a") "a" nil)
                   (("a" (answered 1 nil)) "ab" nil)
                   (("a" (answered 1 nil) "ab") "a" nil)
                   (("a" (answered 1 nil) "ab" (dropped)) "a" nil)
                   (("a" (answered 1 nil) (changed)) "a" nil)
                   (("a" (answered 1 nil) "a (" (failed "no")) "a (" nil)))
    (let ((state (romacs-mail-search-state-adopted (romacs-mail-search-state-tests--after steps) query)))
      (should (equal (list steps (and state (list (romacs-mail-search-state-base state) (romacs-mail-search-state-shown state))))
                     (list steps (and adopted (list query (list query nil nil)))))))))

(provide 'romacs-mail-search-state-tests)
;;; romacs-mail-search-state-tests.el ends here
