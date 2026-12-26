;;; romacs-mail-find-tests.el --- Mail query completion tests -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-mail-find)
(require 'romacs-complete)

(ert-deftest romacs-mail-find-completes-address-group-members ()
  "An address replaces just the member at point, keeping the group and its key."
  (pcase-dolist (`(,query ,request ,expected)
                 '(("from:(an|n or bob) tag:x" ("from" "an") "from:(ax@example.org or bob) tag:x")
                   ("to:(dev OR (an|n and kim))" ("to" "an") "to:(dev OR (<ax@lab> and kim))")
                   ("from:(ann or |bob)" ("from" "") "from:(ann or ax@example.org bob)")
                   ("to:(dev OR |)" ("to" "") "to:(dev OR <ax@lab>)")
                   ("-From:((bob) and not \"Ann (Ex|ample)\")" ("from" "Ann (Ex") "-From:((bob) and not \"ax@example.org\")")
                   ("from:(ann or| bob)" nil nil)
                   ("to:(ann) fr|" nil "to:(ann) from:")))
    (with-temp-buffer
      (let* ((at (string-search "|" query)) (before (substring query 0 at)) (after (substring query (1+ at)))
             (table (romacs-mail-find--table)) (asked nil)
             (completion-styles '(romacs-mail-find--style)))
        (cl-letf (((symbol-function 'romacs-mail-request)
                   (lambda (_ params answer)
                     (setq asked (list (gethash "field" params) (gethash "text" params)))
                     (let* ((address (if (equal (car asked) "to") "ax@lab" "ax@example.org"))
                            (person (romacs-agent-rpc-object "name" "Ann (Example)" "address" address)))
                       (funcall answer (romacs-agent-rpc-object "addresses" (vector person)) nil)))))
          (all-completions before table)
          (let* ((all (completion-all-completions (concat before after) table nil at))
                 (end (cdr (completion-boundaries before table nil after)))
                 (result (and all (concat (substring before 0 (cdr all)) (car all) (substring after end)))))
            (should (equal (list query asked result) (list query request expected)))
            (when request
              (let* ((meta (completion-metadata before table nil))
                     (rows (funcall (completion-metadata-get meta 'affixation-function) (list (car all)))))
                (should (string-prefix-p "Ann (Example)" (cadar rows)))))))))))

(ert-deftest romacs-mail-find-keeps-group-member-separators ()
  "Inserting a grouped address must not join it to the next name or operator."
  (pcase-dolist (`(,query ,key ,typed ,address ,expected)
                 '(("from:(\"An|n\"or bob)" "from" "An" "ax@example.test" "from:(\"ax@example.test\"or bob)")
                   ("to:(dev or\"An|n\")" "to" "An" "ax@lab" "to:(dev or\"<ax@lab>\")")
                   ("to:(dev or\"An|n\")" "to" "An" "\"a x\"@lab" "to:(dev or\"<\\\"a x\\\"@lab>\")")
                   ("from:(\"An|n\"\"bob\")" "from" "An" "ax@example.test" "from:(\"ax@example.test\" \"bob\")")
                   ("from:(ann or |bob)" "from" "" "ax@example.test" "from:(ann or ax@example.test bob)")))
    (with-temp-buffer
      (let ((minibuffer-completion-table (romacs-mail-find--table))
            (minibuffer-completion-predicate nil)
            (completion-styles '(romacs-mail-find--style)))
        (setq romacs-mail-find--people (make-hash-table :test #'equal))
        (puthash (cons key typed) (vector (romacs-agent-rpc-object "name" "Ann" "address" address))
                 romacs-mail-find--people)
        (insert query)
        (search-backward "|")
        (delete-char 1)
        (romacs-complete--update)
        (romacs-complete-insert)
        (should (equal (buffer-string) expected))))))

(provide 'romacs-mail-find-tests)
;;; romacs-mail-find-tests.el ends here
