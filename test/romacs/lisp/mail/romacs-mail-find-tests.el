;;; romacs-mail-find-tests.el --- Mail query completion tests -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-mail-find)

(ert-deftest romacs-mail-find-completes-address-group-members ()
  "An address replaces just the member at point, keeping the group and its key."
  (pcase-dolist (`(,query ,text ,expected)
                 '(("from:(an|n or bob) tag:x" "an" "from:(ax@example.org or bob) tag:x")
                   ("to:(dev OR (an|n and kim))" "an" "to:(dev OR (ax@example.org and kim))")
                   ("to:(dev OR |)" "" "to:(dev OR ax@example.org)")
                   ("-From:((bob) and not \"Ann (Ex|ample)\")" "Ann (Ex" "-From:((bob) and not ax@example.org)")
                   ("from:(ann or| bob)" nil nil)
                   ("to:(ann) fr|" nil "to:(ann) from:")))
    (with-temp-buffer
      (let* ((at (string-search "|" query)) (before (substring query 0 at)) (after (substring query (1+ at)))
             (table (romacs-mail-find--table)) (asked nil)
             (person (romacs-agent-rpc-object "name" "Ann (Example)" "address" "ax@example.org"))
             (completion-styles '(romacs-mail-find--style)))
        (cl-letf (((symbol-function 'romacs-mail-request)
                   (lambda (_ params answer)
                     (setq asked (gethash "text" params))
                     (funcall answer (romacs-agent-rpc-object "addresses" (vector person)) nil))))
          (all-completions before table)
          (let* ((all (completion-all-completions (concat before after) table nil at))
                 (end (cdr (completion-boundaries before table nil after)))
                 (result (and all (concat (substring before 0 (cdr all)) (car all) (substring after end)))))
            (should (equal (list query asked result) (list query text expected)))
            (when text
              (let* ((meta (completion-metadata before table nil))
                     (rows (funcall (completion-metadata-get meta 'affixation-function) (list (car all)))))
                (should (string-prefix-p "Ann (Example)" (cadar rows)))))))))))

(provide 'romacs-mail-find-tests)
;;; romacs-mail-find-tests.el ends here
