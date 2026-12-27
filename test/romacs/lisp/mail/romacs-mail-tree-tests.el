;;; romacs-mail-tree-tests.el --- Thread rows as snippets arrive -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-mail-tests))

(ert-deftest romacs-mail-tree-late-snippets-refilter-only-local-matches ()
  "An earlier row starts matching locally.  The daemon then finds only the second."
  (let ((romacs-mail--conn nil)
        (rows (vector (romacs-mail-tests--tree-row 1 nil 0 "Ann <a@x>" nil "" "Topic" t)
                      (romacs-mail-tests--tree-row 2 nil 0 "Bo <b@x>" nil "" "Topic" t))))
    (with-temp-buffer
      (romacs-mail-tree-mode)
      (save-window-excursion
        (set-window-buffer nil (current-buffer))
        (romacs-mail-tree--take-reply (romacs-agent-rpc-object "thread" 7 "rows" rows) t nil)
        (cl-flet ((shown () (mapcar #'romacs-mail-name romacs-mail-tree--visible))
                  (snippets (first second)
                    (romacs-mail-tree--on-snippets
                     (romacs-agent-rpc-object "thread" 7 "snippets"
                                              (romacs-agent-rpc-object "m1@example.org" first "m2@example.org" second)))
                    (romacs-list-rows--freshen t)))
          (snippets "other" "needle")
          (romacs-mail-tree-filter "needle")
          (should (equal (shown) '("m2@example.org")))
          (should (equal (romacs-mail-tree--id-at-point) "m2@example.org"))
          (snippets "needle here" "needle")
          (should (equal (shown) '("m1@example.org" "m2@example.org")))
          (should (equal (romacs-mail-tree--id-at-point) "m2@example.org"))
          (let ((hit (romacs-agent-rpc-object "snippet" "indexed needle" "spans" [[8 14]])))
            (romacs-mail-tree--narrow "needle" nil (romacs-agent-rpc-object "m2@example.org" hit)))
          (romacs-mail-tree--refilter)
          (let ((source romacs-mail-tree--source))
            (snippets "another needle" "other text")
            (should (eq source romacs-mail-tree--source)))
          (should (equal (shown) '("m2@example.org")))
          (should (string-search "indexed needle" (buffer-string)))
          (should (equal (romacs-mail-tree--id-at-point) "m2@example.org")))))))

(provide 'romacs-mail-tree-tests)
;;; romacs-mail-tree-tests.el ends here
