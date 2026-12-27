;;; shr-table-tests.el --- Reusing parsed HTML tables  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'shr)

(ert-deftest shr-table-rerender-edited-document ()
  (let* ((shr-use-fonts nil)
         (shr-inhibit-images t)
         (shr-width 78)
         (cell (list 'td nil "Αθήνα"))
         (dom `(table nil (tr nil (td nil (table nil (tr nil ,cell))
                                      (img ((src . "cid:test") (alt . "εικόνα")))))))
         (original (copy-tree dom)))
    (with-temp-buffer
      (shr-insert-document dom)
      (should (search-backward "εικόνα" nil t))
      (should (search-backward "Αθήνα" nil t)))
    (should (equal dom original))
    (setcar (cddr cell) "Σπάρτη")
    (with-temp-buffer
      (shr-insert-document dom)
      (should (search-backward "Σπάρτη" nil t)))))

(provide 'shr-table-tests)
;;; shr-table-tests.el ends here
