;;; library-results-tests.el --- Highlighting and truncating Library results  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'library-query)
(require 'library-ui-results)

(ert-deftest library-results-combining-mark-word-is-unknown-and-does-not-hang ()
  "A standalone combining mark folds to nothing and must not enter `:words'."
  (let* ((query (library-query-parse "book \u0301"))
         (words (plist-get query :words)))
    (should (equal words '("book")))
    (should (equal (plist-get query :unknown) '((5 . 6))))
    (let* ((layout (library-ui-results--layout words 80))
           (shown (library-ui-results--title "Book Title" 30 (plist-get layout :words))))
      (should (eq (get-text-property 0 'face shown) 'library-ui-match))
      (should (equal (library-ui-results--matches "Book Title" "") "Book Title")))))

(provide 'library-results-tests)
;;; library-results-tests.el ends here
