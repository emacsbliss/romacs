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

(ert-deftest library-results-long-match-near-start-and-nfd-title-highlight ()
  "A long match near a truncated title's start and NFD titles highlight cleanly."
  (let* ((title "The Architecture of Open Source Applications Volume Two")
         (phrase (plist-get (library-ui-results--layout '("architecture of open source applications") 80) :words))
         (shown (library-ui-results--title title 35 phrase)))
    (should (<= (string-width shown) 35))
    (should (eq (get-text-property 4 'face shown) 'library-ui-match)))
  (let* ((narrow-re (plist-get (library-ui-results--layout '("klmnop") 40) :words))
         (narrow (library-ui-results--title "abcdefghij klmnopqrstuvwxyz" 14 narrow-re)))
    (should (<= (string-width narrow) 14)))
  (let* ((nfd (concat "Cafe" (string ?\u0301) ": A Guide"))
         (re (plist-get (library-ui-results--layout '("cafe" "guide") 80) :words))
         (shown (library-ui-results--title nfd 40 re)))
    (should (eq (get-text-property 0 'face shown) 'library-ui-match))
    (should (eq (get-text-property 4 'face shown) 'library-ui-match))
    (should (eq (get-text-property 9 'face shown) 'library-ui-match))))

(provide 'library-results-tests)
;;; library-results-tests.el ends here
