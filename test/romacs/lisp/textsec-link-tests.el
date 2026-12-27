;;; textsec-link-tests.el --- First link checks  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Run this file in a fresh host so earlier lookups cannot warm the tables.

;;; Code:

(require 'ert)
(require 'textsec-check)

(ert-deftest textsec-first-link-checks ()
  "Only the Cyrillic lookalike needs normalization in this pair of links."
  (should-not (textsec-suspicious-p "https://example.test/" 'url))
  (should-not (featurep 'ucs-normalize))
  (should-not (featurep 'uni-confusable))
  (should (textsec-suspicious-p "https://ѕсоре.test/" 'url)))

;;; textsec-link-tests.el ends here
