;;; ucs-normalize.el --- Unicode normalization NFC/NFD/NFKD/NFKC  -*- lexical-binding: t; -*-

;; Copyright (C) 2009-2026 Free Software Foundation, Inc.

;; Author: Taichi Kawabata <kawabata.taichi@gmail.com>
;; Keywords: unicode, normalization

;; This file is part of Romacs.

;; Romacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; Romacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with Romacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; This program has passed the NormalizationTest-5.2.0.txt.
;;
;; References:
;; https://www.unicode.org/reports/tr15/
;; https://www.unicode.org/review/pr-29.html
;;
;; HFS-Normalization:
;; Reference:
;; https://developer.apple.com/library/archive/technotes/tn/tn1150.html
;;
;; HFS Normalization excludes following area for decomposition.
;;
;;  U+02000 .. U+02FFF :: Punctuation, symbols, dingbats, arrows, etc.
;;                        (Characters in this region will be composed.)
;;  U+0F900 .. U+0FAFF :: CJK compatibility Ideographs.
;;  U+2F800 .. U+2FFFF :: CJK compatibility Ideographs.
;;
;; HFS-Normalization is useful for normalizing text involving CJK Ideographs.
;;

;; Plain strings use ICU. Region edits, HFS, text properties and characters
;; newer than ICU's normalization data use the compiled Lisp tables.

;;; Code:

(defconst ucs-normalize-version "1.2")
(declare-function romacs--normalize-string "normalize.rs" (str form))

(autoload 'ucs-normalize-NFD-region "romacs-ucs-normalize-tables" nil t)
(autoload 'ucs-normalize-NFC-region "romacs-ucs-normalize-tables" nil t)
(autoload 'ucs-normalize-NFKD-region "romacs-ucs-normalize-tables" nil t)
(autoload 'ucs-normalize-NFKC-region "romacs-ucs-normalize-tables" nil t)
(autoload 'ucs-normalize-HFS-NFD-region "romacs-ucs-normalize-tables" nil t)
(autoload 'ucs-normalize-HFS-NFC-region "romacs-ucs-normalize-tables" nil t)

(dolist (helper '(ucs-normalize-hfs-nfd-comp-p ucs-normalize-ccc
                  ucs-normalize-make-hash-table-from-alist
                  ucs-normalize-primary-composite
                  ucs-normalize-make-translation-table-from-alist
                  ucs-normalize-sort ucs-normalize-compose-chars
                  ucs-normalize-block-compose-chars ucs-normalize-block
                  ucs-normalize-region))
  (autoload helper "romacs-ucs-normalize-tables"))

(defun ucs-normalize--load-table (name)
  "Load the compiled translation tables and return the one named NAME."
  (require 'romacs-ucs-normalize-tables)
  (get name 'translation-table))

(dolist (name '(ucs-normalize-nfd-table ucs-normalize-nfkd-table
                ucs-normalize-hfs-nfd-table))
  (unless (get name 'translation-table)
    (define-translation-table name #'ucs-normalize--load-table)))

(defmacro ucs-normalize-string (ucs-normalize-region)
  "Normalize string STR using the function UCS-NORMALIZE-REGION."
  `(with-temp-buffer
     (insert str)
     (,ucs-normalize-region (point-min) (point-max))
     (buffer-string)))

(defun ucs-normalize-NFD-string (str)
  "Decompose the string STR according to the Unicode NFD.
This returns a new string that is the canonical decomposition of STR,
a.k.a. the \"Unicode Normalization Form D\" of STR.  For instance:

  (ucs-normalize-NFD-string \"Å\") => \"Å\""
  (or (romacs--normalize-string str 'NFD)
      (ucs-normalize-string ucs-normalize-NFD-region)))

;;;###autoload
(defun string-glyph-compose (string)
  "Compose STRING according to the Unicode NFC.
This returns a new string obtained by canonical decomposition
of STRING (see `ucs-normalize-NFC-string') followed by canonical
composition, a.k.a. the \"Unicode Normalization Form C\" of STRING.
For instance:

  (string-glyph-compose \"Å\") => \"Å\""
  (ucs-normalize-NFC-string string))

;;;###autoload
(defun string-glyph-decompose (string)
  "Decompose STRING according to the Unicode NFD.
This returns a new string that is the canonical decomposition of STRING,
a.k.a. the \"Unicode Normalization Form D\" of STRING.  For instance:

  (ucs-normalize-NFD-string \"Å\") => \"Å\""
  (ucs-normalize-NFD-string string))

(defun ucs-normalize-NFC-string (str)
  "Compose STR according to the Unicode NFC.
This returns a new string obtained by canonical decomposition
of STR (see `ucs-normalize-NFC-string') followed by canonical
composition, a.k.a. the \"Unicode Normalization Form C\" of STR.
For instance:

  (string-glyph-compose \"Å\") => \"Å\""
  (or (romacs--normalize-string str 'NFC)
      (ucs-normalize-string ucs-normalize-NFC-region)))

(defun ucs-normalize-NFKD-string (str)
  "Decompose the string STR according to the Unicode NFKD.
This returns a new string obtained by compatibility decomposition
of STR.  This is much like the NFD (canonical decomposition) form,
see `ucs-normalize-NFD-string', but mainly differs for precomposed
characters.  For instance:

  (ucs-normalize-NFD-string \"ﬁ\") => \"ﬁ\"
  (ucs-normalize-NFKD-string \"ﬁ\") = \"fi\""
  (or (romacs--normalize-string str 'NFKD)
      (ucs-normalize-string ucs-normalize-NFKD-region)))

(defun ucs-normalize-NFKC-string (str)
  "Compose STR according to the Unicode NFC.
This returns a new string obtained by compatibility decomposition
of STR (see `ucs-normalize-NFKD-string') followed by canonical
composition, a.k.a. the \"Unicode Normalization Form KC\" of STR.
This is much like the NFC (canonical composition) form, but mainly
differs for precomposed characters.  For instance:

  (ucs-normalize-NFC-string \"ﬁ\") => \"ﬁ\"
  (ucs-normalize-NFKC-string \"ﬁ\") = \"fi\""
  (or (romacs--normalize-string str 'NFKC)
      (ucs-normalize-string ucs-normalize-NFKC-region)))

(defun ucs-normalize-HFS-NFD-string (str)
  "Normalize the string STR by the Unicode NFD and Mac OS's HFS Plus."
  (ucs-normalize-string ucs-normalize-HFS-NFD-region))

(defun ucs-normalize-HFS-NFC-string (str)
  "Normalize the string STR by the Unicode NFC and Mac OS's HFS Plus."
  (ucs-normalize-string ucs-normalize-HFS-NFC-region))

;; Post-read-conversion function for `utf-8-hfs'.
(defun ucs-normalize-hfs-nfd-post-read-conversion (len)
  (save-excursion
    (save-restriction
      (save-match-data
        (narrow-to-region (point) (+ (point) len))
        (ucs-normalize-HFS-NFC-region (point-min) (point-max))
        (- (point-max) (point-min))))))

;; Pre-write conversion for `utf-8-hfs'.
;; _from and _to are legacy arguments (see `define-coding-system').
(defun ucs-normalize-hfs-nfd-pre-write-conversion (_from _to)
  (save-match-data
    (ucs-normalize-HFS-NFD-region (point-min) (point-max))))

;;; coding-system definition
(define-coding-system 'utf-8-hfs
  "UTF-8 based coding system for macOS HFS file names.
The singleton characters in HFS normalization exclusion will not
be decomposed."
  :coding-type 'utf-8
  :mnemonic ?U
  :charset-list '(unicode)
  :post-read-conversion 'ucs-normalize-hfs-nfd-post-read-conversion
  :pre-write-conversion 'ucs-normalize-hfs-nfd-pre-write-conversion
  )

;; This is tested in dired.c:file_name_completion in order to reject
;; false positives due to comparison of encoded file names.
(coding-system-put 'utf-8-hfs 'decomposed-characters 't)

(provide 'ucs-normalize)

;; Local Variables:
;; coding: utf-8
;; End:

;;; ucs-normalize.el ends here
