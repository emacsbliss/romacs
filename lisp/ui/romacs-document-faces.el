;;; romacs-document-faces.el --- Heading faces for Org and Markdown  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A theme row replaces a face's whole spec.  Our rows inherit the
;; sizes and colours separately, without taking a scale from Outline.

;;; Code:

(defface romacs-document-title-size '((t :height 1.6))
  "Default size of a document title." :group 'faces)

(defface romacs-document-entry-size '((t :height 1.2))
  "Default size of a top-level entry." :group 'faces)

(defface romacs-document-subheading-size '((t :height 1.1))
  "Default size of a second-level entry." :group 'faces)

(defface romacs-document-title '((t))
  "Title ink for a document." :group 'faces)

(defface romacs-document-accent '((t))
  "The accent for top-level entries." :group 'faces)

(defface romacs-document-text '((t))
  "Text of a subheading." :group 'faces)

(provide 'romacs-document-faces)
;;; romacs-document-faces.el ends here
