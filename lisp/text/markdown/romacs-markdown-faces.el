;;; romacs-markdown-faces.el --- Markdown heading defaults  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Follow Outline unless the theme gives headings their own scale.

;;; Code:

(require 'romacs-document-faces)

(defface romacs-markdown-heading '((t :inherit bold))
  "Every heading; each level's face inherits it.")
(defface romacs-markdown-heading-1
  '((t :inherit (romacs-markdown-heading romacs-document-title-size outline-1)))
  "A level 1 heading.")
(defface romacs-markdown-heading-2
  '((t :inherit (romacs-markdown-heading romacs-document-entry-size outline-2)))
  "A level 2 heading.")
(defface romacs-markdown-heading-3
  '((t :inherit (romacs-markdown-heading romacs-document-subheading-size outline-3)))
  "A level 3 heading.")
(defface romacs-markdown-heading-4 '((t :inherit (romacs-markdown-heading outline-4)))
  "A level 4 heading.")
(defface romacs-markdown-heading-5 '((t :inherit (romacs-markdown-heading outline-5)))
  "A level 5 heading.")
(defface romacs-markdown-heading-6 '((t :inherit (romacs-markdown-heading outline-6)))
  "A level 6 heading.")

(provide 'romacs-markdown-faces)
;;; romacs-markdown-faces.el ends here
