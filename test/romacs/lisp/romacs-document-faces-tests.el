;;; romacs-document-faces-tests.el --- Heading scale and colours  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'org-faces)
(require 'romacs-markdown)
(require 'romacs-theme)
(require 'romacs-ui-faces)

(ert-deftest romacs-document-headings-use-one-scale ()
  "The stock theme must neither flatten the title nor multiply two scales."
  (dolist (pair '((org-document-title romacs-markdown-heading-1 1.6)
                  (org-level-1 romacs-markdown-heading-2 1.2)
                  (org-level-2 romacs-markdown-heading-3 1.1)
                  (org-level-3 romacs-markdown-heading-4 unspecified)))
    (dolist (face (list (car pair) (cadr pair)))
      (should (equal (face-attribute face :height nil t) (nth 2 pair))))))

(ert-deftest romacs-theme-document-headings-agree-on-every-theme ()
  "Each pair resolves to one foreground, clear of the error hue."
  (let ((enabled custom-enabled-themes)
        (custom-theme-load-path (list (expand-file-name "themes" data-directory))))
    (unwind-protect
        (dolist (row romacs-theme-bundled)
          (load-theme (car row) t)
          (let ((error-hue (romacs-ui-faces--hue (face-foreground 'error nil t))))
            (dolist (pair '((org-document-title romacs-markdown-heading-1)
                            (org-level-1 romacs-markdown-heading-2)
                            (org-level-2 romacs-markdown-heading-3)
                            (org-level-3 romacs-markdown-heading-4)
                            (org-level-4 romacs-markdown-heading-5)
                            (org-level-5 romacs-markdown-heading-6)
                            (org-level-6) (org-level-7) (org-level-8)))
              (let* ((ink (face-foreground (car pair) nil t))
                     (hue (romacs-ui-faces--hue ink)))
                (ert-info ((format "%s %s %s" (car row) pair ink))
                  (should ink)
                  (when hue (should (romacs-ui-faces--apart-p hue (list error-hue) 35)))
                  (when (cadr pair)
                    (should (equal ink (face-foreground (cadr pair) nil t)))))))))
      (mapc #'disable-theme custom-enabled-themes)
      (mapc #'enable-theme (reverse enabled)))))

;;; romacs-document-faces-tests.el ends here
