;;; romacs-theme-tests.el --- Applying a theme's face overrides  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-theme)

(ert-deftest romacs-theme-override-keeps-the-table-for-the-next-theme ()
  (let* ((spec '((default :inherit base)
                 (((class color)) (:weight bold :foreground "old" :underline t))
                 (t :weight light)))
         (before (copy-tree spec))
         (result (romacs-theme--with-attributes spec '(:foreground "new"))))
    (should (equal result '((default :inherit base)
                            (((class color)) :weight bold :foreground "new" :underline t)
                            (t :weight light :foreground "new"))))
    (should (equal spec before))
    (should (eq (car result) (car spec)))
    (should (eq (nthcdr 5 (cadr result)) (nthcdr 4 (cadr (cadr spec)))))))

(ert-deftest romacs-theme-face-overrides-follow-floors-in-order ()
  (let* ((palette '((accent . "#556677") (error . "#bb1122")))
         (rows '((link ((t :foreground "old" :underline t)))))
         (faces '((link &light (:foreground error)
                        &dark (:inherit (fixed-pitch error) :height 150 :foreground accent))
                  (link :underline nil)
                  (extra :family "Mono" :box (:color error :line-width 1))))
         (delta (romacs-theme--delta '((link "old" "floored")) faces 'dark palette)))
    (should (equal (romacs-theme--apply-delta rows delta)
                   '((link ((t :foreground "#556677" :underline nil :inherit error)))
                     (extra ((t :box (:color "#bb1122" :line-width 1)))))))))

(ert-deftest romacs-theme-compilation-running-is-neutral ()
  (load-theme 'omarchy-matte-black t t)
  (let* ((faces (plist-get (romacs-theme-rows 'omarchy-matte-black) :faces))
         (spec (cdaar (cdr (assq 'compilation-mode-line-run faces)))))
    (should-not (plist-get spec :foreground))
    (should (eq (plist-get spec :inherit) 'romacs-ui-muted))))

(ert-deftest romacs-theme-compilation-outcomes-match-the-log ()
  (require 'compile)
  (let ((enabled custom-enabled-themes) (stock romacs-theme--stock))
    (unwind-protect
        (dolist (theme '(default rum omarchy-matte-black))
          (load-theme theme t)
          (should (equal (face-foreground 'compilation-mode-line-exit nil t)
                         (face-foreground 'compilation-info nil t)))
          (should (equal (face-foreground 'compilation-mode-line-fail nil t)
                         (face-foreground 'compilation-error nil t))))
      (mapc #'disable-theme custom-enabled-themes)
      (mapc #'enable-theme (reverse enabled))
      (setq romacs-theme--stock stock))))

;;; romacs-theme-tests.el ends here
