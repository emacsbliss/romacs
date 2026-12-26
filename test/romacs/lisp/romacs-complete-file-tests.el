;;; romacs-complete-file-tests.el --- File completion at point  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'romacs-complete)
(require 'romacs-fzf)
(require 'romacs-orderless)

(ert-deftest romacs-complete-file-component-around-point ()
  (require 'romacs-orderless)
  (let* ((dir (make-temp-file "complete-field" t))
         (default-directory (file-name-as-directory dir))
         (minibuffer-completion-table #'read-file-name-internal)
         (minibuffer-completion-predicate nil)
         (completion-category-defaults nil)
         (completion-category-overrides nil))
    (unwind-protect
        (progn
          (make-directory "libraries")
          (make-directory "lib")
          (dolist (style '(fzf orderless))
            (let* ((completion-styles (list style))
                   (end (completion-all-completions "li" minibuffer-completion-table nil 2)))
              (should (equal (sort (cl-loop while (consp end) collect (pop end)) #'string<) '("lib/" "libraries/")))
              (dolist (pt '(0 1 2))
                (with-temp-buffer
                  (insert "li/file")
                  (goto-char (1+ pt))
                  (romacs-complete--update)
                  (should (equal (sort (append romacs-complete--candidates nil) #'string<) '("lib/" "libraries/")))
                  (call-interactively #'romacs-complete-insert)
                  (should (member (buffer-string) '("lib/file" "libraries/file"))))))))
      (delete-directory dir t))))

(ert-deftest romacs-complete-retries-an-unreadable-directory ()
  (let* ((dir (make-temp-file "complete-mode" t))
         (default-directory (file-name-as-directory dir))
         (completion-styles '(fzf)) (completion-category-defaults nil) (completion-category-overrides nil)
         (list-files (lambda () (completion-all-completions "found" #'read-file-name-internal #'file-exists-p 5))))
    (unwind-protect
        (progn
          (with-temp-file "found" (insert "here"))
          (set-file-modes dir #o100)
          (should-not (funcall list-files))
          (set-file-modes dir #o700)
          (should (equal (car (funcall list-files)) "found"))
          (set-file-modes dir #o100)
          (should-not (funcall list-files)))
      (set-file-modes dir #o700)
      (delete-directory dir t))))

;;; romacs-complete-file-tests.el ends here
