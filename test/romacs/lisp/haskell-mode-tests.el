;;; haskell-mode-tests.el --- Haskell file visits and edits  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-bundled-autoloads)

(defmacro haskell-tests--visit (extension text &rest body)
  (declare (indent 2))
  `(let ((file (make-temp-file "Haskell sample" nil ,extension ,text)))
     (unwind-protect
         (with-current-buffer (find-file-noselect file)
           (unwind-protect
               (progn
                 (let ((noninteractive nil)) (font-lock-mode 1))
                 (font-lock-ensure)
                 ,@body)
             (set-buffer-modified-p nil)
             (kill-buffer)))
       (delete-file file))))

(defun haskell-tests--at (text)
  (goto-char (point-min))
  (search-forward text)
  (- (point) (length text)))

(defun haskell-tests--face (text)
  (get-text-property (haskell-tests--at text) 'face))

(ert-deftest haskell-mode-visit-and-edit ()
  (haskell-tests--visit ".hs"
      (concat "module Example where\n"
              "double' :: Int -> Int\n"
              "double' x = x + x -- value\n"
              "{- outer\n {- inner -} still outer\n-}\n"
              "s = \"-- {- text\"\nc = '\"'\n"
              "x --> Just y = x +-- True\n"
              "answer=Nothing\n")
    (should (eq major-mode 'haskell-mode))
    (should (eq (haskell-tests--face "module") 'font-lock-keyword-face))
    (should (eq (haskell-tests--face "Int") 'font-lock-type-face))
    (should (eq (haskell-tests--face "double'") 'font-lock-function-name-face))
    (should (eq (haskell-tests--face "' x") 'font-lock-function-name-face))
    (should (nth 4 (syntax-ppss (haskell-tests--at "value"))))
    (should (nth 4 (syntax-ppss (haskell-tests--at "still"))))
    (should (eq (haskell-tests--face "text") 'font-lock-string-face))
    (should (eq (haskell-tests--face "Just") 'font-lock-type-face))
    (should (eq (haskell-tests--face "True") 'font-lock-type-face))
    (should (eq (haskell-tests--face "answer") 'font-lock-function-name-face))
    (should (eq (haskell-tests--face "Nothing") 'font-lock-type-face))
    (goto-char (haskell-tests--at "-}\ns"))
    (delete-char 2)
    (jit-lock-context-fontify)
    (font-lock-ensure (point) (point-max))
    (should (eq (haskell-tests--face "text") 'font-lock-comment-face))))

(ert-deftest haskell-mode-literate-code-and-prose ()
  (haskell-tests--visit ".lhs"
      (concat "Prose with \" and {- module\n\n"
              ">-- note\n"
              "> double x = x + x\n\n"
              "\\begin{code}\nother = True\n\\end{code}\n"
              "data Example\n")
    (should (eq major-mode 'literate-haskell-mode))
    (should (derived-mode-p 'haskell-mode))
    (should (eq (haskell-tests--face "module") 'font-lock-comment-face))
    (should (nth 4 (syntax-ppss (haskell-tests--at "note"))))
    (should (eq (haskell-tests--face "double") 'font-lock-function-name-face))
    (should (eq (haskell-tests--face "other") 'font-lock-function-name-face))
    (should (eq (haskell-tests--face "Example") 'font-lock-comment-face))
    (goto-char (haskell-tests--at "> double"))
    (delete-char 1)
    (font-lock-ensure (point) (line-end-position))
    (should (eq (haskell-tests--face "double") 'font-lock-comment-face))))

(ert-deftest haskell-mode-indents-layout ()
  (with-temp-buffer
    (insert "module Example where\nf x = do -- go\ncase x of\nJust a ->\nprint a\n")
    (haskell-mode)
    (goto-char (point-min))
    (dolist (column '(0 2 4 6))
      (forward-line 1)
      (indent-according-to-mode)
      (should (= (current-indentation) column)))))

(ert-deftest haskell-mode-region-keeps-dedents-and-bird-tracks ()
  (dolist (sample '((haskell-mode "main = do\n  print 1\n\nf x =\n  x + 1\ng = 2\n")
                    (literate-haskell-mode "> module Foo where\n> double x =\n>   2 * x\n")))
    (with-temp-buffer
      (insert (cadr sample))
      (funcall (car sample))
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string) (cadr sample))))))

;;; haskell-mode-tests.el ends here
