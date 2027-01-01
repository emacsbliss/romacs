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
                    (literate-haskell-mode ">module Foo where\n>f = 1\n>g = 2\n")
                    (literate-haskell-mode "> module Foo where\n> double x =\n>   2 * x\n")))
    (with-temp-buffer
      (insert (cadr sample))
      (funcall (car sample))
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string) (cadr sample))))))

(ert-deftest haskell-mode-preserves-declaration-and-expression-layout ()
  (dolist (code '("xs =\n  [ 1\n  , 2\n  ]\n"
                  "module Foo\n  ( bar\n  ) where\n\nimport Data.List\nimport Data.Char\n"
                  "-- | Return the length of\n-- the list, and more of\nh :: Int\nh = 1\n"
                  "pick x\n  | x > 0 =\n  1\n  | otherwise = 0\n"
                  "data T\n  = A\n  | B\n"
                  "pick x\n  | x > 0 =\n      1\n  | otherwise = 0\n"
                  "f =\n  let a =\n      1\n  in a\n"))
    (with-temp-buffer
      (insert code)
      (haskell-mode)
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string) code)))))

(ert-deftest haskell-mode-return-keeps-the-split-inside-its-block ()
  (with-temp-buffer
    (haskell-mode)
    (insert "main = do\n  print 1\n  print 2")
    (search-backward "print 2")
    (let ((electric-indent-mode t))
      (call-interactively (key-binding (kbd "RET"))))
    (should (looking-at "print 2"))
    (should (= (current-indentation) 2))
    (erase-buffer)
    (insert "foo a b")
    (search-backward "b")
    (let ((electric-indent-mode t))
      (call-interactively (key-binding (kbd "RET"))))
    (should (equal (buffer-string) "foo a\n  b"))
    (erase-buffer)
    (insert "xs =\n  [ 1, 2 ]")
    (backward-char)
    (let ((electric-indent-mode t))
      (call-interactively (key-binding (kbd "RET"))))
    (should (equal (buffer-string) "xs =\n  [ 1, 2\n  ]"))
    (erase-buffer)
    (insert "module Foo\n  ( bar\n  ) where")
    (newline-and-indent)
    (should (zerop (current-column)))))

(ert-deftest haskell-mode-fills-without-opening-another-comment ()
  (dolist (where '("{-" "description"))
    (with-temp-buffer
      (haskell-mode)
      (insert "{- A long description with enough words to fill several lines of text. -}\nf = 2\n")
      (goto-char (haskell-tests--at where))
      (let ((fill-column 22)) (fill-paragraph))
      (should (> (line-number-at-pos (haskell-tests--at "f =")) 2))
      (should-not (nth 4 (syntax-ppss (haskell-tests--at "f =")))))))

(ert-deftest haskell-mode-fills-leading-prose ()
  (with-temp-buffer
    (literate-haskell-mode)
    (insert "A long paragraph with enough words to fill several lines of text.\n\n> f = 2\n")
    (goto-char (point-min))
    (let ((fill-column 22)) (fill-paragraph))
    (should (> (line-number-at-pos (haskell-tests--at "> f = 2")) 3))
    (erase-buffer)
    (let ((block "\\begin{code}\nx = 1\n\\end{code}\n"))
      (insert "Some prose just before a code block.\n" block)
      (goto-char (point-min))
      (let ((fill-column 15)) (fill-paragraph))
      (should (string-suffix-p block (buffer-string))))))

(ert-deftest haskell-mode-distinguishes-expressions-from-definitions ()
  (haskell-tests--visit ".hs"
      (concat "import qualified Data.List as L\n"
              "f (a:as) = do\n  when (a == 1) (print as)\n  return $ r { x = 1 }\n")
    (should (eq (haskell-tests--face "as L") 'font-lock-keyword-face))
    (should-not (haskell-tests--face "as)"))
    (should-not (haskell-tests--face "when"))
    (should-not (haskell-tests--face "return"))))

(ert-deftest haskell-mode-lambda-pattern-and-escaped-quote ()
  (with-temp-buffer
    (haskell-mode)
    (insert "f = \\(a, b) -> a\ns = \"\\\"-- text\"\n")
    (check-parens)
    (should (= (car (syntax-ppss (haskell-tests--at "a, b"))) 1))
    (should (nth 3 (syntax-ppss (haskell-tests--at "text"))))))

(ert-deftest haskell-mode-comments-inside-bird-tracks ()
  (with-temp-buffer
    (literate-haskell-mode)
    (insert "> f = 1\n> g = 2\n")
    (goto-char (haskell-tests--at "g ="))
    (comment-line 1)
    (should (equal (buffer-string) "> f = 1\n> -- g = 2\n"))
    (forward-line -1)
    (comment-line 1)
    (should (equal (buffer-string) "> f = 1\n> g = 2\n"))
    (goto-char (point-max))
    (delete-char -1)
    (goto-char (point-min))
    (comment-line 2)
    (should (equal (buffer-string) "> -- f = 1\n> -- g = 2"))
    (erase-buffer)
    (insert "> {- A long comment on a Bird track that needs wrapping. -}\n> g = 2\n")
    (goto-char (haskell-tests--at "long"))
    (let ((fill-column 16)) (fill-paragraph))
    (goto-char (point-min))
    (should-not (re-search-forward "^[^>]" nil t))))

;;; haskell-mode-tests.el ends here
