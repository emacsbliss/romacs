;;; treesit-reparse-tests.el --- a reparse against a fresh parse  -*- lexical-binding: t -*-

;;; Commentary:

;; The runtime reuses the last tree when it parses an edited text.  The tree
;; must be the one a parser that never saw the last text makes.

;;; Code:

(require 'ert)
(require 'treesit)

(defun treesit-reparse-tests--nodes (parser)
  "The nodes of PARSER's tree in order: (DEPTH TYPE START END)."
  (let (nodes)
    (named-let walk ((node (treesit-parser-root-node parser)) (depth 0))
      (push (list depth (treesit-node-type node) (treesit-node-start node) (treesit-node-end node)) nodes)
      (dolist (child (treesit-node-children node)) (walk child (1+ depth))))
    (nreverse nodes)))

(defun treesit-reparse-tests--fresh (language)
  "The nodes of a tree of the buffer's text made from nothing in LANGUAGE."
  (let ((text (buffer-string)))
    (with-temp-buffer
      (insert text)
      (treesit-reparse-tests--nodes (treesit-parser-create language)))))

(ert-deftest treesit-reparse-equals-fresh-parse ()
  "After each letter typed and taken back, anywhere, the tree is a fresh parse's.
The Bash script has a tie between two readings, decided by comparing
repetitions the first parse has regrouped since.  In JavaScript the
comment decides where the statement before it ends."
  (pcase-dolist (`(,language . ,text)
                 '((bash . "w; x\n# n\nh\n{ a; }\ng | s | t\nh a\nh b || r\n")
                   (javascript . "var a = b // c\nd\n")))
    (with-temp-buffer
      (insert text)
      (let ((parser (treesit-parser-create language)))
        (treesit-parser-root-node parser)
        (dotimes (at (length text))
          (dolist (edit (list (lambda () (goto-char (1+ at)) (insert "a"))
                              (lambda () (delete-region (1+ at) (+ at 2)))))
            (funcall edit)
            (ert-info ((format "%s, edit at %d: %S" language at (buffer-string)))
              (should (equal (treesit-reparse-tests--nodes parser)
                             (treesit-reparse-tests--fresh language))))))))))

(ert-deftest treesit-reparse-inside-a-reused-list ()
  "Text joined to a list the reparse reuses in part is read as a fresh parse reads it.
The last line goes, and with it the end of the list.  A reparse that takes
the rest apart as the last parse regrouped it finds a command there that
the text does not hold."
  (with-temp-buffer
    (insert "a\na\na\n# c\na\nb=1 { ")
    (let ((parser (treesit-parser-create 'bash)))
      (treesit-parser-root-node parser)
      (delete-region 11 (point-max))
      (should (equal (treesit-reparse-tests--nodes parser) (treesit-reparse-tests--fresh 'bash))))))

(provide 'treesit-reparse-tests)

;;; treesit-reparse-tests.el ends here
