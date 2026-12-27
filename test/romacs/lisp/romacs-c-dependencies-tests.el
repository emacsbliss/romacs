;;; romacs-c-dependencies-tests.el --- Lightweight C syntax consumers -*- lexical-binding: t; -*-

;;; Commentary:
;; Run cold so a previous CC Mode load cannot mask a new dependency.

;;; Code:

(require 'ert)

(declare-function hide-ifdefs "hideif" (&optional start end nomsg))

(defvar generic-extras-enable-list '(rul-generic-mode))

(ert-deftest romacs-c-syntax-without-cc-mode ()
  "Hiding nested branches and highlighting RUL need only C syntax."
  (with-temp-buffer
    (c-mode)
    (insert "#if 1 /* outer */\n#if 0\nno\n#else\nyes\n#endif\n#endif\n")
    (hide-ifdef-mode 1)
    (hide-ifdefs)
    (goto-char (point-min))
    (search-forward "no")
    (should (get-char-property (1- (point)) 'hide-ifdef))
    (search-forward "yes")
    (should-not (get-char-property (1- (point)) 'hide-ifdef)))
  (require 'generic-x)
  (with-temp-buffer
    (insert "function foo\n/* block */\n")
    (rul-generic-mode)
    (font-lock-ensure)
    (should (eq (get-text-property 1 'face) 'font-lock-keyword-face))
    (goto-char (point-min))
    (search-forward "block")
    (should (eq (get-text-property (1- (point)) 'face) 'font-lock-comment-face)))
  (should-not (featurep 'cc-mode)))

(ert-deftest romacs-vera-comment-indentation ()
  "Trailing comments work without CC Mode's uninitialized style variables."
  (dolist (comment '("// text" "/* text */"))
    (with-temp-buffer
      (vera-mode)
      (insert "int a; " comment)
      (indent-for-comment)
      (goto-char (point-max))
      (search-backward comment)
      (should (= (current-column) 40))))
  (should-not (featurep 'cc-cmds)))

;;; romacs-c-dependencies-tests.el ends here
