;;; replace-question-tests.el --- The question of query-replace  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
(require 'ert)
(require 'cl-lib)
(require 'replace)
(require 'romacs-layer)

(ert-deftest replace-question-is-up-only-while-its-key-is-read ()
  "It is up while the key is read, and gone however the reading ends."
  (let ((romacs-layer--question nil) asked)
    (cl-flet ((answer (read)
                (setq asked nil)
                (cl-letf (((symbol-function 'read-key)
                           (lambda (&rest _) (setq asked romacs-layer--question) (funcall read))))
                  (condition-case err (replace--read-answer "Replace? " query-replace-map)
                    ((quit error) (car err))))))
      (pcase-dolist (`(,read . ,result) `((,(lambda () ?y) . ?y)
                                          (,(lambda () (signal 'quit nil)) . quit)
                                          (,(lambda () (error "No")) . error)))
        (should (equal result (answer read)))
        (should (equal "Replace? " asked))
        (should-not romacs-layer--question)))))

;; `query-replace-map' also has SPC, Y and DEL for these answers.  A caller's
;; own map can give a key another answer, and any character can be a key.
(ert-deftest replace-question-names-the-keys-that-answer ()
  "The question has the keys of the map that reads the answer, plain ones first."
  (let (asked)
    (cl-letf (((symbol-function 'read-key) (lambda (prompt) (push (substring-no-properties prompt) asked) ?%)))
      (dolist (map (list (define-keymap :parent query-replace-map "%" 'exit)
                         (define-keymap "%" 'act "n" 'exit "x" 'skip)))
        (with-temp-buffer
          (insert "a")
          (goto-char (point-min))
          (perform-replace "a" "b" t nil nil nil map))))
    (should (equal asked '("Replace a with b?\n% replace · x skip"
                           "Replace a with b?\ny replace · n skip · ? help")))))

;;; replace-question-tests.el ends here
