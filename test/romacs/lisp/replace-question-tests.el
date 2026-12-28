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

;;; replace-question-tests.el ends here
