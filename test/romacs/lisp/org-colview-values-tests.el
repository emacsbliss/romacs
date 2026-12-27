;;; org-colview-values-tests.el --- Values in column view -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-colview)

(ert-deftest org-colview-values-first-column-owns-drawer ()
  "A later summary must not replace the first plain column's value."
  (with-temp-buffer
    (insert "* Parent\n:PROPERTIES:\n:COST: 99\n:COUNT: 0\n:END:\n"
            "** Child\n:PROPERTIES:\n:COST: 5\n:COUNT: 1\n:END:\n")
    (org-mode)
    (goto-char (point-min))
    (let* ((org-columns-summary-types
            (list (list "double" #'org-columns--summary-sum
                        (lambda (key)
                          (number-to-string (* 2 (string-to-number (org-entry-get nil key))))))))
           (table (org-columns--capture-view
                   nil nil nil nil "%COST %COST{+} %COUNT{double}" nil)))
      (should (equal (cddr table) '((1 "99" "5" "2") (2 "5" "5" "1"))))
      (should (equal (org-entry-get 1 "COST") "99"))
      (should (equal (org-entry-get 1 "COUNT") "2")))))

(ert-deftest org-colview-values-read-after-callback ()
  "Reusing the first cell's drawer must not hide a callback edit."
  (with-temp-buffer
    (insert "* Task\n:PROPERTIES:\n:TEAM: nil\n:OWNER: old\n:END:\n")
    (org-mode)
    (goto-char (point-min))
    (let ((org-columns-modify-value-for-display-function
           (lambda (title _)
             (when (equal title "Team") (org-entry-put nil "OWNER" "new"))
             nil)))
      (org-columns-compile-format "%Team %Owner")
      (should (equal (mapcar #'cadr (org-columns--collect-values))
                     '("nil" "new"))))))

(provide 'org-colview-values-tests)
;;; org-colview-values-tests.el ends here
