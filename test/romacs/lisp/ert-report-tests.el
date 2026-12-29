;;; ert-report-tests.el --- What a failed test leaves to read  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Code:

(require 'cl-lib)
(require 'ert)

(defun ert-report-tests--helper (n) (car n))

(defun ert-report-tests--handling ()
  (handler-bind ((file-error #'ignore)) (error "Bad")))

(defun ert-report-tests--run (body)
  "Run BODY, a function, as a failing test.  Return (REPORT . FRAMES), the
functions its backtrace names."
  (let ((result (ert-run-test (make-ert-test :name 'inner :body body))))
    (should (ert-test-failed-p result))
    (cons (ert-test-result-with-condition-report result)
          (mapcar #'backtrace-frame-fun (ert-report-frames (ert-test-result-with-condition-backtrace result))))))

(defun ert-report-tests--has (text report)
  "Assert that TEXT is in REPORT."
  (should (string-search text (car report))))

(ert-deftest ert-report-shows-a-deep-difference ()
  ;; Printing the whole values elides what is nested this deep.
  (let ((report (ert-report-tests--run
                 (lambda () (should (equal '(1 (2 (3 (4 (5 (6 (7 (8 (9 left))))))))) '(1 (2 (3 (4 (5 (6 (7 (8 (9 right)))))))))))))))
    (ert-report-tests--has "left:  left" report)
    (ert-report-tests--has "right: right" report)))

(ert-deftest ert-report-shows-where-long-text-differs ()
  (let ((same (make-string 5000 ?a)))
    (let ((report (ert-report-tests--run (lambda () (should (equal (concat same "one") (concat same "two" same)))))))
      (ert-report-tests--has "character 5000" report)
      (ert-report-tests--has "aone\"" report)
      (ert-report-tests--has "atwoa" report)
      (should (< (length (car report)) 4000)))))

;; An explainer may return anything.
(defun ert-report-tests--same (a b) (equal a b))
(put 'ert-report-tests--same 'ert-explainer (lambda (_a _b) "they are not"))

(ert-deftest ert-report-shows-any-explanation ()
  (ert-report-tests--has "explanation: \"they are not\""
                         (ert-report-tests--run (lambda () (should (ert-report-tests--same 1 2))))))

(ert-deftest ert-report-reads-the-buffer-while-it-lives ()
  (let ((report (ert-report-tests--run
                 (lambda () (with-temp-buffer
                              (insert "alpha\nbeta") (goto-char 8)
                              (should (equal (point-marker) (copy-marker 3))))))))
    (ert-report-tests--has "b<POINT>eta" report)
    (ert-report-tests--has "#<marker at 8 in" report)))

(ert-deftest ert-report-keeps-the-frames-of-an-argument ()
  ;; `should' once caught its arguments' errors and signalled them again.
  (should (equal (cdr (ert-report-tests--run (lambda () (should (equal 1 (ert-report-tests--helper 5))))))
                 '(car ert-report-tests--helper))))

;; A report runs inside the test, among what it replaced and catches.

(ert-deftest ert-report-never-changes-a-verdict ()
  (should-not (cdr (ert-report-tests--run
                    (lambda ()
                      (catch 'done
                        (cl-letf (((symbol-function 'buffer-size) (lambda (&rest _) (throw 'done t))))
                          (should nil)))))))
  (ert-report-tests--run
   (lambda () (cl-letf (((symbol-function 'error-message-string) (lambda (&rest _) (error "Stub")))) (error "Inner")))))

(ert-deftest ert-report-keeps-callers-that-handle-errors ()
  (should (memq 'ert-report-tests--handling
                (cdr (ert-report-tests--run (lambda () (ert-report-tests--handling)))))))

(provide 'ert-report-tests)
;;; ert-report-tests.el ends here
