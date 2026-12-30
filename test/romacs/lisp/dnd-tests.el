;;; dnd-tests.el --- Files dropped together keep their order -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'dnd)

(defun dnd-tests--all (urls _action) (push (cons 'all urls) dnd-tests--calls) 'copy)
(defun dnd-tests--one (url _action) (push (cons 'one url) dnd-tests--calls) 'copy)
(put 'dnd-tests--all 'dnd-multiple-handler t)
(defvar dnd-tests--calls nil)

(defun dnd-tests--calls (alist urls)
  "What the handlers of ALIST are called with for URLS, in order."
  (let ((dnd-protocol-alist alist) (dnd-tests--calls nil))
    (dnd-handle-multiple-urls (selected-window) (copy-sequence urls) 'copy)
    (nreverse dnd-tests--calls)))

(ert-deftest dnd-files-dropped-together-keep-their-order ()
  (let ((urls (list "file:///a" "file:///b.txt" "file:///c")))
    (should (equal (dnd-tests--calls '(("^file:" . dnd-tests--all)) urls) `((all . ,urls))))
    (should (equal (dnd-tests--calls '(("^file:" . dnd-tests--one)) urls)
                   (mapcar (lambda (url) (cons 'one url)) urls)))
    ;; Two patterns of one handler: the drop's order, not the patterns'.
    (should (equal (dnd-tests--calls '(("txt\\'" . dnd-tests--all) ("^file:" . dnd-tests--all)) urls)
                   `((all . ,urls))))
    ;; The handler of most files takes them, another only what is left; of
    ;; two that match as many, the first listed.
    (should (equal (dnd-tests--calls '(("txt\\'" . dnd-tests--one) ("^file:" . dnd-tests--all)) urls)
                   `((all . ,urls))))
    (should (equal (dnd-tests--calls '(("^file:" . dnd-tests--one) ("^file:/" . dnd-tests--all)) urls)
                   (mapcar (lambda (url) (cons 'one url)) urls)))))

;;; dnd-tests.el ends here
