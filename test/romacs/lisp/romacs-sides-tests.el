;;; romacs-sides-tests.el --- An outline in the room beside a page -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'cl-lib)
(require 'romacs-markdown-mode)

;; A fence's shell comment is no place.  Replacing a view must retire
;; old click targets even if the buffer and the current row stay the same.
(ert-deftest romacs-sides-markdown-follows-imenu ()
  (with-temp-buffer
    (insert "# Start\n\n```sh\n# Hidden\n```\n\n## Αθήνα\n")
    (romacs-markdown-view-mode)
    (let* ((view (funcall romacs-sides-function (selected-window) 36))
           (index (car view)))
      (should (equal (mapcar #'car index) '("Start" "  Αθήνα")))
      (let ((ticks (romacs-sides--outline index 1 4 20)))
        (should (equal (get-text-property 0 'help-echo (cadr ticks)) "Αθήνα")))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "# Replacement\n"))
      (should (equal (mapcar #'car (car (funcall romacs-sides-function (selected-window) 36))) '("Replacement"))))))

;; A side hidden by a drawer comes back through one call of the page's
;; function.  If that call fails, nothing else asks while point stays.
(ert-deftest romacs-sides-ask-again-after-an-error ()
  (save-window-excursion
    (with-temp-buffer
      (insert "One\nTwo\nThree\n")
      (goto-char (point-min))
      (set-window-buffer nil (current-buffer))
      (let ((window (selected-window)) (failures 0) (told 0) (romacs-sides--views nil) (romacs-sides--pending nil))
        (setq romacs-sides-function
              (lambda (&rest _)
                (when (> failures 0) (cl-decf failures) (error "No index"))
                (list [("One" . 1) ("Two" . 5)])))
        (cl-letf (((symbol-function 'romacs-sides--room) (lambda (_) 40))
                  ((symbol-function 'romacs-sides--place) #'ignore)
                  ((symbol-function 'run-at-time) #'ignore)
                  ((symbol-function 'message) (lambda (&rest _) (cl-incf told))))
          (cl-flet ((asked () (romacs-sides--follow window) (prog1 romacs-sides--pending (romacs-sides--flush))))
            (romacs-sides--queue window)
            (romacs-sides--flush)
            (should-not (asked))
            (setq failures 3)
            (romacs-sides--queue window)
            (romacs-sides--flush)
            (dotimes (_ 3) (should (asked)))
            (should (= failures 0))
            (should (= told 1))
            (should-not (asked)))
          (romacs-sides--forget))))))

(provide 'romacs-sides-tests)
;;; romacs-sides-tests.el ends here
