;;; edebug-arrow-tests.el --- The mark of the line edebug is at -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'edebug)

(defun edebug-arrow-tests--stop (fringe)
  "Step into a function; its lines marked at the first stop and after.
FRINGE is the width of the window's left fringe."
  (save-window-excursion
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun edebug-arrow-tests--stepped (x)\n  (list x))\n")
      (goto-char (point-min))
      (let* ((source (current-buffer))
             (edebug-initial-mode 'step)
             (marked
              (lambda ()
                (with-current-buffer source
                  (delq nil (mapcar (lambda (o)
                                      (let ((mark (overlay-get o 'before-string)))
                                        (and mark (list (line-number-at-pos (overlay-start o))
                                                        (get-text-property 0 'display mark)))))
                                    (overlays-in (point-min) (point-max)))))))
             (stops nil))
        (edebug-defun)
        (cl-letf (((symbol-function 'recursive-edit) (lambda () (push (funcall marked) stops)))
                  ((symbol-function 'window-fringes) (lambda (&rest _) (list fringe 0 nil nil))))
          (funcall 'edebug-arrow-tests--stepped 1))
        (list (car (last stops)) (funcall marked))))))

(ert-deftest edebug-arrow-marks-the-line-until-edebug-goes-on ()
  (should (equal (edebug-arrow-tests--stop 8) '(((2 (left-fringe right-triangle))) nil)))
  (should (equal (edebug-arrow-tests--stop 0) '(((2 ((margin left-margin) "=>"))) nil))))

(provide 'edebug-arrow-tests)
;;; edebug-arrow-tests.el ends here
