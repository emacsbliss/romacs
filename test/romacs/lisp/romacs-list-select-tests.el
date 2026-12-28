;;; romacs-list-select-tests.el --- The row at point of a view of lines  -*- lexical-binding: t; -*-

(require 'dired)
(require 'ert)
(require 'ert-x)

(defun romacs-list-select-tests--shown ()
  "The lines shown as rows, each (TEXT-AT-POINT . FACE)."
  (run-hooks 'post-command-hook)
  (delq nil (mapcar (lambda (overlay)
                      (when (overlay-get overlay 'romacs-block)
                        (cons (save-excursion (goto-char (overlay-start overlay)) (dired-get-filename 'no-dir t))
                              (overlay-get overlay 'face))))
                    (overlays-in (point-min) (point-max)))))

(ert-deftest romacs-list-select-shows-a-dired-file-and-no-heading ()
  (ert-with-temp-directory dir
    (write-region "" nil (expand-file-name "one" dir) nil 'silent)
    (write-region "" nil (expand-file-name "two" dir) nil 'silent)
    (save-window-excursion
      (let ((buffer (dired-noselect dir)))
        (unwind-protect
            (progn
              (switch-to-buffer buffer)
              (dired-goto-file (expand-file-name "one" dir))
              (should (equal (romacs-list-select-tests--shown) '(("one" . romacs-list-row))))
              (dired-next-line 1)
              (should (equal (romacs-list-select-tests--shown) '(("two" . romacs-list-row))))
              (revert-buffer)
              (should (equal (romacs-list-select-tests--shown) '(("two" . romacs-list-row))))
              (goto-char (point-min))
              (should-not (romacs-list-select-tests--shown)))
          (kill-buffer buffer))))))

;;; romacs-list-select-tests.el ends here
