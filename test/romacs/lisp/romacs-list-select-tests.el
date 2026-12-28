;;; romacs-list-select-tests.el --- The row at point of a view of lines  -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'dired)
(require 'ert)
(require 'ert-x)
(require 'ibuffer)
(require 'proced)
(require 'wdired)

;; A command shows the row it left point on.  A redraw runs none, so it has to
;; show the row again itself: these tests run no `post-command-hook' after one.
(defun romacs-list-select-tests--shown ()
  "The rows shown, first to last: the text of each and the face it has."
  (mapcar (lambda (overlay)
            (cons (buffer-substring-no-properties (overlay-start overlay) (overlay-end overlay))
                  (overlay-get overlay 'face)))
          (sort (seq-filter (lambda (overlay) (overlay-get overlay 'romacs-block)) (overlays-in (point-min) (point-max)))
                :key #'overlay-start)))

(defun romacs-list-select-tests--rows (&rest rows)
  "Check that ROWS alone are shown, each (WORD . FACE) with WORD in its line."
  (let ((shown (romacs-list-select-tests--shown)))
    (should (equal (mapcar #'cdr shown) (mapcar #'cdr rows)))
    (cl-mapc (lambda (row line) (should (string-search (car row) (car line)))) rows shown)))

(ert-deftest romacs-list-select-follows-dired-through-revert-and-wdired ()
  (ert-with-temp-directory dir
    :suffix ""
    (dolist (name '("one" "two")) (write-region "" nil (expand-file-name name dir) nil 'silent))
    (save-window-excursion
      (delete-other-windows)
      (let ((buffer (dired-noselect dir)))
        (unwind-protect
            (progn
              (switch-to-buffer buffer)
              (should (facep 'hl-line)) ; Without it the row has no colour to show.
              (dired-goto-file (expand-file-name "one" dir))
              (run-hooks 'post-command-hook)
              (romacs-list-select-tests--rows '("one" . romacs-list-row))
              (with-selected-window (split-window) (dired-goto-file (expand-file-name "two" dir)))
              (revert-buffer)
              (romacs-list-select-tests--rows '("one" . romacs-list-row) '("two" . romacs-list-row-inactive))
              (delete-other-windows)
              ;; A name being typed can end in half an escape.
              (wdired-change-to-wdired-mode)
              (goto-char (pos-eol))
              (insert "\\")
              (run-hooks 'post-command-hook)
              (romacs-list-select-tests--rows '("one\\" . romacs-list-row))
              (wdired-abort-changes)
              (goto-char (point-min))
              (run-hooks 'post-command-hook)
              (romacs-list-select-tests--rows))
          (kill-buffer buffer))))))

(ert-deftest romacs-list-select-stays-through-a-redraw-without-a-command ()
  (save-window-excursion
    (dolist (view `((,#'ibuffer ,(lambda () (ibuffer-update nil t))) (,#'ibuffer ,#'ibuffer-redisplay)
                    (,#'proced ,(lambda () (proced-update t t)))))
      (delete-other-windows)
      (funcall (car view))
      (unwind-protect
          (progn
            (run-hooks 'post-command-hook)
            (should (= (length (romacs-list-select-tests--shown)) 1))
            (funcall (cadr view))
            (pcase-let ((`((,text . ,face)) (romacs-list-select-tests--shown)))
              (should (eq face 'romacs-list-row))
              (should (equal text (buffer-substring-no-properties (pos-bol) (1+ (pos-eol)))))))
        (kill-buffer)))))

;; Its rows come from a process, after the command that asked for them.
(ert-deftest romacs-list-select-shows-a-found-file-without-a-command ()
  (ert-with-temp-directory dir
    :suffix ""
    (write-region "" nil (expand-file-name "found" dir) nil 'silent)
    (save-window-excursion
      (delete-other-windows)
      (find-name-dired dir "found")
      (unwind-protect
          (let ((process (get-buffer-process (current-buffer))))
            (while (accept-process-output process))
            (romacs-list-select-tests--rows '("found" . romacs-list-row)))
        (kill-buffer)))))

;;; romacs-list-select-tests.el ends here
