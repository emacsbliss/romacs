;;; changed-file-question-tests.el --- Editing a file that changed on disk  -*- lexical-binding: t -*-

;; The first edit of an unmodified buffer whose file changed asks what to
;; do.  Whatever is answered, neither the new text on disk nor the place
;; the user meant to edit may be lost.

(require 'ert)
(require 'cl-lib)
(require 'autorevert)

(defconst changed-file-question--new "AGENT WORK\nalpha beta gamma\n"
  "What another program writes in place of \"alpha beta gamma\".")

(defun changed-file-question--edit (command answer)
  "Call COMMAND at \"beta\" in a visited file that changed on disk.
The file is outside the home directory.
ANSWER is called for the key that answers the question.
Return the buffer's text and whether it is modified."
  (let* ((process-environment (cons "HOME=/nonexistent" process-environment))
         (abbreviated-home-dir nil)
         (file (make-temp-file "changed-file" nil ".txt" "alpha beta gamma\n"))
         (buffer (find-file-noselect file))
         (asked nil))
    (unwind-protect
        (with-current-buffer buffer
          (goto-char 7)
          (with-temp-buffer
            (insert changed-file-question--new)
            (write-region nil nil file nil 'silent))
          (let ((noninteractive nil))
            (cl-letf (((symbol-function 'discard-input) #'ignore)
                      ((symbol-function 'read-char-choice)
                       (lambda (&rest _) (setq asked t) (funcall answer))))
              (condition-case nil (funcall command) (file-supersession nil))))
          (should asked)
          (list (buffer-string) (buffer-modified-p)))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer)
      (delete-file file))))

(ert-deftest changed-file-question-a-revert-survives-a-change-group ()
  "Answering `r' to a command that is a change group keeps the file's new text.
Undo that was off stays off."
  (dolist (undo '(nil t))
    (should (equal (changed-file-question--edit
                    (lambda ()
                      (setq buffer-undo-list undo)
                      (unwind-protect (transpose-words 1)
                        (should (eq (eq buffer-undo-list t) undo))))
                    (lambda () ?r))
                   (list changed-file-question--new nil)))))

(ert-deftest changed-file-question-holds-back-auto-revert ()
  "Text the question is about does not change under it: `y' edits that text."
  (should (equal (changed-file-question--edit
                  (lambda () (kill-word 1))
                  (lambda ()
                    (auto-revert-mode 1)
                    (setq auto-revert-notify-modified-p t)
                    (auto-revert-buffer (current-buffer))
                    ?y))
                 '("alpha  gamma\n" t))))

(ert-deftest changed-file-question-holds-back-the-base-buffer ()
  "Asked in an indirect buffer, the text both show does not change either."
  (should (equal (changed-file-question--edit
                  (lambda ()
                    (let ((clone (make-indirect-buffer (current-buffer) " *clone*")))
                      (unwind-protect
                          (with-current-buffer clone (goto-char 7) (kill-word 1))
                        (kill-buffer clone))))
                  (lambda ()
                    (with-current-buffer (buffer-base-buffer)
                      (auto-revert-mode 1)
                      (setq auto-revert-notify-modified-p t)
                      (auto-revert-buffer (current-buffer)))
                    ?y))
                 '("alpha  gamma\n" t))))

(defun changed-file-question--save (failure)
  "Save an edited buffer over its changed file, answering yes.
With FAILURE, a condition the first write signals, save again.
Return the questions asked, last first, and the text on disk."
  (let* ((process-environment (cons "HOME=/nonexistent" process-environment))
         (abbreviated-home-dir nil) (create-lockfiles nil) (make-backup-files nil)
         (file (make-temp-file "changed-file" nil ".txt" "alpha\n"))
         (buffer (find-file-noselect file))
         (asked nil))
    (unwind-protect
        (with-current-buffer buffer
          (insert "mine ")
          (with-temp-file file (insert changed-file-question--new))
          (let ((noninteractive nil))
            (cl-letf (((symbol-function 'discard-input) #'ignore)
                      ((symbol-function 'yes-or-no-p) (lambda (_) (push 'save asked) t))
                      ((symbol-function 'read-char-choice) (lambda (&rest _) (push 'edit asked) ?y)))
              (when failure
                (cl-letf (((symbol-function 'write-region) (lambda (&rest _) (signal failure nil))))
                  (condition-case nil (save-buffer) ((error quit) nil))))
              (save-buffer)))
          (list asked (with-temp-buffer (insert-file-contents file) (buffer-string))))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer)
      (delete-file file))))

(ert-deftest changed-file-question-save-anyway-asks-once ()
  "A save the user agreed to asks no more; one that failed warns again."
  (should (equal (changed-file-question--save nil) '((save) "mine alpha\n")))
  (dolist (failure '(error quit))
    (should (equal (changed-file-question--save failure)
                   '((save save) "mine alpha\n")))))

(provide 'changed-file-question-tests)
;;; changed-file-question-tests.el ends here
