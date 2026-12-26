;;; undo-steps-tests.el --- Each undo undoes something, once  -*- lexical-binding: t -*-

(require 'ert)

(defun undo-steps--run (&rest commands)
  "Call COMMANDS, each a function or a string to insert, one after another.
They are commands of a buffer holding \"aaa\\nbbb\\n\" with point at 2.
Return the buffer's text after each, or the error's symbol."
  (with-temp-buffer
    (insert "aaa\nbbb\n")
    (goto-char 2)
    (buffer-enable-undo)
    (setq buffer-undo-list nil)
    (let ((last-command nil) (this-command nil) (transient-mark-mode t))
      (mapcar (lambda (command)
                (undo-boundary)
                (setq this-command (if (stringp command) 'insert command))
                (prog1 (condition-case err
                           (progn (if (stringp command) (insert command) (funcall command))
                                  (buffer-string))
                         (user-error (car err)))
                  (setq last-command this-command)))
              commands))))

(defun undo-steps--region-undo-only ()
  "`undo-only' in the first line."
  (goto-char 1)
  (push-mark (pos-eol) t t)
  (undo-only))

(ert-deftest undo-steps-undo-only-never-redoes ()
  "With nothing left to undo, `undo-only' after another command says so."
  (dolist (undo '(undo-only undo-steps--region-undo-only))
    (should (equal (undo-steps--run "X" #'undo-only #'beginning-of-buffer undo)
                   '("aXaa\nbbb\n" "aaa\nbbb\n" "aaa\nbbb\n" user-error)))))

(provide 'undo-steps-tests)
;;; undo-steps-tests.el ends here
