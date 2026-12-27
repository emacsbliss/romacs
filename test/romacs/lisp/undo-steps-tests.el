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

(defun undo-steps--undo-only-twice ()
  "`undo-only' with a count of 2, as Evil's `2 u'."
  (undo-only 2))

(ert-deftest undo-steps-a-counted-undo-only-never-redoes ()
  "Each step of a count skips what was undone, and the last stops the count."
  (should (equal (undo-steps--run "X" #'undo-only "Y" #'undo-steps--undo-only-twice)
                 '("aXaa\nbbb\n" "aaa\nbbb\n" "aYaa\nbbb\n" "aaa\nbbb\n")))
  (should (equal (undo-steps--run "W" "X" #'undo-only "Y" #'undo-steps--undo-only-twice)
                 '("aWaa\nbbb\n" "aWXaa\nbbb\n" "aWaa\nbbb\n" "aWYaa\nbbb\n" "aaa\nbbb\n"))))

(defun undo-steps--insert-at-end ()
  "Insert a line at the end, as a command that adds an import."
  (save-excursion (goto-char (point-max)) (insert "import\n")))

(defun undo-steps--region-undo ()
  "`undo' in the first line."
  (goto-char 1)
  (push-mark (pos-eol) t t)
  (undo))

(ert-deftest undo-steps-the-first-undo-in-a-region-undoes ()
  "A change outside the region leaves no step of its own."
  (should (equal (undo-steps--run "X" #'undo-steps--insert-at-end #'undo-steps--region-undo)
                 '("aXaa\nbbb\n" "aXaa\nbbb\nimport\n" "aaa\nbbb\nimport\n"))))

(ert-deftest undo-steps-redo-stops-after-a-counted-undo ()
  "One undo of several edits makes just one redo record."
  (should (equal (last (undo-steps--run "X" "Y" "Z" (lambda () (undo 2))
                                       (lambda () (undo-redo 2)) #'undo) 3)
                 '("aXaa\nbbb\n" "aXYZaa\nbbb\n" "aXYaa\nbbb\n"))))

(ert-deftest undo-steps-redo-stops-after-consecutive-undos ()
  "Redo all remaining undos and retain the original edits."
  (should (equal (last (undo-steps--run "X" "Y" "Z" #'undo #'undo #'undo
                                       (lambda () (undo-redo nil))
                                       (lambda () (undo-redo 20))
                                       #'undo-redo #'undo #'undo) 5)
                 '("aXaa\nbbb\n" "aXYZaa\nbbb\n" user-error
                   "aXYaa\nbbb\n" "aXaa\nbbb\n"))))

(ert-deftest undo-steps-nonpositive-redo-keeps-boundary ()
  "A nonpositive redo must leave even the leading boundary intact."
  (with-temp-buffer
    (buffer-enable-undo)
    (insert "X")
    (undo-boundary)
    (let ((last-command nil)) (undo))
    (undo-boundary)
    (let ((history buffer-undo-list)
          (pending pending-undo-list))
      (dolist (n '(0 -1))
        (undo-redo n)
        (should (eq history buffer-undo-list))
        (should (eq pending pending-undo-list))))))

(ert-deftest undo-steps-redo-stops-after-region-undo ()
  "Redo a selective undo without removing the edit outside the region."
  (should (equal (last (undo-steps--run "X" #'undo-steps--insert-at-end
                                       #'undo-steps--region-undo
                                       (lambda () (undo-redo 2))))
                 '("aXaa\nbbb\nimport\n"))))

(ert-deftest undo-steps-empty-undo-cannot-be-redone ()
  "An extra boundary makes an empty undo, not a redo of the prior edit."
  (dolist (boundaries '(2 3))
    (with-temp-buffer
      (buffer-enable-undo)
      (insert "X")
      (dotimes (_ boundaries) (push nil buffer-undo-list))
      (let ((last-command nil) (this-command 'undo) (history buffer-undo-list))
        (undo)
        (should-error (undo-redo 1) :type 'user-error)
        (should (equal (buffer-string) "X"))
        (should (eq history buffer-undo-list))))))

(ert-deftest undo-steps-redo-stops-at-empty-undo ()
  "Redo a real undo followed by an empty one, then undo the edit again."
  (with-temp-buffer
    (buffer-enable-undo)
    (insert "X")
    (let ((last-command nil) (this-command 'undo) (edit buffer-undo-list))
      (undo-boundary)
      (push nil buffer-undo-list)
      (undo)
      (setq last-command this-command)
      (undo)
      (should (equal (buffer-string) ""))
      (undo-boundary)
      (setq this-command 'undo-redo)
      (undo-redo 2)
      (should (equal (buffer-string) "X"))
      (should (eq buffer-undo-list edit))
      (should-not pending-undo-list)
      (should-not (eq this-command 'undo))
      (setq last-command this-command)
      (should-error (undo-redo) :type 'user-error)
      (undo-boundary)
      (undo)
      (should (equal (buffer-string) "")))))

(ert-deftest undo-steps-partial-redo-resumes-undo ()
  "Undo after one redo must undo the restored edit, not redo the next."
  (should (equal (last (undo-steps--run "X" "Y" "Z" #'undo #'undo #'undo
                                       (lambda () (undo-redo 1)) #'undo) 2)
                 '("aXaa\nbbb\n" "aaa\nbbb\n"))))

(provide 'undo-steps-tests)
;;; undo-steps-tests.el ends here
