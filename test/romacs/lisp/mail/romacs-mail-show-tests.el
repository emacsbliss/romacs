;;; romacs-mail-show-tests.el --- Compose from the viewer -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-mail-e2e-tests))

(defun romacs-mail-show-tests--hold (action)
  "Run ACTION and return the delayed show replies it requested."
  (let ((request (symbol-function 'romacs-mail-request)) (pending 0) replies)
    (cl-letf (((symbol-function 'romacs-mail-request)
               (lambda (method params &optional callback admit)
                 (if (not (equal method "show"))
                     (funcall request method params callback admit)
                   (cl-incf pending)
                   (funcall request method params
                            (lambda (result err)
                              (push (lambda () (funcall callback result err)) replies))
                            admit)))))
      (funcall action))
    (should (romacs-mail-e2e--wait (lambda () (= (length replies) pending))))
    replies))

(defun romacs-mail-show-tests--deliver (answers)
  "Deliver ANSWERS and collect each draft's kind, message name and file."
  (let (composed)
    (cl-flet ((note (kind msg) (push (list kind (romacs-mail-name msg) (gethash "path" msg)) composed)))
      (cl-letf (((symbol-function 'romacs-mail-reply) (lambda (msg &optional all) (note (if all 'all 'sender) msg)))
                ((symbol-function 'romacs-mail-forward) (lambda (msg) (note 'forward msg))))
        (mapc #'funcall answers)
        (should (romacs-mail-e2e--wait (lambda () (= (length answers) (length composed)))))
        composed))))

(ert-deftest romacs-mail-show-answers-the-message-stepped-to ()
  "A reply before display stays with that message even when display renames its file."
  (romacs-mail-e2e--with-seeded-tree root
    (let ((tree (current-buffer)) (first (romacs-mail-name (aref romacs-mail-tree--visible 0)))
          (second (romacs-mail-name (aref romacs-mail-tree--visible 1)))
          (renamed (expand-file-name "Work/Inbox/cur/1000.1:2,S" root)))
      (romacs-mail-tree--goto second)
      (romacs-mail-point-seen)
      (romacs-mail-tree-show-message)
      (set-buffer (window-buffer))
      (should (romacs-mail-e2e--wait (lambda () romacs-mail-show--messages)))
      (let ((display (car (romacs-mail-show-tests--hold #'romacs-mail-show-previous))))
        (should (equal (romacs-mail-point-name) first))
        (should-not romacs-mail-show--messages)
        (with-current-buffer tree
          (romacs-mail-tree--goto second)
          (should (equal (romacs-mail-point-name) second)))
        (romacs-mail-point-reset second)
        (should-error (romacs-mail-show-reply) :type 'user-error)
        (should (equal (romacs-mail-point-saved) first))
        (let ((answers (romacs-mail-show-tests--hold
                        (lambda ()
                          (dolist (key '("r" "R" "f"))
                            (call-interactively (key-binding (kbd key))))))))
          (funcall display)
          (should (romacs-mail-e2e--wait (lambda () (file-exists-p renamed))))
          (romacs-mail-show-next)
          (should (equal (romacs-mail-point-name) second))
          (let ((composed (romacs-mail-show-tests--deliver answers)))
            (should (= 3 (length composed)))
            (dolist (kind '(sender all forward))
              (should (member (list kind first renamed) composed)))))))))

(ert-deftest romacs-mail-show-only-the-stepping-window-chose-the-reply ()
  "Opening the next message in one window does not select it in another."
  (romacs-mail-e2e--with-seeded-tree root
    (let ((first (romacs-mail-name (aref romacs-mail-tree--visible 0)))
          (second (romacs-mail-name (aref romacs-mail-tree--visible 1))))
      (romacs-mail-tree--goto first)
      (romacs-mail-point-seen)
      (romacs-mail-tree-show-message)
      (set-buffer (window-buffer))
      (should (romacs-mail-e2e--wait (lambda () romacs-mail-show--messages)))
      (save-window-excursion
        (delete-other-windows)
        (split-window-below)
        (romacs-mail-point-seen)
        (let* ((display (romacs-mail-show-tests--hold (lambda () (execute-kbd-macro (kbd "n")))))
               (reply (romacs-mail-show-tests--hold (lambda () (execute-kbd-macro (kbd "r"))))))
          (should-not romacs-mail-show--messages)
          (should (equal second (romacs-mail-point-name)))
          (execute-kbd-macro (kbd "C-x o"))
          (romacs-mail-show-tests--hold
           (lambda () (should-error (execute-kbd-macro (kbd "R")) :type 'user-error)))
          (let ((draft (car (romacs-mail-show-tests--deliver reply))))
            (should (equal (list 'sender second) (seq-take draft 2))))
          (mapc #'funcall display)
          ;; Step back in the first window, then explicitly open that same
          ;; message from the tree in the second window.
          (execute-kbd-macro (kbd "C-x o p"))
          (should (romacs-mail-e2e--wait (lambda () romacs-mail-show--messages)))
          (execute-kbd-macro (kbd "C-x o"))
          (should (equal (romacs-mail-point-saved (selected-window)) second))
          (switch-to-buffer romacs-mail-show--tree)
          (should (equal first (romacs-mail-point-name)))
          (execute-kbd-macro (kbd "RET"))
          (let (target)
            (cl-letf (((symbol-function 'romacs-mail-reply)
                       (lambda (msg) (setq target (romacs-mail-name msg)))))
              (execute-kbd-macro (kbd "r"))
              (should (romacs-mail-e2e--wait (lambda () (equal first target)))))))))))

(ert-deftest romacs-mail-show-never-guesses-a-reply-target ()
  "Neither a loading thread nor a different view gives show a message."
  (with-temp-buffer
    (let (asked)
      (cl-letf (((symbol-function 'romacs-mail-request) (lambda (&rest _) (push 'request asked))))
        (setq-local romacs-mail-target-function
                    (lambda () (push 'other-view asked) (list :with-message #'ignore)))
        (should-error (romacs-mail-show-forward) :type 'user-error)
        (romacs-mail-show-mode)
        (romacs-mail-show--open "thread@example.org")
        (should-error (romacs-mail-show-reply-all) :type 'user-error)
        (should-not asked)))))

(provide 'romacs-mail-show-tests)
;;; romacs-mail-show-tests.el ends here
