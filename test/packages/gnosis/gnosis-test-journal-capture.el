;;; gnosis-test-journal-capture.el --- Capture from other windows  -*- lexical-binding: t; -*-
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Exercise journal capture and draft recovery from a split workspace.

;;; Code:

(require 'gnosis-test-journal-templates)
(require 'romacs-input)

(ert-deftest gnosis-test-journal-capture-keeps-the-split ()
  "A thought on an untemplated day leaves both panes and their buffers alone."
  (gnosis-test-journal-templates--with-layouts
    (delete-other-windows)
    (split-window-right)
    (let ((windows (window-list))
          (buffers (mapcar #'window-buffer (window-list)))
          notices)
      (cl-letf (((symbol-function 'romacs-input-read-string)
                 (lambda (&rest _) "Mason bees"))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) notices))))
        (call-interactively #'gnosis-journal-capture))
      (should (equal windows (window-list)))
      (should (equal buffers (mapcar #'window-buffer windows)))
      (should (member (format-time-string "Journal %Y-%m-%d (unsaved)") notices))
      (should-not (member "No thoughts journal role; using the date body" notices))
      (let ((entry (gnosis-journal--unique-entry (format-time-string "%Y-%m-%d"))))
        (with-current-buffer (find-buffer-visiting (nth 2 entry))
          (should (string-match-p "Mason bees" (buffer-string)))
          (goto-char (point-min))
          (search-forward "Mason")
          (let ((start (point)))
            (gnosis-journal-capture "Second sighting")
            (should (= (point) start))
            (should (string-match-p "Second sighting" (buffer-string)))))))))

(defun gnosis-test-journal--prompt (action)
  "Run ACTION in a capture prompt with a batch display and event loop."
  (cl-letf (((symbol-function 'romacs-input-active-p) #'always)
            ((symbol-function 'romacs-input-geometry) #'ignore)
            ((symbol-function 'romacs-input--read-fit) (lambda (&rest _) (selected-frame)))
            ((symbol-function 'select-frame-set-input-focus) #'ignore)
            ((symbol-function 'select-window) #'ignore)
            ((symbol-function 'exit-recursive-edit) #'ignore)
            ((symbol-function 'abort-recursive-edit) (lambda () (signal 'quit nil)))
            ((symbol-function 'recursive-edit)
             (lambda ()
               (let ((state (car romacs-input--active-reads)))
                 (cl-letf (((symbol-function 'recursion-depth)
                            (lambda () (1+ (romacs-input--read-depth state)))))
                   (with-current-buffer (romacs-input--read-buffer state)
                     (funcall action state)))))))
    (condition-case nil (gnosis-journal-capture) (quit 'cancelled))))

(ert-deftest gnosis-test-journal-reopens-cancelled-input ()
  "C-g, ESC, a killed anchor and a killed prompt preserve just one draft."
  (gnosis-test-journal-templates--with-layouts
    (dolist (event '(quit escape owner prompt))
      (switch-to-buffer (generate-new-buffer " *journal anchor*"))
      (should (eq 'cancelled
                  (gnosis-test-journal--prompt
                   (lambda (state)
                     (insert "Clover")
                     (pcase event
                       ('quit (romacs-input-quit))
                       ('escape (romacs-input-cancel))
                       ('owner (kill-buffer (romacs-input--read-owner state)))
                       ('prompt (kill-buffer (current-buffer))))
                     (should (romacs-input--read-cancelled state))
                     (romacs-input--handle-cancel (list 'romacs-input-cancel state))))))
      (gnosis-test-journal--prompt
       (lambda (_) (should (equal "Clover" (buffer-string))) (romacs-input-cancel)))
      (gnosis-test-journal--prompt
       (lambda (_) (should (equal "Clover" (buffer-string))) (erase-buffer) (romacs-input-quit)))
      (gnosis-test-journal--prompt
       (lambda (_) (should (zerop (buffer-size))) (romacs-input-cancel))))))

(ert-deftest gnosis-test-journal-nested-capture-keeps-both-drafts ()
  "Two interrupted captures remain independently resumable."
  (gnosis-test-journal-templates--with-layouts
    (gnosis-test-journal--prompt
     (lambda (state)
       (insert "Outer")
       (gnosis-test-journal--prompt
        (lambda (_) (insert "Inner") (romacs-input-quit)))
       (should (romacs-input--read-cancelled state))
       (romacs-input--handle-cancel (list 'romacs-input-cancel state))))
    (dolist (word '("Outer" "Inner"))
      (gnosis-test-journal--prompt
       (lambda (_) (should (equal word (buffer-string))) (romacs-input-submit))))
    (gnosis-test-journal--prompt
     (lambda (_) (should (zerop (buffer-size))) (romacs-input-cancel)))
    (let ((day (gnosis-journal--unique-entry (format-time-string "%Y-%m-%d"))))
      (with-current-buffer (find-buffer-visiting (nth 2 day))
        (should (string-match-p "Outer\n- .* Inner" (buffer-string)))))))

(ert-deftest gnosis-test-journal-refusal-names-recovery ()
  "The read-only error names the intact draft without showing a window."
  (gnosis-test-journal-templates--with-layouts
    (gnosis-journal-date "2001-02-03")
    (let* ((buffer-read-only t)
           (windows (window-list))
           (err (should-error (gnosis-journal-capture "Fragile") :type 'buffer-read-only))
           (draft (cdar gnosis-journal--drafts)))
      (should (equal "Fragile" (with-current-buffer draft (buffer-string))))
      (should (string-search (buffer-name draft) (error-message-string err)))
      (should (equal windows (window-list)))
      (should-not (get-buffer-window draft))
      (kill-buffer draft))))

(ert-deftest gnosis-test-journal-linked-task-end ()
  "A task inserted from elsewhere shows its journal with point after the item."
  (gnosis-test-journal-templates--with-layouts
    (let* ((file (expand-file-name "tasks.org" gnosis-dir))
           (gnosis-journal-todo-files (list file))
           (gnosis-nodes-completing-read-func (lambda (_ choices) (car choices))))
      (gnosis-journal-date (format-time-string "%Y-%m-%d"))
      (goto-char (point-min))
      (switch-to-buffer (get-buffer-create "*Task origin*"))
      (with-temp-file file (insert "* TODO Orchard\n:PROPERTIES:\n:ID: work\n:END:\n"))
      (gnosis-journal-insert-task)
      (should (looking-back "\\[\\[id:work\\]\\[Orchard\\]\\]\n" (point-min))))))

(provide 'gnosis-test-journal-capture)
;;; gnosis-test-journal-capture.el ends here
