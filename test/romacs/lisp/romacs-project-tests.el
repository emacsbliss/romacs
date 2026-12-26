;;; romacs-project-tests.el --- Project commands in a worker -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'cl-lib)
(require 'project)
(require 'isolate)
(require 'xref)
(require 'vc-git)
(require 'romacs-project)

(defmacro romacs-project-tests--with-repo (&rest body)
  "BODY in a repository of a.txt (needle) and b.txt (Needle), both
committed, and new.txt and skip.log, not."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "romacs-project-" t))))
          (default-directory root) (project-list-file (expand-file-name ".projects" root))
          (romacs-project-inline-threshold 0) (before (buffer-list)))
     (unwind-protect
         (save-window-excursion
           (cl-loop for (file text) in '(("a.txt" "needle\n") ("b.txt" "Needle\n"))
                    do (write-region text nil file nil 'silent))
           (dolist (args '(("init" "-q") ("add" "a.txt" "b.txt")
                           ("-c" "user.name=t" "-c" "user.email=t@t" "-c" "commit.gpgsign=false" "commit" "-qm" "one")))
             (should (zerop (apply #'call-process "git" nil nil nil args))))
           (write-region "needle\n" nil "new.txt" nil 'silent)
           (write-region "needle\n" nil "skip.log" nil 'silent)
           ,@body)
       (mapc #'kill-buffer (seq-remove (lambda (b) (memq b before)) (buffer-list)))
       (delete-directory root t))))

(ert-deftest romacs-project-worker-goes-by-the-sessions-settings ()
  (romacs-project-tests--with-repo
    (let ((project (project-current t)) (isolate-boot 'source) (isolate-zygotes nil) (romacs-project-isolate 'source)
          (project-vc-ignores '("*.log")) (project-vc-include-untracked nil) (case-fold-search nil))
      (unwind-protect
          (cl-letf (((symbol-function 'romacs-project--warm) #'ignore))
            (let ((found (thaw (isolate-await (romacs-project--spawn
                                               project (isolate-warm (romacs-project--features project))
                                               romacs-project--matches-job "needle" project)
                                              60))))
              (should (equal (mapcar (lambda (m) (file-name-nondirectory (xref-location-group (xref-item-location m)))) found)
                             '("a.txt"))))
            ;; Of a type the worker has no methods for: none is asked.
            (should-not (romacs-project--isolate-available-p (cons 'mine root))))
        (isolate-kill-all)))))

(defmacro romacs-project-tests--with-worker (&rest body)
  "BODY where a worker stands ready and answers when `answer' is called."
  (declare (indent 0))
  `(let* ((answer nil) (isolate-boot 'world) (isolate-world t) (romacs-project-isolate t))
     (cl-letf (((symbol-function 'isolate-idle-worker) (lambda (&rest _) 'worker))
               ((symbol-function 'isolate-warm) #'ignore)
               ((symbol-function 'isolate-spawn) (lambda (&rest _) (make-vector 8 'done)))
               ((symbol-function 'isolate-await) (lambda (&rest _) (freeze (list (expand-file-name "a.txt" root)))))
               ((symbol-function 'isolate-on-done)
                (lambda (future callback) (setq answer (lambda () (funcall callback future))) future)))
       ,@body)))

;; `C-x 4 p f' ends its display action when the command returns.
(ert-deftest romacs-project-find-file-keeps-the-window-asked-for ()
  (romacs-project-tests--with-repo
    (romacs-project-tests--with-worker
      (let ((project-read-file-name-function (lambda (&rest _) (expand-file-name "a.txt" root)))
            (display-buffer-overriding-action '((display-buffer-pop-up-window) (inhibit-same-window . t)))
            (switch-to-buffer-obey-display-actions t)
            (window (selected-window)))
        (delete-other-windows)
        (project-find-file)
        (should (equal (buffer-file-name (window-buffer (selected-window))) (expand-file-name "a.txt" root)))
        (should-not (eq (selected-window) window))))))

(ert-deftest romacs-project-find-file-waits-for-an-open-prompt ()
  (romacs-project-tests--with-repo
    (romacs-project-tests--with-worker
      (let* ((events nil)
             (project-read-file-name-function
              (lambda (&rest _) (push 'asked events) (expand-file-name "a.txt" root)))
             (map (define-keymap :parent minibuffer-local-map
                    "<f6>" (lambda () (interactive) (funcall answer) (push 'answered events))))
             (old (global-key-binding [f5]))
             (deadline (+ (float-time) 5)))
        (project-find-file)
        (unwind-protect
            (progn
              (global-set-key [f5] (lambda () (interactive) (push (read-from-minibuffer "Other: " nil map) events)))
              (execute-kbd-macro (kbd "<f5> h <f6> i RET")))
          (global-set-key [f5] old))
        (while (and (not (memq 'asked events)) (< (float-time) deadline)) (accept-process-output nil 0.02))
        (should (equal (nreverse events) '(answered "hi" asked)))))))
