;;; romacs-buffer-switch-parity-tests.el --- Switch and display actions -*- lexical-binding: t; -*-

(require 'ert)
(require 'romacs-server)
(require 'shell)
(require 'trace)
(require 'ediff-util)
(require 'romacs-gui-command-line)
(require 'romacs-term)
(require 'compile)
(require 'org-agenda)
(require 'romacs-agent-log)
(load "romacs-buffer-switch-tests" nil t)

(ert-deftest romacs-buffer-switch-pop-updates-default ()
  (romacs-buffer-switch-test--with-buffers
    (let ((prior (generate-new-buffer "switch-prior"))
          (alternate (split-window window nil 'below))
          (display-buffer-overriding-action '((display-buffer-reuse-window))))
      (unwind-protect
          (progn
            (set-window-buffer window prior)
            (switch-to-buffer source)
            (set-window-buffer alternate target)
            (set-window-dedicated-p window t)
            (switch-to-buffer target)
            (should (eq (selected-window) alternate))
            (let ((default (if (fboundp 'romacs-buffer-default) source (other-buffer))))
              (should (eq (switch-to-buffer nil) default))))
        (kill-buffer prior)))))

(ert-deftest romacs-buffer-switch-obeys-display-actions ()
  (romacs-buffer-switch-test--with-buffers
    (let ((switch-to-buffer-in-dedicated-window nil)
          (switch-to-buffer-obey-display-actions t)
          (display-buffer-overriding-action '((display-buffer-pop-up-window))))
      (delete-other-windows)
      (set-window-dedicated-p window t)
      (should (eq (call-interactively #'switch-to-buffer) target))
      (should (eq (window-buffer (selected-window)) target))
      (should-not (eq (selected-window) window))
      (should (eq (window-buffer window) source))
      (should (eq (window-dedicated-p window) t)))))

(ert-deftest romacs-buffer-switch-pop-records-like-gnu ()
  (romacs-buffer-switch-test--with-buffers
    (let ((alternate (split-window window nil 'below))
          (display-buffer-overriding-action '((display-buffer-reuse-window))))
      (set-window-buffer alternate target)
      (select-window window)
      (should-not (eq (car (buffer-list)) target))
      (set-window-dedicated-p window t)
      (switch-to-buffer target t)
      (should (eq (selected-window) alternate))
      (should (eq (car (buffer-list)) target)))))

(ert-deftest romacs-buffer-switch-pop-preserves-other-dedicated-windows ()
  (romacs-buffer-switch-test--with-buffers
    (let ((weak-buffer (generate-new-buffer "switch-weak"))
          (alternate (split-window window nil 'below))
          (split-height-threshold 0)
          (split-width-threshold nil))
      (unwind-protect
          (progn
            (set-window-buffer alternate weak-buffer)
            (set-window-dedicated-p alternate 'weak)
            (set-window-dedicated-p window t)
            (switch-to-buffer target)
            (should (eq (window-buffer (selected-window)) target))
            (should (eq (window-buffer alternate) weak-buffer))
            (should (eq (window-dedicated-p alternate) 'weak))
            (should (eq (window-buffer window) source))
            (should (eq (window-dedicated-p window) t)))
        (kill-buffer weak-buffer)))))

(ert-deftest romacs-buffer-switch-keeps-point-when-selection-edits-buffer ()
  (romacs-buffer-switch-test--with-buffers
    (let* ((target (generate-new-buffer "switch-hook-target"))
           (edited nil)
           (buffer-list-update-hook
            (list (lambda ()
                    (when (and (not edited) (eq (window-buffer window) target))
                      (setq edited t)
                      (with-current-buffer target
                        (save-excursion
                          (goto-char (point-min))
                          (insert "prefix"))))))))
      (unwind-protect
          (progn
            (with-current-buffer target
              (insert "abcd")
              (goto-char 3))
            (switch-to-buffer target)
            (should edited)
            (should (eq (char-after) ?c))
            (should (= (window-point window) 9)))
        (kill-buffer target)))))

(ert-deftest romacs-buffer-switch-returns-to-the-windows-own-place ()
  "Two windows leave one buffer at different places: each comes back to its own."
  (romacs-buffer-switch-test--with-buffers
    (let ((target (generate-new-buffer "switch-places"))
          (other (split-window window nil 'below)))
      (unwind-protect
          (progn
            (with-current-buffer target (insert (make-string 40 ?x)))
            (dolist (place `((,window . 5) (,other . 30)))
              (select-window (car place))
              (switch-to-buffer target)
              (goto-char (cdr place)))
            (dolist (each (list window other))
              (select-window each)
              (switch-to-buffer source))
            (dolist (place `((,window . 5) (,other . 30) (,window . 5)))
              (select-window (car place))
              (switch-to-buffer target)
              (should (= (window-point) (point) (cdr place)))))
        (kill-buffer target)))))

(defmacro romacs-buffer-switch-test--left-at-5 (target &rest body)
  "Run BODY with TARGET a buffer this window left at 5, whose point is 30."
  (declare (indent 1))
  `(romacs-buffer-switch-test--with-buffers
     (let ((,target (generate-new-buffer "switch-left")))
       (unwind-protect
           (progn
             (switch-to-buffer ,target)
             (insert (make-string 40 ?x))
             (goto-char 5)
             (switch-to-buffer source)
             (with-current-buffer ,target (goto-char 30))
             ,@body)
         (kill-buffer ,target)))))

(ert-deftest romacs-buffer-switch-global-mark-is-not-the-windows-old-place ()
  "`pop-global-mark' goes to the mark, also from a window that keeps its buffer."
  (dolist (dedicated '(nil t))
    (romacs-buffer-switch-test--left-at-5 target
      (let ((global-mark-ring (list (with-current-buffer target (copy-marker 30))))
            (other (split-window window nil 'below)))
        (when dedicated
          (set-window-buffer other target)
          (set-window-point other 5)
          (set-window-dedicated-p window t))
        (unwind-protect (pop-global-mark)
          (set-window-dedicated-p window nil))
        (should (eq (window-buffer) target))
        (should (= (window-point) (point) 30))))))

(ert-deftest romacs-buffer-switch-goes-to-a-view-s-own-point ()
  "A view is written again while no window shows it: its old places are gone."
  (dolist (mode '(special-mode romacs-term-mode romacs-agent-log-mode compilation-mode org-agenda-mode))
    (romacs-buffer-switch-test--left-at-5 target
      (with-current-buffer target
        (cl-letf (((symbol-function 'run-mode-hooks) #'ignore)) (funcall mode))
        (goto-char 30))
      (switch-to-buffer target)
      (should (equal (list mode (window-point)) (list mode 30))))))

(ert-deftest romacs-buffer-switch-startup-and-client-files-keep-their-line ()
  "What +LINE or a client chose stands, wherever the window last was."
  (romacs-buffer-switch-test--left-at-5 target
    (romacs-gui-loadup--show-buffers (list target) 1)
    (should (= (window-point) 30)))
  (romacs-buffer-switch-test--left-at-5 target
    (cl-letf (((symbol-function 'romacs-server-native-waiting-p) #'always)
              ((symbol-function 'server-done) (lambda (&rest _) (list target nil))))
      (let ((server-clients nil)) (romacs-server--edit #'ignore)))
    (should (= (window-point) 30)))
  (romacs-buffer-switch-test--left-at-5 target
    (let ((server-window nil) (server-raise-frame nil)) (server-switch-buffer target))
    (should (= (window-point) 30))))

(ert-deftest romacs-buffer-switch-goes-where-a-shell-command-put-point ()
  "Shell output returns to its command's place, a user's own buffer to its window's."
  (dolist (case '((nil . 7) ("switch-notes" . 4)))
    (romacs-buffer-switch-test--with-buffers
      (let* ((shell-command-dont-erase-buffer 'end-last-out)
             (target (get-buffer-create (or (car case) shell-command-buffer-name))))
        (unwind-protect
            (progn
              (shell-command "printf abc" (car case))
              (switch-to-buffer target)
              (goto-char (point-max))
              (switch-to-buffer source)
              (shell-command "printf def" (car case))
              (switch-to-buffer target)
              (should (equal (buffer-string) "abcdef"))
              (should (= (window-point) (cdr case))))
          (kill-buffer target)))))
  (with-temp-buffer
    (shell-command-mode)
    (should-not switch-to-buffer-preserve-window-point)))

(ert-deftest romacs-buffer-switch-goes-where-a-command-put-point ()
  "Traces and Ediff's diff choose the place of a buffer not shown."
  (romacs-buffer-switch-test--left-at-5 target
    (let ((trace-buffer target) (noninteractive nil)) (trace--insert "call\n"))
    (switch-to-buffer target)
    (should (= (window-point) (point-max))))
  (romacs-buffer-switch-test--left-at-5 target
    (cl-letf (((symbol-function 'ediff-barf-if-not-control-buffer) #'ignore)
              ((symbol-function 'ediff-compute-custom-diffs-maybe) #'ignore)
              ((symbol-function 'ediff-skip-unsuitable-frames) #'ignore)
              ((symbol-function 'raise-frame) #'ignore))
      (let ((ediff-diff-buffer target) (ediff-custom-diff-buffer nil)
            (ediff-control-frame nil) (ediff-control-window nil))
        (ediff-show-diff-output t)))
    (should (= (window-point) 1))))

;;; romacs-buffer-switch-parity-tests.el ends here
