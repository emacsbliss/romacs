;;; romacs-view-keys-tests.el --- Keys of a view  -*- lexical-binding: t; -*-

(require 'ert)
(require 'romacs-mode-menu)
(require 'compile)
(require 'dired)
(require 'help-mode)
(require 'proced)
(require 'replace)

(define-derived-mode romacs-view-keys-test-mode special-mode "View")
(define-derived-mode romacs-view-keys-test-help-mode help-mode "Child"
  (setq-local header-line-format "Columns"))

(ert-deftest romacs-view-keys-automatic-menu ()
  (with-temp-buffer
    (romacs-view-keys-test-mode)
    (let (menu)
      (should (eq (key-binding "?") 'romacs-mode-menu))
      (cl-letf (((symbol-function 'keymap-popup) (lambda (map) (setq menu map))))
        (call-interactively (key-binding "?")))
      (should (keymapp menu))
      (should (eq (lookup-key menu "q") 'quit-window)))
    (should (eq (key-binding "h") 'describe-mode))
    (use-local-map (copy-keymap (current-local-map)))
    (local-set-key "?" #'ignore)
    (should (eq (key-binding "?") 'ignore))))

(ert-deftest romacs-view-keys-respect-local-header ()
  (with-temp-buffer
    (help-mode)
    (should header-line-format)
    (romacs-view-keys-test-help-mode)
    (should (equal header-line-format "Columns"))
    (let ((help-mode-hook (list (lambda () (setq-local header-line-format nil)))))
      (help-mode)
      (should-not header-line-format))
    (let ((saved (default-value 'header-line-format)))
      (unwind-protect
          (progn
            (setq-default header-line-format "Default")
            (help-mode)
            (should (equal header-line-format "Default"))
            (should-not (local-variable-p 'header-line-format)))
        (setq-default header-line-format saved)))))

(ert-deftest romacs-view-keys-room-beside-status ()
  ;; The 18-column tab floor, a full status, and the 40-column cap.
  (should (= (romacs-view-keys--room 29 8 0) 0))
  (should (= (romacs-view-keys--room 30 8 0) 0))
  (should (= (romacs-view-keys--room 31 8 0) 1))
  (should (= (romacs-view-keys--room 60 23 0) 5))
  (should (= (romacs-view-keys--room 60 24 0) 4))
  (should (= (romacs-view-keys--room 60 25 0) 3))
  (should (= (romacs-view-keys--room 100 39 0) 9))
  (should (= (romacs-view-keys--room 100 40 0) 8))
  (should (= (romacs-view-keys--room 100 41 0) 8))
  (should (= (romacs-view-keys--room 85 19 18) 4)))

;; Dired lost its menu key beside a visit's way back, and on a line of
;; its own in a pane narrower than its keys.
(ert-deftest romacs-view-keys-menu-key-stays-in-narrow-panes ()
  (with-temp-buffer
    (dired-mode)
    (let ((width 0) (line 0))
      (cl-letf (((symbol-function 'window-width) (lambda (&rest _) width))
                ((symbol-function 'window-header-line-height) (lambda (&rest _) line))
                ((symbol-function 'mode-line-window-selected-p) #'always))
        (pcase-dolist (`(,columns ,below ,back ,limit)
                       '((65 0 "C-c C-c back  " 20) (41 0 "C-c C-c back  " 10) (32 0 "C-c C-c back  " 10)
                         (65 0 nil 30) (32 25 nil 32) (41 25 "C-c C-c back  " 41)))
          (setq width columns line below)
          (setq-local romacs-pane-header-return back)
          (let ((keys (romacs-view-keys--header)))
            (should (string-suffix-p "? keys" keys))
            (should (<= (string-width keys) limit))
            ;; The way back takes no room from a line of the keys' own.
            (when (= columns 41) (should (eq (> below 0) (and (string-search "rename" keys) t))))))))))

(ert-deftest romacs-view-keys-compile-actions-follow-output ()
  (with-temp-buffer
    (compilation-mode)
    (let ((proc (make-pipe-process :name "build" :buffer (current-buffer)
                                   :sentinel #'ignore :noquery t)))
      (unwind-protect
          (progn
            (should-not (string-search "open" (romacs-view-keys--header)))
            (should (string-search "C-c C-k stop" (romacs-view-keys--header)))
            (compilation-filter proc "main.c:4:2: warning: missing return\n")
            (should (string-search "open" (romacs-view-keys--header))))
        (delete-process proc))
      (should-not (string-search "stop" (romacs-view-keys--header)))
      (should (string-search "again" (romacs-view-keys--header))))))

(ert-deftest romacs-view-keys-grep-needs-a-match-to-edit ()
  (require 'grep)
  (with-temp-buffer
    (grep-mode)
    (should-not (string-search "edit" (romacs-view-keys--header)))
    (let ((inhibit-read-only t))
      (insert "main.c:4:return 0;\n")
      (compilation--ensure-parse (point-max)))
    (should (string-search "edit" (romacs-view-keys--header)))))

(ert-deftest romacs-view-keys-build-keeps-outcome-and-menu ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (compilation-mode)
      (let ((noninteractive nil) (compilation--start-time (float-time)) (width 0))
        (setq compilation-num-errors-found 1 compilation-num-warnings-found 1)
        (compilation-handle-exit 'exit 1 "failed")
        (cl-letf (((symbol-function 'window-width) (lambda (&rest _) width))
                  ((symbol-function 'window-header-line-height) (lambda () 0))
                  ((symbol-function 'mode-line-window-selected-p) #'always))
          (dolist (back '(nil "C-c C-c back  "))
            (setq-local romacs-pane-header-return back)
            (dolist (columns '(40 57 60 72 80 140))
              (setq width columns)
              (let ((status (format-mode-line mode-line-process))
                    (hints (format-mode-line header-line-format)))
                (ert-info ((format "%d columns, return %S" width back))
                  (should (string-suffix-p "? keys" hints))
                  (should (equal status
                                 (cond ((>= columns (if back 100 72)) "failed · 1 error · 1 warning")
                                       ((>= columns (if back 80 57)) "failed · 1 error")
                                       (t "failed"))))
                  (should (eq (and (string-search "again" hints) t) (= columns 140))))))))))))

(ert-deftest romacs-view-keys-compile-fits-beside-status ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (compilation-mode)
      (let ((inhibit-read-only t))
        (insert "main.c:4:2: error: missing return\n")
        (compilation--ensure-parse (point-max)))
      (setq-local mode-line-process "1 error · 1 warning")
      ;; Batch windows have no embedded header.
      (cl-letf (((symbol-function 'window-header-line-height) (lambda () 0)))
        (let* ((noninteractive nil)
               (wide (format-mode-line header-line-format)))
          (split-window-right 60)
          (let ((narrow (format-mode-line header-line-format)))
            (should (string-search "open" wide))
            (should (string-suffix-p "? keys" wide))
            (should (equal narrow "? keys"))
            (should (< (string-width narrow) (string-width wide)))))))))

(ert-deftest romacs-view-keys-registered-commands-have-keys ()
  (dolist (library '(grep ibuffer bookmark flymake romacs-problems-list xref replace debug romacs-services-ui
                     romacs-term-attention romacs-agent-limits-view))
    (require library))
  (should romacs-view-keys--modes)
  (let ((was-on romacs-mode-menu-mode) next-error-last-buffer)
    (unwind-protect
        (progn
          (romacs-mode-menu-mode 1)
          (dolist (entry romacs-view-keys--modes)
            (with-temp-buffer
              (funcall (car entry))
              (dolist (spec (cdr entry))
                (ert-info ((format "%s in %s" (car spec) major-mode))
                  (should (romacs-key-hint-key (car spec))))))))
      (romacs-mode-menu-mode (if was-on 1 -1)))))

(ert-deftest romacs-view-keys-column-menus ()
  (dolist (lib '(romacs-pane-header bookmark flymake romacs-problems-list)) (require lib))
  (dolist (mode '(proced-mode bookmark-bmenu-mode flymake-project-diagnostics-mode))
    (with-temp-buffer
      (funcall mode)
      (run-hook-with-args 'pre-redisplay-functions nil)
      (should romacs-view-keys-first)
      (should (string-search "? keys" romacs-view-keys-help))
      (let* ((map (romacs-mode-menu--target-keymap (romacs-mode-menu--registered-major)))
             (rows (keymap-popup--collect-descriptions map)))
        (should rows)
        ;; An unbound annotation disappears when the popup resolves keys.
        (dolist (entry (keymap-popup--flatten-with-groups rows))
          (should (commandp (plist-get entry :command))))))))

(defun romacs-view-keys-tests--check-failure (log fail)
  (let (menu)
    (unwind-protect
        (cl-letf (((symbol-function 'romacs-mode-menu) (lambda () (setq menu t))))
          (funcall fail)
          (call-interactively (key-binding "?"))
          (should (get-buffer-window log))
          (should-not menu)
          (call-interactively (key-binding "?"))
          (should menu))
      (when (get-buffer log) (kill-buffer log)))))

(ert-deftest romacs-view-keys-dired-shows-new-failures-once ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dired-mode)
      (should (string-search "? keys" (romacs-view-keys--header)))
      (let ((dired-log-buffer (generate-new-buffer-name "*Dired test log*")))
        (romacs-view-keys-tests--check-failure
         dired-log-buffer (lambda () (dired-log-summary "Copy failed" nil)))))))

(ert-deftest romacs-view-keys-proced-shows-new-failures-once ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (proced-mode)
      (let ((proced-log-buffer (generate-new-buffer-name "*Proced test log*")))
        (romacs-view-keys-tests--check-failure
         proced-log-buffer (lambda () (proced-log-summary "TERM" "Permission denied")))))))

(ert-deftest romacs-view-keys-next-error-moves-the-results-box ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "hit one\ngap\nhit two\n")
      (let ((source (current-buffer)) next-error-last-buffer
            (results (generate-new-buffer "*View matches*")))
        (unwind-protect
            (progn
              (occur-1 "hit" 0 (list source) (buffer-name results))
              (with-current-buffer results (romacs-list-select-lines #'line-number-at-pos))
              (next-error 1 t)
              (with-current-buffer results (romacs-list-highlight))
              (should (eq (window-buffer) source))
              (next-error 1)
              (should (= (line-number-at-pos) 3))
              (with-current-buffer results
                (let* ((window (get-buffer-window results))
                       (box (seq-find (lambda (ov) (overlay-get ov 'romacs-block))
                                      (overlays-in (point-min) (point-max)))))
                  (should box)
                  (should (= (line-number-at-pos (overlay-start box))
                             (line-number-at-pos (window-point window)))))))
          (kill-buffer results))))))

(provide 'romacs-view-keys-tests)
;;; romacs-view-keys-tests.el ends here
