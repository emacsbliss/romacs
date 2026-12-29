;;; window-tests.el --- Window placement and resizing tests -*- lexical-binding: t -*-

(require 'ert)
(require 'ert-x)
(require 'edebug)
(require 're-builder)
(require 'romacs-display)
(require 'image-dired-tags)
(require 'log-edit)
(require 'romacs-list)
(require 'romacs-surface)
(require 'romacs-markdown-mode)

;; Defects: a child mode keeps its parent's page, or a mode entered in the same
;; buffer the last one's; a hook, a file or the user's default loses to a mode; a
;; mode sets a page that `romacs-page-defaults' does not turn off.
(ert-deftest window-page-defaults-on-file-visits ()
  (let ((romacs-page-defaults t))
    (ert-with-temp-directory dir :suffix "-pages"
      (pcase-dolist (`(,name ,mode ,width . ,local)
                     '(("notes.md" romacs-markdown-mode 100)
                       ("notes.org" org-mode 100)
                       ("code.el" emacs-lisp-mode 120)
                       ("changes.diff" diff-mode 120)
                       ("custom.txt" text-mode 88 88)
                       ("full.txt" text-mode nil nil)))
        (let ((file (expand-file-name name dir)))
          (with-temp-file file
            (when local (insert (format "-*- romacs-measure: %S -*-\n" (car local)))))
          (with-current-buffer (find-file-noselect file)
            (unwind-protect
                (progn
                  (should (eq major-mode mode))
                  (should (equal romacs-measure width))
                  (let ((romacs-page-defaults nil))
                    (normal-mode)
                    (should (equal romacs-measure (car local)))))
              (kill-buffer)))))
      (with-current-buffer (dired-noselect dir)
        (unwind-protect
            (progn
              (should (equal romacs-measure 88))
              (dired-hide-details-mode -1) ; The lines of `ls' are wider.
              (should (equal romacs-measure 120)))
          (kill-buffer))))))

(ert-deftest window-page-defaults-by-mode ()
  (let ((romacs-page-defaults t)
        (modes '((special-mode . 120) (romacs-surface-view-mode) (text-mode . 100) (log-edit-mode)
                 (image-dired-edit-mode) (romacs-list-mode . 120) (edebug-eval-mode) (romacs-markdown-view-mode . 100))))
    (with-temp-buffer
      (pcase-dolist (`(,mode . ,width) modes)
        (funcall mode)
        (should (equal (cons mode romacs-measure) (cons mode width))))
      (let ((special-mode-hook (list (lambda () (setq-local romacs-measure 70)))))
        (romacs-list-mode)
        (should (equal romacs-measure 70)))
      (cl-letf (((default-value 'romacs-measure) 80))
        (pcase-dolist (`(,mode . ,width) modes)
          (funcall mode)
          (should (equal romacs-measure (and width 80))))
        (let ((romacs-page-defaults nil))
          (pcase-dolist (`(,mode) modes)
            (funcall mode)
            (should-not romacs-measure)))))))

(ert-deftest window-re-builder-keeps-full-width-across-syntax-changes ()
  (save-window-excursion
    (let ((romacs-page-defaults t)
          (reb-buffer (generate-new-buffer-name "*RE-Builder*"))
          (reb-re-syntax 'read)
          reb-target-buffer reb-target-window reb-window-config)
      (unwind-protect
          (progn
            (re-builder)
            (should-not romacs-measure)
            (reb-change-syntax 'rx)
            (should (eq major-mode 'reb-lisp-mode))
            (should-not romacs-measure))
        (when (get-buffer reb-buffer) (kill-buffer reb-buffer))))))

(ert-deftest romacs-display-buffer-beside-preserves-work ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let* ((focus (selected-window))
             (work (split-window focus nil 'below))
             (original (window-buffer work))
             (page (romacs-display-buffer-beside (current-buffer) t)))
        (should (window-live-p page))
        (should (eq (window-buffer page) (current-buffer)))
        (should (eq (window-buffer work) original))
        (should (eq (selected-window) focus))
        (should-not (romacs-display-buffer-beside (current-buffer) t))
        (should (= (length (window-list)) 3))))))

(ert-deftest romacs-display-buffer-beside-keeps-focus ()
  (with-temp-buffer
    (let ((buffer (current-buffer)))
      (save-window-excursion
        (delete-other-windows)
        (let* ((focus (selected-window))
               (original (window-buffer focus))
               (beside (split-window focus nil 'below)))
          (should (eq (romacs-display-buffer-beside buffer) beside))
          (should (eq (window-buffer beside) buffer))
          (should (eq (selected-window) focus))
          (should (eq (window-buffer focus) original))
          (should-not (romacs-display-buffer-beside buffer))
          (should (eq (selected-window) focus))
          (should (eq (window-buffer beside) buffer)))))))

(ert-deftest romacs-unsupported-layout-commands-preserve-windows ()
  (save-window-excursion
    (delete-other-windows)
    (split-window-right)
    (split-window-below)
    (let ((windows (window-list))
          (edges (mapcar #'window-pixel-edges (window-list))))
      (dolist (command '(window-layout-transpose rotate-windows rotate-windows-back
                         window-layout-rotate-clockwise window-layout-rotate-anticlockwise
                         window-layout-flip-leftright window-layout-flip-topdown))
        (let ((failure (should-error (call-interactively command))))
          (should (equal windows (window-list)))
          (should (equal edges (mapcar #'window-pixel-edges windows)))
          (should (eq (car failure) 'user-error)))))
    (dolist (key '("t" "o" "r" "f"))
      (should-not (keymap-lookup window-prefix-map key)))))

(ert-deftest romacs-delete-other-windows-preserves-subtree-height ()
  (save-window-excursion
    (delete-other-windows)
    (let* ((window-combination-limit nil)
           (window-combination-resize nil)
           (height (window-pixel-height (frame-root-window)))
           (chat (selected-window))
           (discarded (split-window chat nil 'above))
           (composer (let ((window-combination-limit t))
                       (split-window chat -4 'below)))
           (pair (window-parent chat)))
      (window-make-atom pair)
      (window-preserve-size composer nil t)
      (delete-other-windows chat)
      (should-not (window-live-p discarded))
      (should (eq (frame-root-window) pair))
      (should (= (window-pixel-height pair) height))
      (should (= (window-total-height composer) 4)))))

(ert-deftest romacs-delete-other-windows-expands-fixed-height-subtree ()
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (window-combination-limit nil)
          (window-combination-resize nil))
      (save-window-excursion
        (delete-other-windows)
        (let* ((height (window-pixel-height (frame-root-window)))
               (top (selected-window))
               (discarded (split-window top nil 'above))
               (bottom (let ((window-combination-limit t))
                         (split-window top nil 'below)))
               (pair (window-parent top)))
          (dolist (window (list top bottom))
            (set-window-buffer window buffer))
          (with-current-buffer buffer (setq-local window-size-fixed 'height))
          (window-make-atom pair)
          (window--resize-reset)
          (delete-other-windows top)
          (should-not (window-live-p discarded))
          (should (eq (frame-root-window) pair))
          (should (= (window-pixel-height pair) height))
          (should (= (+ (window-pixel-height top) (window-pixel-height bottom))
                     height))
          (should (= (+ (window-pixel-top top) (window-pixel-height top))
                     (window-pixel-top bottom))))))))

(ert-deftest romacs-delete-other-windows-keeps-protected-side-window ()
  (with-temp-buffer
    (let ((side-buffer (current-buffer))
          (window-combination-limit nil)
          (window-combination-resize nil))
      (save-window-excursion
        (delete-other-windows)
        (let* ((chat (selected-window))
               (side (display-buffer-in-side-window
                      side-buffer '((side . right) (window-width . 12)
                                    (window-parameters
                                     . ((no-delete-other-windows . t))))))
               (main-edges (window-pixel-edges (window-main-window)))
               (side-edges (window-pixel-edges side))
               (discarded-column (split-window chat nil 'right))
               (discarded-row (split-window chat nil 'above))
               (composer (let ((window-combination-limit t))
                           (split-window chat -4 'below)))
               (pair (window-parent chat))
               (detail (split-window chat -12 'right))
               (detail-width (window-pixel-width detail))
               (composer-height (window-pixel-height composer)))
          (window-make-atom pair)
          (window-preserve-size detail t t)
          (window-preserve-size composer nil t)
          (delete-other-windows chat)
          (should-not (window-live-p discarded-column))
          (should-not (window-live-p discarded-row))
          (should (eq (window-main-window) pair))
          (should (equal (window-pixel-edges pair) main-edges))
          (should (equal (window-pixel-edges side) side-edges))
          (should (= (window-pixel-width detail) detail-width))
          (should (= (window-pixel-height composer) composer-height))
          (should (= (+ (window-pixel-width chat) (window-pixel-width detail))
                     (window-pixel-width pair)))
          (should (= (+ (window-pixel-height chat) (window-pixel-height composer))
                     (window-pixel-height pair))))))))

(ert-deftest romacs-window-scroll-functions-sit-for-and-reentry ()
  (with-temp-buffer
    (dotimes (i 120) (insert (format "line %d\n" i)))
    (save-window-excursion
      (delete-other-windows)
      (set-window-buffer nil (current-buffer))
      (let ((noninteractive nil)
            (calls 0)
            (seen-inhibit nil)
            (window-scroll-functions nil))
        (goto-char 1)
        (set-window-start nil 1)
        (redisplay)
        ;; Error in scroll hook must not abort (sit-for 0) or (redisplay).
        (setq window-scroll-functions
              (list (lambda (_w _s) (setq calls (1+ calls)) (error "boom"))))
        (goto-char (point-max))
        (should (sit-for 0))
        (should (= calls 1))
        (goto-char 1)
        (should (redisplay))
        (should (= calls 2))
        ;; Hook calling (redisplay) after moving window-start must not recurse.
        (setq calls 0
              window-scroll-functions
              (list (lambda (w s)
                      (setq calls (1+ calls)
                            seen-inhibit inhibit-redisplay)
                      (set-window-start w (max 1 (1- s)))
                      (redisplay))))
        (goto-char (point-max))
        (should (redisplay))
        (should (= calls 1))
        (should seen-inhibit)))))

(ert-deftest romacs-window-sides-check-rejects-side-main-window ()
  (with-temp-buffer
    (let ((side-buffer (current-buffer)))
      (save-window-excursion
        (delete-other-windows)
        (let* ((main (selected-window))
               (side (display-buffer-in-side-window
                      side-buffer '((side . right)))))
          (should-not (window--sides-check-failed (selected-frame)))
          (should (eq (window-parameter side 'window-side) 'right))
          (let ((err (should-error
                      (let ((ignore-window-parameters t))
                        (delete-window main))
                      :type 'error)))
            (should (string-match-p
                     "Main window of frame .* was marked as side window"
                     (error-message-string err))))
          (should (eq (window-main-window) side))
          (should-not (window-parameter side 'window-side))
          (should (window-live-p (split-window side))))))))

(ert-deftest romacs-window-sides-check-clears-side-after-delete-other-windows ()
  (with-temp-buffer
    (let ((side-buffer (current-buffer)))
      (save-window-excursion
        (delete-other-windows)
        (let ((side (display-buffer-in-side-window
                     side-buffer '((side . bottom)))))
          (let ((err (should-error
                      (let ((ignore-window-parameters t))
                        (delete-other-windows side))
                      :type 'error)))
            (should (string-match-p
                     "Main window of frame .* was marked as side window"
                     (error-message-string err))))
          (should (eq (window-main-window) side))
          (should-not (window-parameter side 'window-side))
          (should (window-live-p (split-window side))))))))

(ert-deftest romacs-tab-bar-move-window-to-tab-rejects-side-only-tab ()
  (require 'tab-bar)
  (with-temp-buffer
    (let ((side-buffer (current-buffer))
          (initial-tabs (copy-tree (funcall tab-bar-tabs-function))))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (let* ((main (selected-window))
                   (side (display-buffer-in-side-window
                          side-buffer '((side . right)))))
              (select-window main)
              (let ((err (should-error (tab-bar-move-window-to-tab)
                                       :type 'error)))
                (should (string-match-p
                         "Main window of frame .* was marked as side window"
                         (error-message-string err))))
              (should (eq (window-main-window) side))
              (should-not (window-parameter side 'window-side))
              (should (window-live-p (split-window side)))))
        (set-frame-parameter nil 'tabs initial-tabs)))))

;;; window-tests.el ends here
