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
(require 'window-x)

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

;; Defects: a command makes new windows for the old ones or loses what they show, turns
;; the wrong way, leaves a tree no later command can use, moves focus from its
;; place in a rotation, or no key reaches it.
(ert-deftest window-layout-keys-move-whole-windows ()
  (save-window-excursion
    (delete-other-windows)
    (let* ((transpose-dedicated-windows t)
           (rotate-windows-change-selected nil)
           (root-size (list (window-pixel-width) (window-pixel-height)))
           (a (selected-window))
           (b (split-window a (floor (car root-size) 3) 'right t))
           (c (split-window b (floor (cadr root-size) 4) 'below t))
           (windows (list a b c))
           (buffers (mapcar (lambda (_) (generate-new-buffer " *layout*")) windows))
           (seen (lambda (window)
                   (list (window-buffer window) (window-point window) (window-start window)
                         (window-parameters window) (window-dedicated-p window) (window-margins window)))))
      (unwind-protect
          (pcase-let ((`(,width ,height) root-size))
            (seq-mapn (lambda (window buffer)
                        (with-current-buffer buffer (dotimes (_ 90) (insert "line\n")))
                        (set-window-buffer window buffer)
                        (set-window-start window 26)
                        (set-window-point window 41)
                        (set-window-margins window 1 2)
                        (set-window-parameter window 'layout-test buffer)
                        (set-window-dedicated-p window 'kept))
                      windows buffers)
            (select-window b)
            (let ((before (mapcar seen windows))
                  (edges (mapcar #'window-pixel-edges windows))
                  (configuration (current-window-configuration))
                  (across (lambda (y) (/ (* y width) height)))
                  (down (lambda (x) (/ (* x height) width))))
              (pcase-dolist
                  (`(,key . ,place)
                   `(("f <left>" . ,(lambda (l top r bottom) (list (- width r) top (- width l) bottom)))
                     ("f <up>" . ,(lambda (l top r bottom) (list l (- height bottom) r (- height top))))
                     ("t" . ,(lambda (l top r bottom)
                               (list (funcall across top) (funcall down l) (funcall across bottom) (funcall down r))))
                     ("r <right>" . ,(lambda (l top r bottom)
                                       (list (- width (funcall across bottom)) (funcall down l)
                                             (- width (funcall across top)) (funcall down r))))
                     ("r <left>" . ,(lambda (l top r bottom)
                                      (list (funcall across top) (- height (funcall down r))
                                            (funcall across bottom) (- height (funcall down l)))))
                     ("o <right>" . (1 2 0))
                     ("o <left>" . (2 0 1))))
                (ert-info (key :prefix "Key: ")
                  (let ((command (keymap-lookup global-map (concat "C-x W " key)))
                        (goal (if (functionp place)
                                  (mapcar (lambda (box) (apply place box)) edges)
                                (mapcar (lambda (n) (nth n edges)) place))))
                    (unless (eq command 'window-layout-transpose)
                      (should (eq command (keymap-lookup (symbol-value (get command 'repeat-map))
                                                         (substring key 2)))))
                    (call-interactively command)
                    (should (seq-set-equal-p (window-list) windows #'eq))
                    (should (eq (selected-window) b))
                    (should (equal (mapcar seen windows) before))
                    (seq-mapn (lambda (window box)
                                (seq-mapn (lambda (edge wanted) (should (<= (abs (- edge wanted)) 2)))
                                          (window-pixel-edges window) box))
                              windows goal)
                    (delete-window a)
                    (should (= (* width height)
                               (apply #'+ (mapcar (lambda (window) (* (window-pixel-width window) (window-pixel-height window)))
                                                  (window-list nil 'never)))))
                    (set-window-configuration configuration)
                    (should (equal (mapcar #'window-pixel-edges windows) edges)))))
              (let ((rotate-windows-change-selected t)) (rotate-windows))
              (should (eq (selected-window) a))))
        (mapc #'kill-buffer buffers)))))

;; Defects: a side window joins the layout, an atomic group comes apart, a fixed or dedicated
;; window changes size, or a refused command has already moved a window.
(ert-deftest window-layout-commands-keep-groups-sides-and-fixed-sizes ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let* ((fixed (selected-window))
             (side (display-buffer-in-side-window (current-buffer) '((side . bottom) (window-height . 4))))
             (edges (lambda () (mapcar #'window-pixel-edges (window-list nil 'never fixed))))
             (sizes (lambda () (mapcar (lambda (window) (list (window-pixel-width window) (window-pixel-height window)))
                                       (window-list nil 'never fixed))))
             (refused (lambda (&rest commands)
                        (dolist (command commands)
                          (let ((before (funcall edges)))
                            (should-error (call-interactively command) :type 'user-error)
                            (should (equal (funcall edges) before)))))))
        (set-window-dedicated-p side nil)
        (let ((current-prefix-arg '(4))) (funcall refused 'window-layout-flip-topdown))
        (let* ((above (split-window fixed nil 'right))
               (side-edges (window-pixel-edges side))
               group)
          (split-window above nil 'below)
          (window-layout-transpose)
          (window-layout-transpose)
          (should (equal (window-pixel-edges side) side-edges))
          (setq group (window-make-atom (window-parent above)))
          (funcall refused 'window-layout-transpose 'window-layout-rotate-clockwise 'rotate-windows)
          (let ((before (seq-sort #'value< (funcall sizes))))
            (with-selected-window fixed
              (set-window-buffer fixed (get-buffer-create " *layout fixed*"))
              (with-current-buffer " *layout fixed*" (setq-local window-size-fixed t)))
            (window-layout-flip-leftright)
            (should (> (window-pixel-left fixed) (window-pixel-left above)))
            (should (equal (seq-sort #'value< (funcall sizes)) before))
            (should (eq (window-atom-root above) group))
            (should (equal (window-pixel-edges side) side-edges)))
          (walk-window-subtree (lambda (window) (set-window-parameter window 'window-atom nil)) group t)
          (funcall refused 'window-layout-transpose 'window-layout-rotate-anticlockwise 'rotate-windows-back)
          (kill-buffer " *layout fixed*")
          (set-window-dedicated-p fixed t)
          (let ((transpose-dedicated-windows nil))
            (funcall refused 'window-layout-transpose 'window-layout-rotate-clockwise 'rotate-windows))
          (window-layout-flip-leftright)
          (should (< (window-pixel-left fixed) (window-pixel-left above))))))))

;; Defect: a window that gains or loses its divider, as it is flipped or a neighbour comes or
;; goes, forgets the width it was told to keep, and the next resize takes it.
(ert-deftest window-preserved-width-outlasts-its-divider ()
  (with-temp-buffer
    (dolist (change '(flip side-window deletion))
      (ert-info ((symbol-name change))
        (save-window-excursion
          (delete-other-windows)
          (let* ((kept (split-window nil -24 'right))
                 (beside (and (eq change 'deletion) (split-window kept -10 'right)))
                 (width (window-pixel-width kept)) (body (window-body-width kept t)))
            (window-preserve-size kept t t)
            (pcase change
              ('flip (window-layout-flip-leftright))
              ('side-window (display-buffer-in-side-window (current-buffer) '((side . right) (window-width . 10))))
              ('deletion (delete-window beside)))
            ;; Unless its divider came or went this tests nothing.
            (should-not (= (window-body-width kept t) body))
            (balance-windows)
            (should (= (window-pixel-width kept) width))
            (window-preserve-size kept t nil)
            (balance-windows)
            (should-not (= (window-pixel-width kept) width))))))))

;; Defect: what is left over as windows are balanced goes to the first of them, though it keeps
;; its width, and ends that.
(ert-deftest window-balancing-gives-a-kept-window-no-remainder ()
  (save-window-excursion
    (delete-other-windows)
    (let* ((kept (selected-window)) (other (split-window kept 25 'right)) (width (window-pixel-width kept)))
      (window-preserve-size kept t t)
      (split-window other nil 'right)
      (let ((room (- (window-pixel-width (frame-root-window)) width)))
        (should (= (% room 2) 1)))
      (dotimes (_ 2)
        (balance-windows)
        (should (= (window-pixel-width kept) width))))))

;; Defect: a window fitted to its text takes from a neighbour that keeps its height, though another
;; has the room.
(ert-deftest window-fitting-spares-a-kept-neighbour ()
  (with-temp-buffer
    (insert "one\ntwo")
    (save-window-excursion
      (delete-other-windows)
      (let* ((window (selected-window)) (last (split-window window -5 'below))
             (kept (split-window window -5 'below)) (height (window-pixel-height kept))
             (room (window-pixel-height last)))
        (set-window-buffer window (current-buffer))
        (window-preserve-size kept nil t)
        (fit-window-to-buffer window)
        (should (> (window-pixel-height last) room))
        (should (= (window-pixel-height kept) height))))))

;; Defect: enlarging a window beside a pair that both keep their width fails, though the check
;; before it said the pair gives way.
(ert-deftest window-enlarging-moves-a-kept-pair ()
  (save-window-excursion
    (delete-other-windows)
    (let* ((left (selected-window)) (right (split-window nil nil 'right))
           (window (split-root-window-right)) (width (window-pixel-width window)))
      (window-preserve-size left t t)
      (window-preserve-size right t t)
      (with-selected-window window (enlarge-window-horizontally 2))
      (should (= (window-pixel-width window) (+ width 2))))))

;; Defects: a width a window keeps stops its height from being fitted to its text, or outlives the
;; buffer it was kept for once the height of the next one is fitted.
(ert-deftest window-fitted-height-leaves-the-width-alone ()
  (with-temp-buffer
    (insert "one\ntwo\nthree")
    (dolist (replaced '(nil t))
      (ert-info ((if replaced "another buffer" "its buffer"))
        (save-window-excursion
          (delete-other-windows)
          (let* ((window (split-window nil -24 'right)) (width (window-pixel-width window)))
            (split-window window nil 'below)
            (unless replaced (set-window-buffer window (current-buffer)))
            (window-preserve-size window t t)
            (set-window-buffer window (current-buffer))
            (let ((height (window-pixel-height window)))
              (fit-window-to-buffer window)
              (should (< (window-pixel-height window) height)))
            (balance-windows)
            (should (eq (= (window-pixel-width window) width) (not replaced)))))))))

;; Defects: a combination turned onto its parent's axis dissolves with the window beside it,
;; here into the side window's level, or a flip drops the limit of a protected group.
(ert-deftest window-layout-commands-keep-combinations-from-merging ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let* ((a (selected-window))
             (side (display-buffer-in-side-window (current-buffer) '((side . left) (window-width . 10))))
             (b (split-window a nil 'right))
             (c (split-window b nil 'below)))
        (with-selected-window b
          (let ((current-prefix-arg '(4))) (call-interactively #'window-layout-transpose)))
        (should (window-combined-p b t))
        (delete-window a)
        (should (eq (window-main-window) (window-parent b)))
        (should (eq (window-parent b) (window-parent c)))
        (window-layout-transpose)
        (should (window-combined-p b))
        (delete-window side))
      (delete-other-windows)
      (let* ((b (split-window nil nil 'below))
             (c (split-window b nil 'right))
             (d (let ((window-combination-limit t)) (split-window c nil 'below))))
        (window-layout-flip-topdown)
        (delete-window b)
        (should (= (window-child-count (window-parent c)) 2))
        (should (eq (window-next-sibling d) c))))))

;; Defect: sizes rounded down each time creep, until the first window of an uneven layout is gone.
(ert-deftest window-layout-commands-settle-however-often-they-turn ()
  (let* ((frame (romacs--create-frame `((parent-frame . ,(selected-frame)) (width . 81) (height . 25))))
         (a (frame-selected-window frame))
         (b (split-window a 41 'right))
         (c (split-window b 7 'below))
         (d (let ((window-combination-limit t)) (split-window c 17 'right)))
         (e (split-window d 5 'below))
         (edges (lambda () (mapcar #'window-pixel-edges (list a b c d e))))
         (first (funcall edges)))
    (unwind-protect
        (pcase-dolist (`(,command . ,round) '((window-layout-transpose . 2) (window-layout-rotate-clockwise . 4)
                                              (window-layout-rotate-anticlockwise . 4)))
          (ert-info ((symbol-name command))
            (cl-flet ((turn () (dotimes (_ round) (funcall command (window-main-window frame))) (funcall edges)))
              (let ((settled (turn)))
                (dotimes (_ 100) (should (equal (turn) settled)))
                (seq-mapn (lambda (now before) (seq-mapn (lambda (x y) (should (<= (abs (- x y)) 3))) now before))
                          settled first)))))
      (delete-frame frame))))

;; Defect: a layout command works on the selected frame's windows instead of its argument's.
(ert-deftest window-layout-commands-reach-an-unselected-frame ()
  (let* ((window (selected-window))
         (frame (romacs--create-frame `((parent-frame . ,(selected-frame)) (width . 80) (height . 30))))
         (a (frame-selected-window frame))
         (b (split-window a nil 'right)))
    (unwind-protect
        (progn
          (rotate-windows (window-main-window frame))
          (should (< (window-pixel-left b) (window-pixel-left a)))
          (should (eq (frame-selected-window frame) b))
          (should (eq (selected-window) window)))
      (delete-frame frame))))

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
