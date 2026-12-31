;;; romacs-bloodshot-review.el --- Review Bloodshot frames and settings  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Frame-review buffer for Bloodshot JSON projects, trusted film
;; executables, built .blood examples and demo films.  Step or seek
;; stills, revise film settings and rerender, jump to source, and
;; export stable PNGs or MP4s with readable context.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'romacs-video)
(require 'romacs-key-hint)
(require 'romacs-menu-registry)
(require 'romacs-view-keys)

(declare-function romacs-bloodshot-still "romacs-bloodshot-project" (project frame output &optional done))
(declare-function romacs-bloodshot-render "romacs-bloodshot-project" (project output &optional from to done))
(declare-function romacs-bloodshot-film-still "romacs-bloodshot-film" (film frame output &optional settings done))
(declare-function romacs-bloodshot-film-render "romacs-bloodshot-film" (film output &optional settings done))

(defvar-local romacs-bloodshot-review--state nil
  "State plist owned by a `romacs-bloodshot-review-mode' buffer.")

(defun romacs-bloodshot-review--source-file (source)
  (and (stringp source) (or (string-suffix-p ".json" source t) (string-suffix-p ".blood" source)) source))

(defun romacs-bloodshot-review--classify (source)
  (cond
   ((memq source '(celadon copper_relay)) (cons 'film source))
   ((stringp source)
    (let ((path (romacs-video--source source)))
      (cond ((string-suffix-p ".json" path t) (cons 'project path))
            ((or (string-suffix-p ".blood" path) (file-executable-p path)) (cons 'film path))
            (t (user-error "Choose a .json project, .blood source, executable film or demo: %s" path)))))
   (t (user-error "Choose a .json project, .blood source, executable film or demo: %S" source))))

(defun romacs-bloodshot-review--settings (settings)
  (unless (proper-list-p settings) (user-error "Settings must be an alist of (NAME . VALUE) strings"))
  (let (out)
    (dolist (pair settings (nreverse out))
      (unless (and (consp pair) (stringp (car pair)) (stringp (cdr pair))
                   (not (string-empty-p (car pair))) (not (string-match-p "=" (car pair))))
        (user-error "Setting must be (NAME . VALUE) of strings without '=': %S" pair))
      (setq out (cons (cons (car pair) (cdr pair)) (assoc-delete-all (car pair) out #'equal))))))

(defun romacs-bloodshot-review--buf (&optional buffer)
  (let ((buf (or buffer (current-buffer))))
    (unless (and (buffer-live-p buf)
                 (with-current-buffer buf
                   (and (derived-mode-p 'romacs-bloodshot-review-mode) romacs-bloodshot-review--state)))
      (user-error "Not a Bloodshot review buffer"))
    buf))

(defun romacs-bloodshot-review--cancel-job (st)
  (plist-put st :gen (1+ (plist-get st :gen)))
  (when-let* ((job (plist-get st :job)))
    (plist-put st :job nil)
    (romacs-video-cancel job)))

(defun romacs-bloodshot-review--cleanup ()
  (when-let* ((st romacs-bloodshot-review--state))
    (setq romacs-bloodshot-review--state nil)
    (romacs-bloodshot-review--cancel-job st)
    (let ((dir (plist-get st :temp-dir)) (delete-by-moving-to-trash nil))
      (when (and (stringp dir) (file-directory-p dir))
        (condition-case nil (delete-directory dir t) (file-error nil))))))

(defun romacs-bloodshot-review--image (path)
  (when (and (display-graphic-p) (image-type-available-p 'png) (stringp path) (file-readable-p path))
    (let* ((win (or (get-buffer-window (current-buffer) t) (selected-window)))
           (bw (if (window-live-p win) (window-body-width win t) 800))
           (bh (if (window-live-p win) (window-body-height win t) 600))
           (ch (max 12 (frame-char-height (if (window-live-p win) (window-frame win) (selected-frame))))))
      (create-image path 'png nil :max-width (max 160 (- bw 32))
                    :max-height (max 120 (min (- bh (* 11 ch)) (round (* bh 0.7))))))))

(defun romacs-bloodshot-review--rows (st)
  (let* ((src (plist-get st :source)) (frame (plist-get st :frame))
         (still (plist-get st :still)) (settings (plist-get st :settings)))
    (delq nil
          (list (list "Source" (if (symbolp src) (symbol-name src) src))
                (list "Frame" (concat (number-to-string frame)
                                      (when (and (car still) (/= (car still) frame))
                                        (format " (showing %d)" (car still)))))
                (when (eq (plist-get st :kind) 'film)
                  (list "Settings"
                        (if settings (mapconcat (lambda (p) (concat (car p) "=" (cdr p))) settings ", ") "(default)")
                        (if settings 'match 'shadow)))
                (when (cadr still) (list "Preview" (cadr still) 'shadow))
                (when-let* ((p (plist-get st :exported-png))) (list "Export PNG" p 'success))
                (when-let* ((m (plist-get st :exported-mp4))) (list "Export MP4" m 'success))
                (when-let* ((e (plist-get st :error))) (list "Error" e 'error))))))

(defun romacs-bloodshot-review--redraw ()
  (when-let* ((st romacs-bloodshot-review--state))
    (let* ((inhibit-read-only t) (pos (point)) (src (plist-get st :source))
           (label (if (symbolp src) (symbol-name src) (file-name-nondirectory src)))
           (still (plist-get st :still)) (path (cadr still)) (status (plist-get st :status))
           (img (romacs-bloodshot-review--image path))
           (badge (pcase status ('ready '("ready" . success)) ('loading '("rendering…" . shadow))
                         ('cancelled '("cancelled" . warning)) (_ '("error" . error)))))
      (setq mode-line-process (pcase status ('loading " · rendering…") ('error " · failed") ('cancelled " · cancelled")))
      (with-silent-modifications
        (erase-buffer)
        (insert (propertize (format "Bloodshot Review · %s" label) 'face 'bold)
                "  " (propertize (symbol-name (plist-get st :kind)) 'face 'shadow)
                "  " (propertize (car badge) 'face (cdr badge)) "\n\n")
        (cond (img (insert-image img (format "[Still frame %d]" (car still))) (insert "\n\n"))
              ((and (stringp path) (file-readable-p path))
               (insert (propertize (format "[Still frame %d · %s]" (car still) (file-name-nondirectory path)) 'face 'shadow) "\n\n"))
              ((eq status 'loading) (insert (propertize (format "Rendering frame %d…" (plist-get st :frame)) 'face 'shadow) "\n\n"))
              (t (insert (propertize "No rendered frame yet." 'face 'shadow) "\n\n")))
        (dolist (row (romacs-bloodshot-review--rows st))
          (insert (propertize (format "%-11s" (car row)) 'face 'shadow) " "
                  (if (nth 2 row) (propertize (cadr row) 'face (nth 2 row)) (cadr row)) "\n"))
        (goto-char (min pos (point-max))))
      (force-mode-line-update))))

(defun romacs-bloodshot-review--apply (buf gen frame settings out job)
  (let ((delete-by-moving-to-trash nil))
    (if (not (and (buffer-live-p buf)
                  (with-current-buffer buf
                    (and (derived-mode-p 'romacs-bloodshot-review-mode) romacs-bloodshot-review--state
                         (eql (plist-get romacs-bloodshot-review--state :gen) gen)
                         (let ((cur (plist-get romacs-bloodshot-review--state :job))) (or (null cur) (eq cur job)))))))
        (when (file-exists-p out) (condition-case nil (delete-file out) (file-error nil)))
      (with-current-buffer buf
        (let ((st romacs-bloodshot-review--state))
          (plist-put st :job nil)
          (if (eq (plist-get job :status) 'done)
              (let ((old (cadr (plist-get st :still))) (res (plist-get job :result)))
                (plist-put st :still (cons frame (cons res settings)))
                (plist-put st :status 'ready) (plist-put st :error nil)
                (when (and old (not (equal old res)) (file-exists-p old))
                  (condition-case nil (delete-file old) (file-error nil))))
            (when (file-exists-p out) (condition-case nil (delete-file out) (file-error nil)))
            (plist-put st :status 'error)
            (plist-put st :error (or (plist-get job :error) "Failed to render still")))
          (romacs-bloodshot-review--redraw))))))

(defun romacs-bloodshot-review--call-still (kind src frame out settings cb)
  (if (eq kind 'project)
      (progn (unless (fboundp 'romacs-bloodshot-still) (require 'romacs-bloodshot-project))
             (romacs-bloodshot-still src frame out cb))
    (unless (fboundp 'romacs-bloodshot-film-still) (require 'romacs-bloodshot-film))
    (romacs-bloodshot-film-still src frame out settings cb)))

(defun romacs-bloodshot-review--render ()
  (let* ((buf (current-buffer)) (st romacs-bloodshot-review--state)
         (kind (plist-get st :kind)) (src (plist-get st :source))
         (frame (plist-get st :frame)) (settings (copy-alist (plist-get st :settings))))
    (romacs-bloodshot-review--cancel-job st)
    (let* ((gen (plist-get st :gen))
           (out (expand-file-name (format "still-f%d-g%d.png" frame gen) (plist-get st :temp-dir))))
      (plist-put st :status 'loading) (plist-put st :error nil) (romacs-bloodshot-review--redraw)
      (condition-case err
          (let* ((cb (lambda (j) (romacs-bloodshot-review--apply buf gen frame settings out j)))
                 (job (romacs-bloodshot-review--call-still kind src frame out settings cb)))
            (when (and (eq (plist-get job :status) 'running) (eql (plist-get st :gen) gen))
              (plist-put st :job job))
            job)
        (error (plist-put st :status 'error) (plist-put st :error (error-message-string err))
               (romacs-bloodshot-review--redraw) nil)))))

(put 'romacs-bloodshot-review--render 'romacs-lint-cost '(process . "renders a Bloodshot still asynchronously"))

;;;###autoload
(defun romacs-bloodshot-review-context (&optional buffer)
  "Return a plist of source, frame, settings, displayed still and exports."
  (with-current-buffer (romacs-bloodshot-review--buf buffer)
    (let* ((st romacs-bloodshot-review--state) (still (plist-get st :still)))
      (list :kind (plist-get st :kind) :source (plist-get st :source) :frame (plist-get st :frame)
            :settings (copy-alist (plist-get st :settings)) :status (plist-get st :status)
            :displayed-frame (car still) :displayed-settings (copy-alist (cddr still))
            :still-path (cadr still) :exported-png (plist-get st :exported-png)
            :exported-mp4 (plist-get st :exported-mp4) :error (plist-get st :error) :buffer (current-buffer)))))

(defun romacs-bloodshot-review-seek (frame &optional buffer)
  "Render nonnegative integer FRAME in BUFFER."
  (interactive (list (read-number "Frame: " (plist-get romacs-bloodshot-review--state :frame))) romacs-bloodshot-review-mode)
  (unless (natnump frame) (user-error "Frame must be a nonnegative integer: %S" frame))
  (with-current-buffer (romacs-bloodshot-review--buf buffer)
    (plist-put romacs-bloodshot-review--state :frame frame) (romacs-bloodshot-review--render)))

(defun romacs-bloodshot-review-next-frame (&optional count buffer)
  "Step forward COUNT frames (default 1) in BUFFER."
  (interactive "p" romacs-bloodshot-review-mode)
  (with-current-buffer (romacs-bloodshot-review--buf buffer)
    (romacs-bloodshot-review-seek (max 0 (+ (plist-get romacs-bloodshot-review--state :frame) (or count 1))) (current-buffer))))

(defun romacs-bloodshot-review-previous-frame (&optional count buffer)
  "Step backward COUNT frames (default 1) in BUFFER."
  (interactive "p" romacs-bloodshot-review-mode)
  (romacs-bloodshot-review-next-frame (- (or count 1)) buffer))

(defun romacs-bloodshot-review-refresh (&optional buffer)
  "Rerender the current frame in BUFFER."
  (interactive nil romacs-bloodshot-review-mode)
  (with-current-buffer (romacs-bloodshot-review--buf buffer) (romacs-bloodshot-review--render)))

(defun romacs-bloodshot-review-cancel (&optional buffer)
  "Cancel the active Bloodshot preview job in BUFFER."
  (interactive nil romacs-bloodshot-review-mode)
  (with-current-buffer (romacs-bloodshot-review--buf buffer)
    (romacs-bloodshot-review--cancel-job romacs-bloodshot-review--state)
    (plist-put romacs-bloodshot-review--state :status 'cancelled) (romacs-bloodshot-review--redraw)))

(defun romacs-bloodshot-review-set-setting (name value &optional buffer)
  "Set film parameter NAME to VALUE in BUFFER and rerender (empty resets)."
  (interactive (list (read-string "Film parameter: ") (read-string "Value (empty to reset): ")) romacs-bloodshot-review-mode)
  (unless (and (stringp name) (not (string-empty-p name)) (not (string-match-p "=" name)))
    (user-error "Parameter name must be a nonempty string without '=': %S" name))
  (with-current-buffer (romacs-bloodshot-review--buf buffer)
    (let ((st romacs-bloodshot-review--state))
      (unless (eq (plist-get st :kind) 'film) (user-error "Settings apply only to Bloodshot films"))
      (let ((kept (seq-remove (lambda (p) (equal (car p) name)) (plist-get st :settings))))
        (plist-put st :settings (if (or (null value) (equal value "")) kept
                                  (unless (stringp value) (user-error "Parameter value must be a string: %S" value))
                                  (append kept (list (cons name value))))))
      (romacs-bloodshot-review--render))))

(defun romacs-bloodshot-review--export-done (buf key job done)
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when (and (derived-mode-p 'romacs-bloodshot-review-mode) romacs-bloodshot-review--state)
        (if (eq (plist-get job :status) 'done)
            (progn (plist-put romacs-bloodshot-review--state key (plist-get job :result))
                   (plist-put romacs-bloodshot-review--state :error nil))
          (plist-put romacs-bloodshot-review--state :error (or (plist-get job :error) "Export failed")))
        (romacs-bloodshot-review--redraw))))
  (when done (funcall done job)))

(defun romacs-bloodshot-review-export-png (output &optional buffer done)
  "Export the reviewed frame in BUFFER to a stable new PNG at OUTPUT."
  (interactive (list (read-file-name "Export PNG: " nil nil nil
                                     (format "frame-%d.png" (plist-get romacs-bloodshot-review--state :frame))))
               romacs-bloodshot-review-mode)
  (let ((dest (romacs-video--output (expand-file-name output) ".png")) (buf (romacs-bloodshot-review--buf buffer)))
    (with-current-buffer buf
      (let ((st romacs-bloodshot-review--state))
        (romacs-bloodshot-review--call-still
         (plist-get st :kind) (plist-get st :source) (plist-get st :frame) dest
         (copy-alist (plist-get st :settings))
         (lambda (j) (romacs-bloodshot-review--export-done buf :exported-png j done)))))))

(defun romacs-bloodshot-review-export-mp4 (output &optional from to buffer done)
  "Export BUFFER's source to a new MP4 at OUTPUT (projects accept FROM/TO)."
  (interactive
   (let* ((st romacs-bloodshot-review--state) (proj (eq (plist-get st :kind) 'project))
          (out (read-file-name "Export MP4: " nil nil nil "render.mp4"))
          (from (when (and proj current-prefix-arg) (read-number "First frame: " (plist-get st :frame))))
          (to (when (and proj current-prefix-arg) (read-number "End frame (exclusive): " (1+ from)))))
     (list out from to)) romacs-bloodshot-review-mode)
  (let ((dest (romacs-video--output (expand-file-name output) ".mp4")) (buf (romacs-bloodshot-review--buf buffer)))
    (with-current-buffer buf
      (let* ((st romacs-bloodshot-review--state) (kind (plist-get st :kind))
             (cb (lambda (j) (romacs-bloodshot-review--export-done buf :exported-mp4 j done))))
        (when (and (eq kind 'film) (or from to)) (user-error "Frame range export applies only to projects"))
        (if (eq kind 'project)
            (progn (unless (fboundp 'romacs-bloodshot-render) (require 'romacs-bloodshot-project))
                   (romacs-bloodshot-render (plist-get st :source) dest from to cb))
          (unless (fboundp 'romacs-bloodshot-film-render) (require 'romacs-bloodshot-film))
          (romacs-bloodshot-film-render (plist-get st :source) dest (copy-alist (plist-get st :settings)) cb))))))

(defun romacs-bloodshot-review-open-source (&optional buffer)
  "Visit the editable .json or .blood source of BUFFER in another window."
  (interactive nil romacs-bloodshot-review-mode)
  (with-current-buffer (romacs-bloodshot-review--buf buffer)
    (let ((file (romacs-bloodshot-review--source-file (plist-get romacs-bloodshot-review--state :source))))
      (unless (and file (file-readable-p file)) (user-error "No editable source file for this review"))
      (find-file-other-window file))))

(defvar-keymap romacs-bloodshot-review-mode-map
  :doc "Keymap for `romacs-bloodshot-review-mode'." :parent special-mode-map
  "n" #'romacs-bloodshot-review-next-frame "f" #'romacs-bloodshot-review-next-frame "<right>" #'romacs-bloodshot-review-next-frame
  "p" #'romacs-bloodshot-review-previous-frame "b" #'romacs-bloodshot-review-previous-frame "<left>" #'romacs-bloodshot-review-previous-frame
  "j" #'romacs-bloodshot-review-seek "M-g g" #'romacs-bloodshot-review-seek "s" #'romacs-bloodshot-review-set-setting
  "w" #'romacs-bloodshot-review-export-png "e" #'romacs-bloodshot-review-export-mp4
  "o" #'romacs-bloodshot-review-open-source "g" #'romacs-bloodshot-review-refresh
  "c" #'romacs-bloodshot-review-cancel "?" #'romacs-mode-menu)

(romacs-mode-menu-annotate-default romacs-bloodshot-review-mode-map
  :description "Bloodshot Review" :exit-key "C-g" :group "Frames"
  romacs-bloodshot-review-next-frame "Next frame" romacs-bloodshot-review-previous-frame "Previous frame"
  romacs-bloodshot-review-seek "Seek frame" romacs-bloodshot-review-refresh "Rerender"
  :group ("Film" :if (lambda () (eq (plist-get romacs-bloodshot-review--state :kind) 'film)))
  romacs-bloodshot-review-set-setting "Revise setting"
  :group "Export"
  romacs-bloodshot-review-export-png "Export PNG" romacs-bloodshot-review-export-mp4 "Export MP4"
  romacs-bloodshot-review-open-source ("Open source" :if (lambda () (and (romacs-bloodshot-review--source-file (plist-get romacs-bloodshot-review--state :source)) t)))
  romacs-bloodshot-review-cancel "Cancel" quit-window "Quit")

(define-derived-mode romacs-bloodshot-review-mode special-mode "Bloodshot Review"
  "Major mode for reviewing Bloodshot frames, settings and exports.\n\n\\{romacs-bloodshot-review-mode-map}"
  :interactive nil
  (buffer-disable-undo) (setq-local truncate-lines t cursor-type nil)
  (add-hook 'kill-buffer-hook #'romacs-bloodshot-review--cleanup nil t)
  (add-hook 'change-major-mode-hook #'romacs-bloodshot-review--cleanup nil t))

(romacs-mode-menu-register-default 'romacs-bloodshot-review-mode 'romacs-bloodshot-review-mode-map)
(romacs-view-keys-register-default
 'romacs-bloodshot-review-mode
 '((romacs-bloodshot-review-next-frame . "next") (romacs-bloodshot-review-previous-frame . "prev")
   (romacs-bloodshot-review-seek . "seek") (romacs-bloodshot-review-set-setting . "setting")
   (romacs-bloodshot-review-export-png . "png") (romacs-bloodshot-review-export-mp4 . "mp4")
   (romacs-bloodshot-review-refresh . "rerender")))

;;;###autoload
(defun romacs-bloodshot-review (source &optional frame settings)
  "Review Bloodshot SOURCE at nonnegative FRAME with optional film SETTINGS.
SOURCE is a .json project, trusted film executable, built .blood
example or demo symbol (`celadon' or `copper_relay').  Return buffer."
  (interactive
   (let* ((visited (and buffer-file-name (romacs-bloodshot-review--source-file buffer-file-name)))
          (choices (append (when visited (list visited)) '("celadon" "copper_relay" "File")))
          (pick (completing-read "Review Bloodshot: " choices nil t nil nil (car choices))))
     (list (pcase pick ("celadon" 'celadon) ("copper_relay" 'copper_relay)
                  ("File" (read-file-name "Bloodshot .json, .blood or film: " nil nil t)) (_ pick)))))
  (let* ((pair (romacs-bloodshot-review--classify source)) (kind (car pair)) (canon (cdr pair))
         (target (if (null frame) 0 (if (natnump frame) frame (user-error "Frame must be a nonnegative integer: %S" frame))))
         (norm (romacs-bloodshot-review--settings settings))
         (label (if (symbolp canon) (symbol-name canon) (file-name-nondirectory canon))))
    (when (and (eq kind 'project) norm) (user-error "Settings apply only to Bloodshot films"))
    (let ((buf (or (seq-find (lambda (b)
                               (with-current-buffer b
                                 (and (derived-mode-p 'romacs-bloodshot-review-mode)
                                      (equal (plist-get romacs-bloodshot-review--state :source) canon))))
                             (buffer-list))
                   (generate-new-buffer (format "*Bloodshot Review: %s*" label)))))
      (with-current-buffer buf
        (unless (derived-mode-p 'romacs-bloodshot-review-mode) (romacs-bloodshot-review-mode))
        (if romacs-bloodshot-review--state
            (progn (plist-put romacs-bloodshot-review--state :frame target)
                   (when (or settings (null frame)) (plist-put romacs-bloodshot-review--state :settings norm)))
          (setq romacs-bloodshot-review--state
                (list :kind kind :source canon :frame target :settings norm :status 'loading
                      :gen 0 :job nil :still nil :exported-png nil :exported-mp4 nil :error nil
                      :temp-dir (make-temp-file "romacs-bloodshot-review-" t))))
        (romacs-bloodshot-review--render))
      (pop-to-buffer buf) buf)))

(provide 'romacs-bloodshot-review)
;;; romacs-bloodshot-review.el ends here
