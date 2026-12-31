;;; romacs-complete-preview.el --- The media a completion prompt chooses, beside it  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; While a file is read, the current candidate shows beside the panel
;; (`romacs-complete-panel') if it is local media and there is room.

;;; Code:

(eval-when-compile
  (require 'subr-x))
(require 'romacs-layer)
(require 'romacs-popup)
(require 'romacs-complete-state)
(require 'romacs-media-preview)
(require 'romacs-key-hint)

(defcustom romacs-complete-file-preview t
  "Show local media beside file completion when space permits.
File readers can bind this while they read a name.  The preview needs
room beside the completion panel.  Playback starts only on request."
  :group 'romacs-complete
  :type 'boolean)

(defvar-local romacs-complete--file-preview nil
  "Whether this minibuffer's reader asked for image previews.")

(defvar romacs-complete--preview-state nil
  "The selection last considered for preview, and where it would fit.")

(defconst romacs-complete--preview-buffer " *romacs-complete-preview*")

(defvar romacs-complete-preview-functions nil
  "Completion categories and their preview providers.
A provider gets the selected name, available columns and lines and a
callback for its snapshot.  It runs in the reader, after a short idle.")

(defvar-local romacs-complete--provider nil)
(defvar romacs-complete--preview-timer nil)
(defvar romacs-complete--preview-window nil)

(defun romacs-complete--preview-width (room column)
  "Total width of a two-pane picker in ROOM pixels, or nil."
  (when (and romacs-complete--file-preview romacs-complete--provider
             (memq romacs-complete-position '(top center))
             (>= room (* 76 column)))
    (min (* 132 column) (- room (* 4 column)))))

(defun romacs-complete--preview-open (frame)
  "Give FRAME a second pane for the lifetime of this reader."
  (unless (window-live-p romacs-complete--preview-window)
    (let* ((window (frame-root-window frame))
           (buffer (get-buffer-create romacs-complete--preview-buffer))
           (side (split-window window (- (round (* 0.45 (window-width window)))) 'right)))
      (setq romacs-complete--preview-window side)
      (set-window-parameter side 'no-other-window t)
      (with-current-buffer buffer
        (setq-local truncate-lines t cursor-type nil mode-line-format nil
                    header-line-format nil buffer-undo-list t)
        (erase-buffer))
      (set-window-buffer side buffer)
      (set-window-margins side 1 1))))

(defun romacs-complete--preview-image (file root columns lines)
  "Make a preview of local FILE within COLUMNS and LINES of ROOT."
  (ignore-error file-error
    (when-let* (((not (file-remote-p file)))
                ((not (find-file-name-handler file 'insert-file-contents)))
                (type (or (and (romacs-media-preview-file-p file) 'media)
                          (image-supported-file-p file)))
                ((file-regular-p file))
                ((file-readable-p file))
                ((or (eq type 'media) (null large-file-warning-threshold)
                     (<= (file-attribute-size (file-attributes (file-truename file)))
                         large-file-warning-threshold))))
      (let ((width (* (1- columns) (frame-char-width root)))
            (height (* lines (frame-char-height root))))
        (if (eq type 'media)
            (list 'media file width height)
          (create-image file type nil :scale 1 :max-width width
                        :max-height (if (eq type 'gif) (- height (frame-char-height root)) height)))))))

(defun romacs-complete--preview-hint ()
  "The key that plays a recording or a GIF."
  (romacs-key-hint "\\<romacs-complete-map>\\[romacs-complete-play-preview] play/pause"))

(defun romacs-complete-play-preview ()
  "Play or pause the selected local recording or GIF beside the prompt."
  (interactive)
  (unless romacs-complete--preview-state (user-error "No file preview"))
  (romacs-media-preview-toggle (get-buffer romacs-complete--preview-buffer)))

(defun romacs-complete--preview-clear ()
  "Release this reader's pane and invalidate its outstanding work."
  (when romacs-complete--preview-timer (cancel-timer romacs-complete--preview-timer))
  (setq romacs-complete--preview-state nil romacs-complete--preview-timer nil)
  (when (window-live-p romacs-complete--preview-window)
    (let ((window romacs-complete--preview-window))
      (setq romacs-complete--preview-window nil)
      (with-current-buffer (window-buffer window)
        (romacs-media-preview-clear)
        (erase-buffer))
      (delete-window window))))

(defun romacs-complete--preview-draw (state content)
  "Draw CONTENT only while STATE is still the active request."
  (when (and (eq state romacs-complete--preview-state)
             (window-live-p romacs-complete--preview-window))
    (with-current-buffer (window-buffer romacs-complete--preview-window)
      (romacs-media-preview-clear)
      (erase-buffer)
      (pcase content
        ((pred stringp) (insert content))
        (`(media ,file ,width ,height)
         (romacs-media-preview-insert file width height (romacs-complete--preview-hint)))
        (`(image . ,properties)
         (romacs-media-preview-image content)
         (when (eq (plist-get properties :type) 'gif)
           (insert "\n" (romacs-complete--preview-hint)))))
      (goto-char (point-min))
      (set-window-start romacs-complete--preview-window (point-min)))))

(defun romacs-complete--preview-start (state)
  "Request STATE's preview in the reader which asked for it."
  (pcase-let ((`(,reader ,name ,width ,lines) state))
    (when (and (eq state romacs-complete--preview-state)
               (active-minibuffer-window) (eq reader (window-buffer (active-minibuffer-window))))
      (setq romacs-complete--preview-timer nil)
      (with-current-buffer reader
        (funcall romacs-complete--provider name width lines
                 (lambda (snapshot) (romacs-complete--preview-draw state snapshot)))))))

(defun romacs-complete--preview (_panel)
  "Follow the current selection after typing has paused."
  (when (and romacs-complete--provider (window-live-p romacs-complete--preview-window))
    (let* ((window romacs-complete--preview-window)
           (state (list (current-buffer) (romacs-complete--candidate)
                        (- (window-body-width window) 2) (window-body-height window))))
      (unless (equal state romacs-complete--preview-state)
        (when romacs-complete--preview-timer (cancel-timer romacs-complete--preview-timer))
        (setq romacs-complete--preview-state state
              romacs-complete--preview-timer
              (run-with-idle-timer 0.09 nil #'romacs-complete--preview-start state))))))

(defun romacs-complete--heading (category name fact width)
  (let* ((icon (and (romacs-icons-p 'completion) (romacs-icons-for-completion category name)))
         (title (romacs-truncate-middle name (max 6 (- width 2 (string-width (or icon "")) (string-width fact))))))
    (concat icon (propertize title 'face 'romacs-popup-title) "  "
            (propertize fact 'face 'romacs-complete-note) "\n\n")))

(defun romacs-complete--command-preview (name width _lines deliver)
  "Read NAME's binding and documentation in the invoking buffer."
  (when-let* ((command (intern-soft name)) ((commandp command))
              (source (minibuffer-selected-window)))
    (with-current-buffer (window-buffer source)
      (let ((doc (documentation command))
            (key (where-is-internal command overriding-local-map t)))
        (funcall deliver
                 (concat (romacs-complete--heading 'command name (if key (key-description key) "") width)
                         (when doc
                           (with-temp-buffer
                             (insert doc)
                             (let ((fill-column width)) (fill-region (point-min) (point-max)))
                             (buffer-string)))))))))

(defun romacs-complete--buffer-preview (name width lines deliver)
  "Copy a bounded excerpt at point, leaving NAME where it is."
  (when-let* ((source (get-buffer name)))
    (with-current-buffer source
      (save-excursion
        (save-restriction
          (narrow-to-region (max (point-min) (- (point) 4096)) (min (point-max) (+ (point) 8192)))
          (let ((line (line-number-at-pos)))
            (forward-line (- (/ lines 3)))
            (funcall deliver
                     (concat (romacs-complete--heading 'buffer name (format "Line %d" line) width)
                             (buffer-substring (point) (progn (forward-line lines) (point)))))))))))

(defun romacs-complete--read-head (file)
  "In a worker, read only the head of local regular FILE."
  (when (and (not (file-remote-p file)) (not (find-file-name-handler file 'insert-file-contents))
             (file-regular-p file) (file-readable-p file))
    (let ((size (file-attribute-size (file-attributes (file-truename file))))
          (limit 16384))
      (with-temp-buffer
        (romacs-media-preview-insert-text file limit)
        (if (search-backward "\0" nil t) (cons "Binary" "")
          (cons (if (> size limit) "First 16 KiB" (file-size-human-readable size))
                (buffer-string)))))))

(defun romacs-complete--file-snapshot (file result width)
  (when result
    (concat (romacs-complete--heading 'file (file-name-nondirectory file) (car result) width)
            (with-temp-buffer
              (insert (cdr result))
              (when (string-suffix-p ".el" file)
                (delay-mode-hooks (emacs-lisp-mode))
                (font-lock-ensure))
              (buffer-string)))))

(defun romacs-complete--file-sample (name width lines deliver)
  "Fetch a local preview of NAME without visiting it."
  (if-let* (((not (file-remote-p default-directory))) ((not (file-remote-p name)))
            (file (expand-file-name (substitute-in-file-name name)))
            ((not (find-file-name-handler file 'insert-file-contents))))
      (if-let* ((image (romacs-complete--preview-image file (romacs-chrome-root-frame) width lines)))
          (funcall deliver image)
        (isolate-on-done
         (let ((isolate-boot (if (eq isolate-boot 'bare) 'source isolate-boot)))
           (isolate-spawn 'romacs-complete--read-head file :require '(romacs-complete-preview)))
         (lambda (done)
           (funcall deliver (romacs-complete--file-snapshot file (isolate-await done) width)))))
    (funcall deliver nil)))

(dolist (entry '((command . romacs-complete--command-preview)
                 (buffer . romacs-complete--buffer-preview)
                 (project-buffer . romacs-complete--buffer-preview)
                 (file . romacs-complete--file-sample)
                 (project-file . romacs-complete--file-sample)))
  (setf (alist-get (car entry) romacs-complete-preview-functions) (cdr entry)))

(provide 'romacs-complete-preview)
;;; romacs-complete-preview.el ends here
