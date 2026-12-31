;;; romacs-complete-preview.el --- Live snapshots inside the completion panel  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The panel reserves its right side at opening.  Readers supply snapshots
;; only after a short idle.  A callback holds the identity of its request.

;;; Code:

(eval-when-compile
  (require 'subr-x))
(require 'romacs-layer)
(require 'romacs-popup)
(require 'romacs-complete-rows)
(require 'romacs-media-preview)
(require 'romacs-key-hint)
(require 'romacs-quantity)
(require 'romacs-icons)

(defcustom romacs-complete-file-preview t
  "Show a preview beside completion rows on wide frames.
The choice applies to files, commands, buffers and other readers with a
provider.  Playback starts only on request."
  :group 'romacs-complete
  :type 'boolean)

(defvar-local romacs-complete--preview-limit nil "Rows reserved for a two-pane picker.")
(defvar-local romacs-complete--list-columns nil "Width chosen from the opening page.")
(defun romacs-complete--command-keys (names)
  "Keep the bindings of NAMES when the preview gives the documentation."
  (cl-loop for (name prefix suffix) in (read-extended-command--affixation names)
           for key = (text-property-any 0 (length suffix) 'face 'romacs-popup-key suffix)
           collect (list name prefix (if key (substring suffix key) ""))))

(defvar-local romacs-complete--page nil "Last ordinary page beside a preview, without its band.")

(defun romacs-complete--page-lines (start end width)
  "Draw only rows START to END not already on the last page."
  (when (< start end)
    (let ((count (- end start)))
      (cddr (romacs-complete--layout (romacs-complete--prepare-rows start count) count nil width nil nil nil)))))

(defun romacs-complete--preview-page (start count width)
  "Reuse the overlap on plain file and command pages.  Other tables may
annotate a whole page at once and must see every name together."
  (let* ((affix (romacs-complete--metadata-get 'affixation-function))
         (commands (eq affix 'read-extended-command--affixation)))
    (when (and (not (romacs-complete--metadata-get 'group-function))
               (or commands (and (not affix) (not (romacs-complete--metadata-get 'annotation-function))
                                 (eq (romacs-complete--metadata-get 'category) 'file))))
      (let* ((romacs-complete--metadata
              (if commands '(metadata (category . command) (affixation-function . romacs-complete--command-keys))
                romacs-complete--metadata))
             (key (list width romacs-icons-mode romacs-icons-source romacs-icons-ascii romacs-icons-surfaces
                        (and commands (with-current-buffer (window-buffer (minibuffer-selected-window))
                                        (romacs-key-hint-generation)))))
             (old (and (eq (car romacs-complete--page) romacs-complete--candidates)
                       (equal key (cadr romacs-complete--page)) (cddr romacs-complete--page)))
             (end (min (+ start count) romacs-complete--total))
             (first (or (car old) end))
             (low (min end (max start first)))
             (high (min end (max low (+ first (length (cdr old))))))
             (rows (append (romacs-complete--page-lines start low width)
                           (take (- high low) (nthcdr (max 0 (- low first)) (cdr old)))
                           (romacs-complete--page-lines high end width)))
             (selected (- romacs-complete--index start)))
        (setq romacs-complete--page (cl-list* romacs-complete--candidates key start rows))
        (cl-list* (and (<= 0 selected) (< selected (length rows)) selected) 0 (copy-sequence rows))))))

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

(defun romacs-complete--preview-provider ()
  (setq romacs-complete--provider
        (or (romacs-complete--metadata-get 'romacs-complete-preview)
            (alist-get (romacs-complete--metadata-get 'category) romacs-complete-preview-functions))))

(defun romacs-complete--preview-rows (root wide)
  "Allow up to twenty lines beside the preview in ROOT."
  (setq romacs-complete--preview-limit
        (and wide (min 20 (floor (* 0.55 (/ (frame-native-height root) (frame-char-height root))))))))

(defun romacs-complete--list-width (columns)
  "Measure one page once.  Keep room for code when COLUMNS permit."
  (or romacs-complete--list-columns
      (let* ((category (romacs-complete--metadata-get 'category))
             (library (memq category '(library-item romacs-link)))
             (extra (pcase category ('command 14) ((or 'library-item 'romacs-link) 26) (_ 6)))
             (longest (cl-loop for i below (min romacs-complete--preview-limit romacs-complete--total)
                               maximize (string-width (aref romacs-complete--candidates i)))))
        (setq romacs-complete--list-columns
              (min (if library 66 (max 38 (- columns 84))) (/ columns 2)
                   (max (if library 50 34) (+ extra (or longest 0))))))))

(defun romacs-complete--preview-open (frame)
  "Give FRAME a second pane for the lifetime of this reader."
  (unless (window-live-p romacs-complete--preview-window)
    (let* ((window (frame-root-window frame))
           (buffer (get-buffer-create romacs-complete--preview-buffer))
           (side (split-window window (min (romacs-complete--list-width (window-width window))
                                           (- (window-width window) 35)) 'right)))
      (setq romacs-complete--preview-window side)
      (set-window-parameter side 'no-other-window t)
      (with-current-buffer buffer
        (setq-local truncate-lines t cursor-type nil mode-line-format nil
                    header-line-format nil buffer-undo-list t
                    buffer-display-table (romacs-layer-make-display-table 0 ?\s 1 ?\s))
        (erase-buffer))
      (set-window-buffer side buffer)
      (set-window-margins side 1 1))))

(defun romacs-complete-preview-image (file root columns lines)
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

(defun romacs-complete--preview-stop ()
  "Invalidate the pending result before releasing a reader or asking a question."
  (when romacs-complete--preview-timer (cancel-timer romacs-complete--preview-timer))
  (setq romacs-complete--preview-state nil romacs-complete--preview-timer nil))

(defun romacs-complete--preview-clear ()
  "Release the preview even if its window has already gone."
  (when (or romacs-complete--preview-state romacs-complete--preview-window)
    (romacs-complete--preview-stop)
    (let ((window romacs-complete--preview-window))
      (setq romacs-complete--preview-window nil)
      (when (window-live-p window) (delete-window window)))
    (when-let* ((buffer (get-buffer romacs-complete--preview-buffer)))
      (with-current-buffer buffer
        (romacs-media-preview-clear)
        (erase-buffer))
      (romacs--release-claim buffer))))

(defun romacs-complete--preview-draw (state content)
  "Draw CONTENT only while STATE is still the active request."
  (when (and (eq state romacs-complete--preview-state)
             (window-live-p romacs-complete--preview-window))
    (with-current-buffer (window-buffer romacs-complete--preview-window)
      (unless (cond ((eq (car-safe content) 'media) (apply #'romacs-media-preview-resize (cdr content)))
                    ((eq (car-safe content) 'image) (romacs-media-preview-refit content)))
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
        (goto-char (point-min)))
      (set-window-start romacs-complete--preview-window (point-min)))))

(defun romacs-complete--preview-start (state)
  "Request STATE's preview in the reader which asked for it."
  (pcase-let ((`(,reader ,name ,width ,lines) state))
    (when (and (eq state romacs-complete--preview-state)
               (active-minibuffer-window) (eq reader (window-buffer (active-minibuffer-window))))
      (setq romacs-complete--preview-timer nil)
      (with-current-buffer reader
        (condition-case err
            (if (string-empty-p name) (romacs-complete--preview-draw state nil)
              (funcall romacs-complete--provider name width lines
                     (lambda (snapshot) (romacs-complete--preview-draw state snapshot))))
          (error (romacs-complete--preview-draw state (error-message-string err))))))))

(defun romacs-complete--preview (_panel)
  "Follow the current selection after typing has paused."
  (when (and romacs-complete--provider (not (romacs-layer-question-reads-p))
             (window-live-p romacs-complete--preview-window))
    (let* ((window romacs-complete--preview-window)
           (state (list (current-buffer) (if romacs-complete--candidates (romacs-complete--candidate) "")
                        (- (window-body-width window) 2) (window-body-height window))))
      (unless (equal state romacs-complete--preview-state)
        (when romacs-complete--preview-timer (cancel-timer romacs-complete--preview-timer))
        (setq romacs-complete--preview-state state
              romacs-complete--preview-timer
              (run-with-idle-timer 0.09 nil #'romacs-complete--preview-start state))))))

(defun romacs-complete--preview-heading (category name fact width)
  (let* ((icon (if (eq category 'command)
                   (romacs-icons-cell (romacs-icons-for-command (intern-soft name)) 'completion)
                 (romacs-icons-for-completion category name)))
         (title (romacs-truncate-middle name (max 6 (- width 2 (string-width (or icon "")) (string-width fact))))))
    (concat icon (propertize title 'face 'romacs-popup-title) "  "
            (propertize fact 'face 'romacs-complete-note) "\n\n")))

(defun romacs-complete--command-preview (name width _lines deliver)
  "Read NAME's binding and documentation in the invoking buffer."
  (funcall deliver
           (when-let* ((command (intern-soft name)) ((commandp command))
                       (source (minibuffer-selected-window)))
             (with-current-buffer (window-buffer source)
               (let ((doc (documentation command))
                     (key (where-is-internal command overriding-local-map t)))
                 (concat (romacs-complete--preview-heading 'command name (if key (key-description key) "") width)
                         (when doc (romacs-complete-preview-prose doc width))))))))

(defun romacs-complete--excerpt (lines)
  "Copy faces alone from LINES around point, bounded even on a single line."
  (save-excursion
    (save-restriction
      (narrow-to-region (max (point-min) (- (point) 4096)) (min (point-max) (+ (point) 8192)))
      (forward-line (- (/ lines 3)))
      (let* ((start (point)) (end (progn (forward-line lines) (point)))
             (text (buffer-substring-no-properties start end)) (at start))
        (while (< at end)
          (let ((next (next-single-property-change at 'face nil end)))
            (when-let* ((face (get-text-property at 'face)))
              (put-text-property (- at start) (- next start) 'face face text))
            (setq at next)))
        text))))

(defun romacs-complete-preview-prose (text width)
  "Wrap TEXT at WIDTH columns for a preview pane."
  (with-temp-buffer
    (insert text)
    (let ((fill-column (max 10 width))) (fill-region (point-min) (point-max)))
    (buffer-string)))

(defun romacs-complete--buffer-preview (name width lines deliver)
  "Copy a bounded excerpt at point, leaving NAME where it is."
  (funcall deliver
           (when-let* ((source (get-buffer name)))
             (with-current-buffer source
               (let ((text (romacs-complete--excerpt lines)))
                 (concat (romacs-complete--preview-heading 'buffer name (format-mode-line mode-name) width)
                         (if (derived-mode-p 'text-mode) (romacs-complete-preview-prose text width) text)))))))

(defun romacs-complete--read-head (file lines)
  "Read local FILE in a worker.  Never open a device, pipe or handler."
  (let ((file-name-handler-alist nil) (limit 16384))
    (cond
     ((file-directory-p file)
      (cons 'directory
            (mapcar (lambda (entry) (if (file-directory-p (expand-file-name entry file))
                                         (file-name-as-directory entry) entry))
                    (directory-files file nil directory-files-no-dot-files-regexp nil lines))))
     ((and (file-regular-p file) (file-readable-p file))
      (let* ((attrs (file-attributes (file-truename file)))
             (size (file-attribute-size attrs))
             (age (romacs-age (float-time (file-attribute-modification-time attrs)) (float-time))))
        (with-temp-buffer
          (romacs-media-preview-insert-text file limit)
          (let ((binary (search-backward "\0" nil t)))
            (cons (concat (file-size-human-readable size 'si " " "B") " · " age
                          (cond (binary " · Binary") ((> size limit) " · First 16 KiB")))
                  (unless binary (buffer-string)))))))
     (t (cons "Unavailable" nil)))))

(defun romacs-complete--file-snapshot (file result width)
  (let* ((dir (eq (car result) 'directory))
         (title (file-name-nondirectory (directory-file-name file)))
         (text (cdr result)))
    (concat (romacs-complete--preview-heading 'file title (if dir "Directory" (car result)) width)
            (cond
             (dir (mapconcat (lambda (entry)
                               (concat (romacs-icons-for-completion 'file entry)
                                       entry))
                             text "\n"))
             ((not text) nil)
             ((string-match-p "\\.\\(txt\\|md\\|org\\|rst\\)\\'" file) (romacs-complete-preview-prose text width))
             (t (with-temp-buffer
                  (insert text)
                  (let ((mode (cdr (assoc-string (or (file-name-extension file) "")
                                                  '(("el" . emacs-lisp-mode) ("py" . python-mode)
                                                    ("c" . c-mode) ("rs" . rust-mode))))))
                    (when (and mode (fboundp mode))
                      (delay-mode-hooks (funcall mode))
                      (font-lock-ensure)))
                  (buffer-string)))))))

(defun romacs-complete-preview-file (name width lines deliver)
  "Fetch a local preview of NAME without visiting it."
  (if-let* (((not (file-remote-p default-directory))) ((not (file-remote-p name)))
            (file (expand-file-name name))
            ((not (find-file-name-handler file 'insert-file-contents))))
      (if-let* ((source (get-file-buffer file)))
          (romacs-complete--buffer-preview (buffer-name source) width lines deliver)
        (if-let* ((image (romacs-complete-preview-image file (romacs-chrome-root-frame) width lines)))
            (funcall deliver image)
        (let ((request romacs-complete--preview-state))
          (isolate-on-done
           (let ((isolate-boot (if (eq isolate-boot 'bare) 'source isolate-boot)))
             (isolate-spawn 'romacs-complete--read-head file (max 1 (- lines 2))
                            :require '(romacs-quantity romacs-complete-preview)))
           (lambda (done)
             (when (eq request romacs-complete--preview-state)
               (condition-case nil
                   (funcall deliver (romacs-complete--file-snapshot file (isolate-await done) width))
                 (error (funcall deliver nil)))))))))
    (funcall deliver nil)))

(dolist (entry '((command . romacs-complete--command-preview)
                 (buffer . romacs-complete--buffer-preview)
                 (project-buffer . romacs-complete--buffer-preview)
                 (file . romacs-complete-preview-file)
                 (project-file . romacs-complete-preview-file)))
  (setf (alist-get (car entry) romacs-complete-preview-functions) (cdr entry)))

(provide 'romacs-complete-preview)
;;; romacs-complete-preview.el ends here
