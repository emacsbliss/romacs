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
provider.  Toggle with \\<romacs-complete-map>\\[romacs-complete-toggle-preview].
Playback starts only on request."
  :group 'romacs-complete
  :type 'boolean)

(defvar-local romacs-preview-private nil
  "Non-nil means never show this buffer's contents in a preview.")

(defcustom romacs-complete-private-files
  (rx (or (seq (or string-start "/") (optional "#")
               (or ".authinfo" ".netrc" ".env" ".npmrc" ".pypirc" ".git-credentials" ".pgpass" ".my.cnf"
                   (seq ".aws/" (optional "#") "credentials")
                   (seq ".ssh/" (optional "#") "id_" (* (not (any "/"))))
                   "id_rsa" "id_dsa" "id_ecdsa" "id_ed25519" (seq "id_" (+ (not (any "/"))) "_sk") "identity")
               (or string-end "." "~" "#"))
          (seq "." (or "gpg" "age" "asc" "pem" "key" "p12" "pfx")
               (optional (or "#" "~" (seq ".~" (+ digit) "~"))) string-end)))
  "Files matching this regexp get a heading only, without reading the file."
  :group 'romacs-complete
  :type 'regexp)

(defun romacs-complete--private-file-p (file)
  (and file (string-match-p romacs-complete-private-files file)))

(defvar-local romacs-complete--preview-limit nil "Rows reserved for a two-pane picker.")
(defvar-local romacs-complete--list-columns nil "Width chosen from the opening page.")
(defun romacs-complete--command-keys (names)
  "Keep the bindings of NAMES when the preview gives the documentation."
  (cl-loop for (name prefix suffix) in (read-extended-command--affixation names)
           for key = (text-property-any 0 (length suffix) 'face 'romacs-popup-key suffix)
           collect (list name prefix (if key (substring suffix key) ""))))

(defvar-local romacs-complete--page nil "Last ordinary page beside a preview, without its band.")

(defun romacs-complete--page-lines (start end width inset)
  "Draw only rows START to END not already on the last page."
  (when (< start end)
    (let ((count (- end start)))
      (cddr (romacs-complete--layout (romacs-complete--prepare-rows start count) count nil width inset nil nil)))))

(defun romacs-complete--preview-page (start count width &optional inset)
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
             (key (list width inset romacs-icons-mode romacs-icons-source romacs-icons-ascii romacs-icons-surfaces
                        (and commands (with-current-buffer (window-buffer (minibuffer-selected-window))
                                        (romacs-key-hint-generation)))))
             (old (and (eq (car romacs-complete--page) romacs-complete--candidates)
                       (equal key (cadr romacs-complete--page)) (cddr romacs-complete--page)))
             (end (min (+ start count) romacs-complete--total))
             (first (or (car old) end))
             (low (min end (max start first)))
             (high (min end (max low (+ first (length (cdr old))))))
             (rows (append (romacs-complete--page-lines start low width inset)
                           (take (- high low) (nthcdr (max 0 (- low first)) (cdr old)))
                           (romacs-complete--page-lines high end width inset)))
             (selected (- romacs-complete--index start)))
        (setq romacs-complete--page (cl-list* romacs-complete--candidates key start rows))
        (let* ((lines (copy-sequence rows))
               (current (and (<= 0 selected) (nthcdr selected lines))))
          (when current
            (let ((text (copy-sequence (car current))))
              (add-face-text-property 0 (length text) 'romacs-complete-current 'append text)
              (setcar current text)))
          (cl-list* (and current selected) 0 lines))))))

(defvar romacs-complete--preview-state nil
  "The selection last considered for preview, and where it would fit.")

(defconst romacs-complete--preview-buffer " *romacs-complete-preview*")

(defvar romacs-complete-preview-functions nil
  "Completion categories and their preview providers.
A provider gets the selected name, available columns and lines and a
callback for its snapshot.  It runs in the reader, after a short idle.")

(defvar-local romacs-complete--provider nil)
(defvar romacs-complete--preview-timer nil)
(defvar romacs-complete--preview-job nil)
(defvar romacs-complete--preview-window nil)

(defun romacs-complete--preview-provider ()
  (setq romacs-complete--provider
        (or (romacs-complete--metadata-get 'romacs-complete-preview)
            (alist-get (romacs-complete--metadata-get 'category) romacs-complete-preview-functions))))

(defun romacs-complete--preview-rows (root wide)
  "Allow up to twenty lines beside the preview in ROOT."
  (setq romacs-complete--preview-limit
        (and wide (min 20 (floor (* 0.55 (/ (frame-native-height root) (frame-char-height root))))))))

(defconst romacs-complete--list-inset 1
  "Columns before a row's icon and between the selection and the preview.")

(defun romacs-complete--list-width (columns)
  "Measure one page once.  Keep room for code when COLUMNS permit."
  (or romacs-complete--list-columns
      (let* ((category (romacs-complete--metadata-get 'category))
             (library (memq category '(library-item romacs-link)))
             (extra (pcase category
                      ('command (+ 14 (* 2 romacs-complete--list-inset)))
                      ((or 'library-item 'romacs-link) 26)
                      (_ 6)))
             (longest (cl-loop for i below (min romacs-complete--preview-limit romacs-complete--total)
                               maximize (string-width (aref romacs-complete--candidates i)))))
        (setq romacs-complete--list-columns
              (min (if library (min 66 (- columns 35)) (min (max 38 (- columns 84)) (/ columns 2)))
                   (max (if library 50 34) (+ extra (or longest 0))))))))

(defun romacs-complete--rule-colour ()
  "Match the prompt rule drawn by separate_windows, 15% ink on glass."
  (apply #'format "#%02x%02x%02x"
         (cl-mapcar (lambda (ink glass) (/ (+ (* 3 ink) (* 17 glass) (* 10 257)) (* 20 257)))
                    (color-values (face-foreground 'romacs-complete-name nil t))
                    (color-values (face-background 'romacs-layer-glass nil t)))))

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
        (setq-local face-remapping-alist `((vertical-border (:foreground ,(romacs-complete--rule-colour))))
                    truncate-lines t cursor-type nil mode-line-format nil
                    header-line-format nil buffer-undo-list t
                    buffer-display-table (romacs-layer-make-display-table 0 ?\s 1 ?\s))
        (erase-buffer))
      (set-window-buffer side buffer)
      ;; The layer's rounded selection extends four pixels beyond the text.
      (set-window-margins window 0 romacs-complete--list-inset)
      (set-window-margins side 1 1))))

(defun romacs-complete--image (file type root columns lines)
  "Fit the worker's checked FILE of TYPE within COLUMNS and LINES of ROOT."
  (let ((width (* (1- columns) (frame-char-width root)))
        (height (* (max 1 (1- lines)) (frame-char-height root))))
    (if (eq type 'media)
        (list 'media file width height)
      (create-image file type nil :scale 1 :max-width width
                    :max-height (if (and (eq type 'gif) (> lines 2)) (- height (frame-char-height root)) height)))))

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
  (let ((job romacs-complete--preview-job))
    (setq romacs-complete--preview-state nil romacs-complete--preview-timer nil romacs-complete--preview-job nil)
    (when (and job (not (isolate-future-done-p job))) (isolate-future-cancel job))))

(defun romacs-complete--preview-clear ()
  "Release the preview even if its window has already gone."
  (when (or romacs-complete--preview-state romacs-complete--preview-window)
    (romacs-complete--preview-stop)
    (let ((window romacs-complete--preview-window))
      (setq romacs-complete--preview-window nil)
      (when (window-live-p window)
        (set-window-margins (frame-first-window (window-frame window)) 0 0)
        (delete-window window)))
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
          ((pred stringp)
           (setq-local truncate-lines (not (text-property-any 0 (length content) 'romacs-preview-prose t content))
                       word-wrap t truncate-partial-width-windows nil)
           (unless (romacs-secret-in 0 (length content) content)
             (insert (if truncate-lines
                         (let ((truncate-string-ellipsis "…"))
                           (mapconcat (lambda (line) (romacs-truncate line (nth 2 state)))
                                      (split-string content "\n") "\n"))
                       content))))
          (`(media ,file ,width ,height)
           (insert "\n")
           (romacs-media-preview-insert file width height (romacs-complete--preview-hint)))
          (`(image . ,properties)
           (insert "\n")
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
        (romacs-complete--preview-stop)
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
                         (when doc (romacs-complete-preview-prose doc))))))))

(defun romacs-complete--excerpt-part (at next)
  "Copy visible text between AT and NEXT, replacing display gaps with blanks."
  (unless (or (get-char-property at 'romacs-secret) (get-char-property at 'invisible))
    (let ((display (get-char-property at 'display)))
      (cond
       ((null display)
        (let ((text (buffer-substring-no-properties at next)))
          (when-let* ((face (get-char-property at 'face)))
            (put-text-property 0 (length text) 'face face text))
          text))
       ((and (stringp display) (string-blank-p display)) (make-string (length display) ?\s))
       ((or (memq (car-safe display) '(space margin align-to))
            (eq (car-safe (car-safe display)) 'margin)) " ")))))

(defun romacs-complete--visible-text (at end)
  "Take only visible text with its faces from AT to END."
  (let (parts)
    (while (< at end)
      (let ((next (if (get-char-property at 'display)
                      (next-single-char-property-change at 'display nil end)
                    (next-char-property-change at end))))
        (push (romacs-complete--excerpt-part at next) parts)
        (setq at next)))
    (apply #'concat (nreverse parts))))

(defun romacs-complete--directory-rows (names)
  (mapconcat (lambda (entry) (concat (romacs-icons-for-completion 'file entry) entry)) names "\n"))

(defvar dired-re-dir)

(defun romacs-complete--dired-rows (end)
  "Read Dired's listed names up to END without touching the filesystem."
  (let (names)
    (while (< (point) end)
      (when-let* ((start (text-property-any (point) (line-end-position) 'dired-filename t))
                  (stop (next-single-property-change start 'dired-filename nil (line-end-position)))
                  (name (romacs-complete--visible-text start stop))
                  ((not (string-empty-p name))))
        (push (if (looking-at-p dired-re-dir) (file-name-as-directory name) name) names))
      (forward-line))
    (romacs-complete--directory-rows (nreverse names))))

(defun romacs-complete--excerpt (lines)
  "Copy faces alone from LINES around point, bounded even on a single line."
  (save-excursion
    (save-restriction
      (when (bound-and-true-p romacs-page-mode) (goto-char (point-min)))
      (narrow-to-region (max (point-min) (- (point) 4096)) (min (point-max) (+ (point) 8192)))
      (forward-line (- (/ lines 3)))
      (let ((end (save-excursion (forward-line lines) (point))))
        (if (derived-mode-p 'dired-mode) (romacs-complete--dired-rows end)
          (romacs-complete--visible-text (point) end))))))

(defun romacs-complete-preview-prose (text)
  "Join hard-wrapped prose in TEXT for the pane to wrap at words.
Keep examples, lists, headings, tables and function signatures on their lines."
  (let (fence previous pieces)
    (dolist (line (split-string text "\n"))
      (let* ((marker (string-match-p (rx bos (or "```" "~~~" "#+begin_" "#+end_")) line))
             (plain (not (or fence marker
                             (string-match-p
                              (rx bos (or eos blank "|" ">" "#" ":" "(fn "
                                          (seq (or (+ "*") "-" "+" (seq (+ digit) (any ")."))) blank)
                                          (seq (+ (not blank)) (>= 2 blank))))
                              line)))))
        (when pieces (push (if (and previous plain) " " "\n") pieces))
        (push line pieces)
        (when marker (setq fence (not fence)))
        (setq previous plain)))
    (propertize (apply #'concat (nreverse pieces)) 'romacs-preview-prose t)))

(defun romacs-complete--private-buffer-p ()
  "An indirect buffer shares the privacy of its source."
  (or romacs-preview-private (romacs-decrypted-buffer-p)
      (with-current-buffer (or (buffer-base-buffer) (current-buffer))
        (or romacs-preview-private
            (romacs-complete--private-file-p buffer-file-name)
            (romacs-complete--private-file-p buffer-file-truename)))))

(defconst romacs-complete--preview-modes
  '(("el" . emacs-lisp-mode) ("py" . python-mode) ("c" . c-mode) ("rs" . rust-ts-mode)
    ("org" . org-mode) ("md" . romacs-markdown-mode)))

(defun romacs-complete--buffer-text (lines deliver)
  "Prepare the visible text before sending any of it to a worker."
  (let ((text (romacs-complete--excerpt lines)))
    (if (bound-and-true-p romacs-page-mode)
        (funcall deliver (propertize (string-trim-left text) 'romacs-preview-prose t))
      ;; The visible excerpt is ready even when the worker is cold.
      (funcall deliver text)
      (when (and (rassq major-mode romacs-complete--preview-modes)
                 (not (get-text-property (point) 'fontified))
                 (romacs-complete--short-head-p text))
        (romacs-complete--request 'romacs-complete--colour-head
                                  (list major-mode (substring-no-properties text))
                                  (lambda (result) (when result (funcall deliver result))))))))

(defun romacs-complete--buffer-preview (name width lines deliver)
  "Show a bounded excerpt at point or the saved image, leaving NAME where it is."
  (if-let* ((source (get-buffer name)))
      (with-current-buffer source
        (let ((heading (romacs-complete--preview-heading 'buffer name (format-mode-line mode-name) width))
              (prose (derived-mode-p 'text-mode)))
          (cond
           ((romacs-complete--private-buffer-p) (funcall deliver heading))
           ((and (derived-mode-p 'image-mode) (not (buffer-modified-p))
                 buffer-file-name (not (file-remote-p buffer-file-name))
                 (not (find-file-name-handler buffer-file-name 'insert-file-contents)))
            (romacs-complete--request-file buffer-file-name width lines deliver))
           (t (romacs-complete--buffer-text
               lines (lambda (body)
                       (funcall deliver (concat heading (if prose (romacs-complete-preview-prose body) body)))))))))
    (funcall deliver nil)))

(defvar org-hide-emphasis-markers)

(defun romacs-complete--short-head-p (text)
  (and (<= (length text) 4096) (not (string-match-p ".\\{256\\}" text))))

(defun romacs-complete--colour-head (mode text)
  "In the preview worker, colour only a short, ordinary excerpt."
  (or (and mode (romacs-complete--short-head-p text)
           (ignore-errors
             (with-temp-buffer
               (insert text)
               (let ((inhibit-message t) (message-log-max nil))
                 (delay-mode-hooks (funcall mode))
                 (when (eq mode 'org-mode) (setq-local org-hide-emphasis-markers t))
                 (font-lock-ensure))
               (goto-char (point-min))
               (romacs-complete--excerpt (line-number-at-pos (point-max))))))
      text))

(defun romacs-complete--text-head (file size age lines)
  "Read at most 16 KiB, colouring only the visible lines, in the worker."
  (let ((limit 16384))
    (with-temp-buffer
      (romacs-media-preview-insert-text file limit)
      (let ((binary (search-backward "\0" nil t)))
        (cons (concat (file-size-human-readable size 'si " " "B") " · " age
                      (cond (binary " · Binary") ((> size limit) " · First 16 KiB")))
              (unless binary
                (goto-char (point-min))
                (forward-line lines)
                (let* ((mode (cdr (assoc-string (or (file-name-extension file) "") romacs-complete--preview-modes)))
                       (text (romacs-complete--colour-head mode (buffer-substring-no-properties (point-min) (point)))))
                  (if (string-match-p "\\.\\(txt\\|md\\|org\\|rst\\)\\'" file)
                      (romacs-complete-preview-prose text)
                    text))))))))

(defun romacs-complete--read-head (file lines type limit private)
  "Check FILE and obtain its snapshot in the worker, including for media."
  (let* ((file-name-handler-alist nil) (romacs-complete-private-files private)
         (file (file-truename file)))
    (cond
     ((romacs-complete--private-file-p file) '("Private"))
     ((file-directory-p file)
      (cons 'directory
            (mapcar (lambda (entry) (if (file-directory-p (expand-file-name entry file))
                                         (file-name-as-directory entry) entry))
                    (directory-files file nil directory-files-no-dot-files-regexp nil lines))))
     ((and (file-regular-p file) (file-readable-p file))
      (let* ((attrs (file-attributes file))
             (size (file-attribute-size attrs)))
        (cond
         ((and type (or (eq type 'media) (null limit) (<= size limit))) (cons 'image type))
         (type (list (file-size-human-readable size 'si " " "B")))
         (t (romacs-complete--text-head
             file size (romacs-age (float-time (file-attribute-modification-time attrs)) (float-time)) lines)))))
     (t '("Unavailable")))))

(defun romacs-complete--file-snapshot (file result width lines)
  (if (eq (car result) 'image)
      (romacs-complete--image file (cdr result) (romacs-chrome-root-frame) width lines)
    (let ((dir (eq (car result) 'directory))
          (title (file-name-nondirectory (directory-file-name file))))
      (concat (romacs-complete--preview-heading 'file (if dir (concat title "/") title)
                                               (if dir "Directory" (car result)) width)
              (if dir (romacs-complete--directory-rows (cdr result))
                (cdr result))))))

(defun romacs-complete--request (function args deliver)
  "Run FUNCTION on ARGS in the worker.  Deliver only the latest answer."
  (let* ((request romacs-complete--preview-state)
         (isolate-boot (if (eq isolate-boot 'bare) 'source isolate-boot))
         (job (apply #'isolate-spawn function
                     (append args '(:require (romacs-quantity romacs-complete-preview))))))
    (if (not (eq request romacs-complete--preview-state)) (isolate-future-cancel job)
      (setq romacs-complete--preview-job job)
      (isolate-on-done
       job (lambda (done)
             (when (eq done romacs-complete--preview-job)
               (setq romacs-complete--preview-job nil)
               (funcall deliver (ignore-errors (isolate-await done)))))))))

(defun romacs-complete--request-file (file width lines deliver)
  (let ((type (or (and (romacs-media-preview-file-p file) 'media) (image-supported-file-p file))))
    (romacs-complete--request
     'romacs-complete--read-head
     (list file (max 1 (- lines 2)) type large-file-warning-threshold romacs-complete-private-files)
     (lambda (result)
       (funcall deliver (and result (ignore-errors (romacs-complete--file-snapshot file result width lines))))))))

(defun romacs-complete-preview-file (name width lines deliver)
  "Fetch a local preview of NAME without visiting it."
  (let ((file (unless (or (file-remote-p default-directory) (file-remote-p name))
                (expand-file-name name))))
    (cond
     ((romacs-complete--private-file-p file)
      (funcall deliver (romacs-complete--preview-heading 'file (file-name-nondirectory file) "Private" width)))
     ((or (not file) (find-file-name-handler file 'insert-file-contents)) (funcall deliver nil))
     (t (if-let* ((source (get-file-buffer file)))
            (romacs-complete--buffer-preview (buffer-name source) width lines deliver)
          (romacs-complete--request-file file width lines deliver))))))

(defun romacs-complete--file-name-preview (name width lines deliver)
  "Decode NAME as read by `read-file-name' before previewing it."
  (romacs-complete-preview-file (substitute-in-file-name name) width lines deliver))

(dolist (entry '((command . romacs-complete--command-preview)
                 (buffer . romacs-complete--buffer-preview)
                 (project-buffer . romacs-complete--buffer-preview)
                 (file . romacs-complete--file-name-preview)
                 (project-file . romacs-complete-preview-file)))
  (setf (alist-get (car entry) romacs-complete-preview-functions) (cdr entry)))

(provide 'romacs-complete-preview)
;;; romacs-complete-preview.el ends here
