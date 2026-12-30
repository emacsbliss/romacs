;;; romacs-drop.el --- Files another program drops on a pane  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The host names the pane that files are dragged over or let go on, as the
;; screen showed it, and the files (crates/romacs-vm/src/file_drag.rs):
;; (WINDOW PATHS REFUSED), the last two empty until the other program says
;; which files they are.
;;
;; Let go, they are one event, bound to `romacs-drop-files' like any key.  It
;; gives them to the handlers the pane's buffer has for them in
;; `dnd-protocol-alist', in their order, and visits those it has none for:
;; nothing is browsed, sent, moved or inserted as text.  While a question
;; waits for its answer they are no event, for it would take them as one.
;;
;; Meanwhile a label over the pane says what letting go would do there
;; (`romacs--drag-look').  It asks the very handler that would get the files:
;; a function, its symbol's property `romacs-drop-label', called in the pane's
;; buffer with the files in words.

;;; Code:

(eval-when-compile (require 'subr-x))
(declare-function dnd--assign "dnd" (urls))
(declare-function dnd--deliver "dnd" (urls action))
(declare-function dnd-open-local-file "dnd" (uri action))
(declare-function romacs-chrome-root-frame "romacs-chrome" (&optional frame))
(declare-function romacs-layer--toast-width "romacs-layer-text" (string))
(declare-function romacs-layer-anchored-window "romacs-layer" (window root))
(declare-function romacs-layer-notify "romacs-layer" (text &optional kind))
(declare-function romacs-layer-toast-clear "romacs-layer" ())
(declare-function romacs-popup-hide "romacs-popup" (buffer))
(declare-function romacs-popup-kind-p "romacs-popup" (kind buffer))
(declare-function romacs-popup-show "romacs-popup" (kind buffer &rest args))
(declare-function romacs-popup-window-columns "romacs-popup" (kind window))
(declare-function romacs-truncate-middle "romacs-truncate" (name width))
(declare-function url-hexify-string "url-util" (string &optional allowed-chars))

(defvar romacs--drag-files nil
  "The files dragged over a pane the host has `romacs--drag-look' look at.")

;;;; What the files are

(defun romacs-drop--what (paths)
  "PATHS in words: their number, or the name of the only one."
  (pcase paths
    ('nil "files")
    (`(,path) (file-name-nondirectory (directory-file-name path)))
    (_ (format "%d files" (length paths)))))

(defun romacs-drop-names (paths)
  "The first of PATHS by name, and how many more there are."
  (let ((names (mapcar (lambda (path) (romacs-drop--what (list path))) (take 3 paths))) (more (- (length paths) 3)))
    (concat (string-join names ", ") (if (> more 0) (format " and %d more" more) ""))))

(defun romacs-drop--uri (path)
  "The file: URI of PATH, as `dnd-get-local-file-name' decodes it."
  (require 'url-util)
  (concat "file://" (mapconcat #'url-hexify-string (split-string path "/") "/")))

(defun romacs-drop--takes-p (path)
  "Whether PATH is a file or a directory here that can be read.
One that reads as a remote or a quoted file's name is asked nothing."
  (not (or (file-remote-p path) (string-prefix-p "/:" path)
           (not (or (file-regular-p path) (file-directory-p path)))
           (not (file-readable-p path)))))

;;;; Where they go

(defun romacs-drop--pane (window)
  "The pane files on WINDOW are for: the one under it if it is a panel's."
  (require 'romacs-layer)
  (and (windowp window) (romacs-layer-anchored-window window (romacs-chrome-root-frame (window-frame window)))))

(defun romacs-drop--unready (reading)
  "Why no files can be let go now, wherever they are, or nil.
READING is whether the command loop waits for a command's keys."
  (cond ((active-minibuffer-window) "Answer the minibuffer first, then drop the files again")
        ((not (and reading (equal (this-single-command-keys) [])))
         "A command waits for a key: finish it, then drop the files again")))

(defconst romacs-drop--changed "The pane changed before the files came: drop them again"
  "Why files are for no pane after the one they were let go on changed.")

(defun romacs-drop--lost (files)
  "Why FILES, (WINDOW PATHS REFUSED), let go there are for no pane."
  (pcase files
    (`(changed . ,_) romacs-drop--changed)
    (`(,(pred windowp) nil nil) "The files never came: drop them again")
    (_ "Drop files on a pane")))

(defun romacs-drop-event (files time reading)
  "The event of FILES, (WINDOW PATHS REFUSED), let go at TIME, or nil.
Then the user was told why, and all is as it was.  READING is whether the
command loop waits for a command's keys."
  (let* ((unready (romacs-drop--unready reading))
         (pane (and (not unready) (or (nth 1 files) (nth 2 files)) (romacs-drop--pane (car files)))))
    (if pane `(romacs-drop-files (,pane nil (0 . 0) ,time) ,(window-buffer pane) . ,(cdr files))
      (romacs-drop-tell (or unready (romacs-drop--lost files)))
      nil)))

(defun romacs-drop-tell (why)
  "Tell the user WHY files were not taken, beside a prompt that shows."
  (let ((inhibit-message (fboundp 'romacs-layer-notify))) (message "%s" why))
  (when (fboundp 'romacs-layer-notify) (romacs-layer-notify why 'error)))

(defun romacs-drop--give (paths)
  "Give PATHS to the current buffer's handlers of them, and visit any left."
  (require 'dnd)
  (dolist (uri (cdr (dnd--deliver (mapcar #'romacs-drop--uri paths) 'copy)))
    (dnd-open-local-file uri 'copy)))

(defun romacs-drop-files (event)
  "Take the files another program let go on a pane, as EVENT tells.
What the pane's buffer does with files is its own: a chat attaches them,
Dired copies them to its directory.  Any other visits them, in order."
  (interactive "e")
  (pcase-let* ((`(,_ (,window . ,_) ,buffer ,paths ,refused) event)
               (good (seq-filter #'romacs-drop--takes-p paths))
               (bad (append (seq-difference paths good) refused)))
    (romacs-drop--hide)
    ;; Something may have run between the event and its command.
    (unless (and (window-live-p window) (eq (window-buffer window) buffer))
      (user-error "%s" romacs-drop--changed))
    (when good
      (select-window window)
      (romacs-drop--give good))
    (when bad
      (romacs-drop-tell (concat "Not a file on this computer that can be read: " (romacs-drop-names bad))))))

(define-key global-map [romacs-drop-files] #'romacs-drop-files)

;;;; What letting go would do

(put 'dnd-open-local-file 'romacs-drop-label (lambda (what) (concat "Open " what)))

(defun romacs-drop--label (paths)
  "What letting PATHS go on the current buffer does, in words."
  (require 'dnd)
  (pcase-let* ((`(,handler . ,taken) (car (dnd--assign (mapcar #'romacs-drop--uri (or paths '("/"))))))
               (handler (if taken handler 'dnd-open-local-file))
               (label (and (symbolp handler) (get handler 'romacs-drop-label)))
               (what (romacs-drop--what paths)))
    (if label (funcall label what) (format "Drop %s on %s" what (buffer-name)))))

(defun romacs-drop--says (pane paths refused)
  "What the label over PANE says of PATHS and those REFUSED."
  (cond ((active-minibuffer-window) "Answer the minibuffer first")
        ((and refused (null paths)) "Only files on this computer can be dropped")
        (t (with-current-buffer (window-buffer pane) (romacs-drop--label paths)))))

(defconst romacs-drop--buffer " *romacs-drop*" "The label's buffer.")

(defun romacs-drop--show (pane text)
  "Show TEXT at PANE's top, where it hides nothing that is being written."
  (require 'romacs-popup)
  ;; What the last command said is over, as before the next one.
  (unless (romacs-popup-kind-p 'hints romacs-drop--buffer) (romacs-layer-toast-clear))
  (let ((text (romacs-truncate-middle text (max 1 (1- (romacs-popup-window-columns 'hints pane))))))
    (with-current-buffer (get-buffer-create romacs-drop--buffer)
      (setq-local mode-line-format nil header-line-format nil cursor-type nil truncate-lines t buffer-undo-list t)
      (erase-buffer)
      (insert text)
      (goto-char (point-min)))
    ;; All of the pane free below it: as high as it goes.
    (romacs-popup-show 'hints romacs-drop--buffer :anchor `(window-bottom-center ,pane 12 ,(window-pixel-height pane) 12)
                       :columns (1+ (romacs-layer--toast-width text)) :lines 1)))

(defun romacs-drop--hide ()
  "Hide the label, and return non-nil if it showed."
  (when (and (featurep 'romacs-popup) (romacs-popup-kind-p 'hints romacs-drop--buffer))
    (romacs-popup-hide romacs-drop--buffer)
    t))

(defun romacs--drag-look (files)
  "Show what letting FILES go would do, or nothing when it is nil.
They are (WINDOW PATHS REFUSED).  Return non-nil when the screen changed."
  (pcase-let ((`(,window ,paths ,refused) files))
    (if-let* ((pane (romacs-drop--pane window)))
        (romacs-drop--show pane (romacs-drop--says pane paths refused))
      (romacs-drop--hide))))

(provide 'romacs-drop)
;;; romacs-drop.el ends here
