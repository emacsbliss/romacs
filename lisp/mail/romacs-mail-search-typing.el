;;; romacs-mail-search-typing.el --- A mail search while it is typed -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; While a search is typed, the window it was asked from shows a list of what is
;; found in place of its buffer, here called its page, and that again in the end.
;; Meanwhile anything can become of these: the window is given another buffer, is
;; dedicated or closed, the list is killed, the page changes.  One value has them
;; all, one function ends it, and only what is still for the search is touched.
;;
;; No list of threads is changed while something is typed over it, a search or a
;; filter, by `s', `E', `/' or `l' alike: what that finds is in the preview, and
;; the list takes it, or is shown again.  It is claimed before the first key,
;; `romacs-mail-search-typing-claim', and freed when that is taken, given up or
;; fails; a preview is claimed from when it is made until it is taken.  A
;; second reading over a claimed list, or a filter set on it, is refused, and a
;; search accepted elsewhere for the same words has a list of its own.
;;
;; What size it takes: that of the field the search was typed in, as last seen
;; in the window, whether or not a preview was shown.  Typed in a prompt, or
;; opened by anything else, a list keeps the size it has.
;;
;; Where the window comes back: on the same mail, by its name, as far from its top;
;; a mail that is gone leaves no other for a command unasked (`romacs-mail-point-keep').
;; Until the search ends its field is in view, whatever was before.
;;
;; What the list shows is not known here (romacs-mail-search.el).

;;; Code:

(require 'cl-lib)
(require 'romacs-desktop-view)
(require 'romacs-list-rows)
(require 'romacs-mail-point)
(require 'romacs-page)
(require 'romacs-pane-header)
(require 'romacs-ui-field-read)

(declare-function romacs-complete-refresh "romacs-complete" (minibuffer))

;;; Whose a list is

(defvar-local romacs-mail-search-typing-over nil
  "What is typed over this list, nil while nothing is: `page' for one a search or
a filter is typed over, and for the preview of that, where it is typed, `field'
or `prompt'.")

(defun romacs-mail-search-typing-refuse ()
  "Signal an error while something is typed over this list."
  (when romacs-mail-search-typing-over (user-error "Finish typing over this list first")))

(defun romacs-mail-search-typing-claim (read)
  "Call READ, which reads a search or a filter over the current buffer, and
return what it does.  A list is the reader's alone meanwhile."
  (if (not (derived-mode-p 'romacs-list-rows-mode)) (funcall read)
    (romacs-mail-search-typing-refuse)
    (let ((list (current-buffer)))
      (unwind-protect (progn (setq romacs-mail-search-typing-over 'page) (funcall read))
        (when (buffer-live-p list) (with-current-buffer list (setq romacs-mail-search-typing-over nil)))))))

(defun romacs-mail-search-typing-free-name (name)
  "NAME, or a new one beside it while something is typed over the list so named."
  (let ((list (get-buffer name)))
    (if (and list (buffer-local-value 'romacs-mail-search-typing-over list)) (generate-new-buffer-name name) name)))

;;; One being typed

(cl-defstruct (romacs-mail-search-typing (:constructor romacs-mail-search-typing--new) (:copier nil))
  "A search being typed."
  (window nil :documentation "The window it was asked from.")
  (page nil :documentation "The buffer that showed.")
  (place nil :documentation "Where WINDOW had PAGE: a function that has it there again.")
  (field nil :documentation "Whether it is typed in the field at the top of PAGE.")
  (preview nil :documentation "The list of what is found, or nil.")
  (size nil :documentation "How many steps larger than the frame's the text of the field is, or nil.")
  (first nil :documentation "What is typed at first of the list it is over, a text, or nil for none of it.")
  (reading nil :documentation "Where it is typed, as `romacs-ui-field-readings' has it, or nil."))

(defvar romacs-mail-search-typing--left nil
  "What the last search left for who shows that search: (LIST . SIZE), the list as
it was typed, or nil or a killed one, and the size of the field or nil.")

(defun romacs-mail-search-typing--place (window)
  "A function that has WINDOW, showing its buffer, this one, again, where it is."
  (cond (romacs-page-mode
         (let ((view (romacs-page-view window)))
           (lambda () (with-current-buffer (window-buffer window) (romacs-page-view-back window view)))))
        (romacs-mail-point-function (romacs-mail-point-keep window))
        ((derived-mode-p 'romacs-list-rows-mode) (romacs-list-rows-keep-place window))
        (t (let ((start (window-start window)) (at (window-point window)))
             (lambda ()
               (set-window-start window start t)
               (set-window-point window at))))))

(defun romacs-mail-search-typing--ours-p (typing)
  "Whether the window of TYPING shows its page or its preview, and not a buffer
that it was given meanwhile."
  (let ((window (romacs-mail-search-typing-window typing)))
    (and (window-live-p window)
         (memq (window-buffer window) (list (romacs-mail-search-typing-page typing) (romacs-mail-search-typing-preview typing))))))

(defun romacs-mail-search-typing--measure (typing)
  "Note how large the field of TYPING is: as the text of what its window shows of
the search, which may have been changed there."
  (when (and (romacs-mail-search-typing-field typing) (romacs-mail-search-typing--ours-p typing))
    (setf (romacs-mail-search-typing-size typing)
          (with-current-buffer (window-buffer (romacs-mail-search-typing-window typing)) (romacs-ui-zoom)))))

(defun romacs-mail-search-typing-show (typing buffer)
  "Have the window of TYPING show BUFFER, its page or its preview, and return
whether that is new there.  A window for something else by now is left alone,
and one dedicated to the page keeps that.  A preview is as large as the page
was, however that was changed since."
  (let ((window (romacs-mail-search-typing-window typing)))
    (when (and (romacs-mail-search-typing--ours-p typing) (buffer-live-p buffer) (not (eq (window-buffer window) buffer)))
      (let ((dedicated (window-dedicated-p window)))
        (when (or (eq buffer (romacs-mail-search-typing-page typing)) (not (eq dedicated t)))
          (romacs-mail-search-typing--measure typing)
          (when (eq buffer (romacs-mail-search-typing-preview typing))
            (romacs-mail-search-typing-resize buffer (romacs-mail-search-typing-size typing)))
          (set-window-dedicated-p window nil)
          (set-window-buffer window buffer)
          (set-window-dedicated-p window dedicated)
          t)))))

(defun romacs-mail-search-typing-refit (typing)
  "Have what is suggested over the window of TYPING, which shows another buffer
now, end between two lines of that."
  (when-let* ((minibuffer (cdr (romacs-mail-search-typing-reading typing))) ((fboundp 'romacs-complete-refresh)))
    (romacs-complete-refresh minibuffer)))

(defun romacs-mail-search-typing-back (typing &optional on)
  "Show the page of TYPING where it was, if its window is still for that.  With
ON, as while it is typed in a field, have that in view."
  (let ((window (romacs-mail-search-typing-window typing)) (page (romacs-mail-search-typing-page typing)))
    (let ((new (romacs-mail-search-typing-show typing page)))
      (when (and (window-live-p window) (eq (window-buffer window) page))
        (funcall (romacs-mail-search-typing-place typing))
        (when (and on (romacs-mail-search-typing-field typing))
          (with-selected-window window (romacs-ui-field-reach))
          (when new (romacs-mail-search-typing-refit typing)))))))

(defun romacs-mail-search-typing-resize (list size)
  "Have LIST, a buffer, in text SIZE steps larger, unless nil, as what it takes
the place of is: with a header line of another height a field over it would
move."
  (when size
    (with-current-buffer list (unless (= size (romacs-ui-zoom)) (text-scale-set size)))))

(defun romacs-mail-search-typing-list (typing mode)
  "The preview of TYPING, typed in this minibuffer: a new one, in MODE, if there
is none, as when it was killed."
  (let ((minibuffer (current-buffer)) (preview (romacs-mail-search-typing-preview typing)))
    (unless (buffer-live-p preview)
      (setq preview (generate-new-buffer "*romacs-mail-search*"))
      (setf (romacs-mail-search-typing-preview typing) preview)
      (with-current-buffer preview
        (funcall mode)
        ;; The window keeps the tab it has till this is taken.
        (setq romacs-pane-header-tab-buffer (romacs-mail-search-typing-page typing)))
      (when (romacs-mail-search-typing-field typing)
        (romacs-ui-field-read-in
         preview (setf (romacs-mail-search-typing-reading typing) (cons (romacs-mail-search-typing-window typing) minibuffer)))))
    preview))

(defun romacs-mail-search-typing--end (typing keep)
  "End TYPING, all of it whatever became of its parts: the window shows the
page, which reads what it was to read meanwhile, and the preview is gone or,
with KEEP, left with the size of the field for who shows the search."
  (let ((inhibit-quit t) (page (romacs-mail-search-typing-page typing)) (preview (romacs-mail-search-typing-preview typing)))
    (romacs-mail-search-typing--measure typing)
    (unwind-protect (romacs-mail-search-typing-back typing)
      (unwind-protect
          (cond (keep (setq romacs-mail-search-typing--left (cons preview (romacs-mail-search-typing-size typing)))
                      (when (buffer-live-p preview) (with-current-buffer preview (setq romacs-pane-header-tab-buffer nil)))
                      (romacs-ui-field-read-in preview (romacs-mail-search-typing-reading typing) t))
                ((buffer-live-p preview) (kill-buffer preview)))
        (when (and (romacs-mail-search-typing-field typing) (buffer-live-p page))
          (with-current-buffer page (romacs-desktop-view-refill)))))))

(defun romacs-mail-search-typing-take ()
  "What the last search left, (LIST . SIZE), or nil.  It is given once."
  (prog1 romacs-mail-search-typing--left
    (setq romacs-mail-search-typing--left nil)))

(defun romacs-mail-search-typing-over-list (list mode)
  "LIST, or this buffer if nil: the one that what was just typed is for.  When
that is gone, or no more in MODE, none has it: signal that, with the preview
ended, whose window may show it still."
  (let ((list (or list (current-buffer))))
    (unless (and (buffer-live-p list) (provided-mode-derived-p (buffer-local-value 'major-mode list) mode))
      (romacs-mail-search-typing--end-left)
      (user-error "The list that was to be filtered is gone: nothing was changed"))
    list))

(defun romacs-mail-search-typing--end-left ()
  "End the preview that the last search left, if nobody took it."
  (when-let* ((left (car (romacs-mail-search-typing-take))) ((buffer-live-p left))) (kill-buffer left)))

(defun romacs-mail-search-typing-read (read)
  "Call READ, which reads a search over the selected window, with that as a
value of this file, and return what it does.  The preview is then kept for
`romacs-mail-search-typing-take', unless READ is quit."
  (romacs-mail-search-typing--end-left)
  (let* ((window (selected-window)) (recipe (and romacs-ui-field-reach-function (romacs-desktop-view-current)))
         (typing (romacs-mail-search-typing--new
                  :window window :page (window-buffer window) :place (romacs-mail-search-typing--place window)))
         (done nil))
    (unwind-protect
        (prog1 (if (not (setf (romacs-mail-search-typing-field typing) (romacs-ui-field-reach))) (funcall read typing)
                 (romacs-mail-search-typing--measure typing)
                 (romacs-desktop-view-hold recipe (lambda () (funcall read typing))))
          (setq done t))
      (romacs-mail-search-typing--end typing done))))

(provide 'romacs-mail-search-typing)
;;; romacs-mail-search-typing.el ends here
