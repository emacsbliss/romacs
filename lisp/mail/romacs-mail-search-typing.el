;;; romacs-mail-search-typing.el --- A mail search while it is typed -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; While a search is typed, the window it was asked from shows a list of what is
;; found in place of its buffer, here called its page, and that again in the end.
;; Meanwhile anything can become of these: the window is given another buffer, is
;; dedicated or closed, the list is killed, the page changes.  One value has them
;; all, one function ends it, and only what is still for the search is touched.
;;
;; What the list shows is not known here (romacs-mail-search.el).

;;; Code:

(require 'cl-lib)
(require 'romacs-desktop-view)
(require 'romacs-page)
(require 'romacs-ui-field-read)

(cl-defstruct (romacs-mail-search-typing (:constructor romacs-mail-search-typing--new) (:copier nil))
  "A search being typed."
  (window nil :documentation "The window it was asked from.")
  (page nil :documentation "The buffer that showed.")
  (place nil :documentation "Where WINDOW had PAGE: a function that has it there again.")
  (field nil :documentation "Whether it is typed in the field at the top of PAGE.")
  (preview nil :documentation "The list of what is found, or nil.")
  (reading nil :documentation "Where it is typed, as `romacs-ui-field-readings' has it, or nil."))

(defvar romacs-mail-search-typing-kept nil
  "The list the last search left as it was typed, for who shows that search.")

(defvar romacs-mail-search-typing--size nil
  "The steps the text of that list is larger, if it was typed in a field.")

(defun romacs-mail-search-typing--place (window)
  "A function that has WINDOW, showing its buffer, this one, again, where it is."
  (if romacs-page-mode
      (let ((view (romacs-page-view window)))
        (lambda () (with-current-buffer (window-buffer window) (romacs-page-view-back window view))))
    (let ((start (window-start window)) (at (window-point window)))
      (lambda ()
        (set-window-start window start t)
        (set-window-point window at)))))

(defun romacs-mail-search-typing--ours-p (typing)
  "Whether the window of TYPING shows its page or its preview, and not a buffer
that it was given meanwhile."
  (let ((window (romacs-mail-search-typing-window typing)))
    (and (window-live-p window)
         (memq (window-buffer window) (list (romacs-mail-search-typing-page typing) (romacs-mail-search-typing-preview typing))))))

(defun romacs-mail-search-typing-show (typing buffer)
  "Have the window of TYPING show BUFFER, its page or its preview, and return
whether that is new there.  A window for something else by now is left alone,
and one dedicated to the page keeps that."
  (let ((window (romacs-mail-search-typing-window typing)))
    (when (and (romacs-mail-search-typing--ours-p typing) (buffer-live-p buffer) (not (eq (window-buffer window) buffer)))
      (let ((dedicated (window-dedicated-p window)))
        (when (or (eq buffer (romacs-mail-search-typing-page typing)) (not (eq dedicated t)))
          (set-window-dedicated-p window nil)
          (set-window-buffer window buffer)
          (set-window-dedicated-p window dedicated)
          t)))))

(defun romacs-mail-search-typing-back (typing)
  "Show the page of TYPING where it was, if its window is still for that."
  (let ((window (romacs-mail-search-typing-window typing)) (page (romacs-mail-search-typing-page typing)))
    (romacs-mail-search-typing-show typing page)
    (when (and (window-live-p window) (eq (window-buffer window) page))
      (funcall (romacs-mail-search-typing-place typing)))))

(defun romacs-mail-search-typing--zoom (buffer)
  "The steps the text of BUFFER is larger, none if that is gone."
  (if (buffer-live-p buffer) (with-current-buffer buffer (romacs-ui-zoom)) 0))

(defun romacs-mail-search-typing-size ()
  "The steps the text of the list the last search left is larger, for the one
that is shown for it; nil if that is to have its own size."
  (and (buffer-live-p romacs-mail-search-typing-kept) romacs-mail-search-typing--size))

(defun romacs-mail-search-typing-resize (list zoom)
  "Have LIST, a buffer, in text ZOOM steps larger, unless nil, as what it takes
the place of is: with a header line of another height a field over it would
move."
  (unless (memql zoom (list nil (romacs-mail-search-typing--zoom list)))
    (with-current-buffer list (text-scale-set zoom))))

(defun romacs-mail-search-typing-list (typing mode)
  "The preview of TYPING, typed in this minibuffer: a new one, in MODE, if there
is none, as when it was killed."
  (let ((minibuffer (current-buffer)) (preview (romacs-mail-search-typing-preview typing)))
    (unless (buffer-live-p preview)
      (setq preview (generate-new-buffer "*romacs-mail-search*"))
      (setf (romacs-mail-search-typing-preview typing) preview)
      (with-current-buffer preview (funcall mode))
      (when (romacs-mail-search-typing-field typing)
        (romacs-mail-search-typing-resize preview (romacs-mail-search-typing--zoom (romacs-mail-search-typing-page typing)))
        (romacs-ui-field-read-in
         preview (setf (romacs-mail-search-typing-reading typing) (cons (romacs-mail-search-typing-window typing) minibuffer)))))
    preview))

(defun romacs-mail-search-typing--end (typing keep)
  "End TYPING, all of it whatever became of its parts: the window shows the
page, which reads what it was to read meanwhile, and the preview is gone or,
with KEEP, kept."
  (let ((inhibit-quit t) (page (romacs-mail-search-typing-page typing)) (preview (romacs-mail-search-typing-preview typing)))
    (unwind-protect (romacs-mail-search-typing-back typing)
      (unwind-protect
          (cond (keep (setq romacs-mail-search-typing-kept preview
                            romacs-mail-search-typing--size (and (romacs-mail-search-typing-field typing) (romacs-mail-search-typing--zoom preview)))
                      (romacs-ui-field-read-in preview (romacs-mail-search-typing-reading typing) t))
                ((buffer-live-p preview) (kill-buffer preview)))
        (when (and (romacs-mail-search-typing-field typing) (buffer-live-p page))
          (with-current-buffer page (romacs-desktop-view-refill)))))))

(defun romacs-mail-search-typing-take ()
  "The list the last search left, or nil.  It is given once."
  (prog1 (and (buffer-live-p romacs-mail-search-typing-kept) romacs-mail-search-typing-kept)
    (setq romacs-mail-search-typing-kept nil)))

(defun romacs-mail-search-typing-read (read)
  "Call READ, which reads a search over the selected window, with that as a
value of this file, and return what it does.  The preview is then kept for
`romacs-mail-search-typing-take', unless READ is quit."
  (when-let* ((left (romacs-mail-search-typing-take))) (kill-buffer left))
  (let* ((window (selected-window)) (recipe (and romacs-ui-field-reach-function (romacs-desktop-view-current)))
         (typing (romacs-mail-search-typing--new
                  :window window :page (window-buffer window) :place (romacs-mail-search-typing--place window)))
         (done nil))
    (unwind-protect
        (prog1 (if (not (setf (romacs-mail-search-typing-field typing) (romacs-ui-field-reach))) (funcall read typing)
                 (romacs-desktop-view-hold recipe (lambda () (funcall read typing))))
          (setq done t))
      (romacs-mail-search-typing--end typing done))))

(provide 'romacs-mail-search-typing)
;;; romacs-mail-search-typing.el ends here
