;;; romacs-glow.el --- Light on the boxes behind text  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A glow is light that rises and falls behind text.  Light what just
;; changed with `romacs-ui-glow':
;;
;;   (romacs-ui-glow beg end 'romacs-flash)
;;
;; Define a glow of your own with `define-glow', and give its name to a
;; `romacs-block' as `:motion' for text that glows over and over:
;;
;;   (define-glow 'my-heartbeat :ms 1400
;;     :keys '((0 0) (0.08 0.3) (0.2 0.05) (0.3 0.22) (0.55 0)))
;;   (insert (propertize "deploying"
;;                       'romacs-block '(romacs-block :face success :motion my-heartbeat)))
;;
;; The light is the foreground of that `:face'.  It takes the shape of the
;; box its text has in each window, and else that of the text, a disc about
;; a single character, lies under the text and over its background, and
;; moves nothing.  It needs no stopping: it is its text.  Off screen, unfocused or with motion reduced
;; it costs nothing.

;;; Code:

(require 'cl-lib)
(require 'romacs-animate)
(require 'romacs-ui-faces)

;;;###autoload
(cl-defun define-glow (name &key (ms 1000) keys)
  "Define the symbol NAME as a glow that takes MS milliseconds.
KEYS say how light it is when: each is (WHEN LEVEL), a share of MS and one
of the light's colour, both from 0 to 1, in order.  Between two it goes
straight.  Signal an error for a misdrawn glow, and leave NAME as it was.
NAME is not `selection', which as a `:motion' is a list's selected row.
Return NAME."
  (when (eq name 'selection) (error "No glow can be named `selection'"))
  (put name 'romacs-glow (romacs--glow-compile ms keys))
  ;; Text already on screen may be lit with it.
  (force-window-update)
  name)

(defun romacs-glow--falling (level)
  "The keys of a light that starts at LEVEL and goes out, ever slower."
  (cl-loop for step to 8 for left = (- 1 (/ step 8.0))
           collect (list (- 1 left) (* level left left left))))

(define-glow 'romacs-flash :ms 240 :keys (romacs-glow--falling 0.3))

(defun romacs-glow--breathing (breaths)
  "The keys of a soft light that rises and falls BREATHS times."
  (cl-loop with steps = (* 16 breaths) for step to steps
           collect (list (/ step (float steps)) (* 0.17 (- 1 (cos (* float-pi 0.125 step)))))))

;; About the dot of a live state, over and over, and once about where one arrived.
(define-glow 'romacs-ui-beacon :ms 2200 :keys (romacs-glow--breathing 1))
(define-glow 'romacs-ui-arrival :ms 4400 :keys (romacs-glow--breathing 2))

;;;; Light that ends

(defvar romacs-glow--live nil "The overlays of the lights that end.")
(defvar romacs-glow--next nil "(END . TIMER): when the first of them does.")

(defun romacs-glow--wait (end)
  "Delete the lights that are over once the one that ends at END is."
  (unless (and romacs-glow--next (<= (car romacs-glow--next) end))
    (when romacs-glow--next (cancel-timer (cdr romacs-glow--next)))
    (setq romacs-glow--next
          (cons end (run-at-time (/ (- end (romacs-motion-now) -1) 1000.0) nil #'romacs-glow--sweep)))))

(defun romacs-glow--sweep ()
  "Delete the lights that are over, and wait for the next."
  (setq romacs-glow--next nil)
  (let ((now (romacs-motion-now)) left)
    (dolist (light romacs-glow--live)
      (cond ((not (overlay-buffer light)))
            ((<= (overlay-get light 'romacs-glow-end) now) (delete-overlay light))
            (t (push light left))))
    (setq romacs-glow--live left)
    (when left (romacs-glow--wait (cl-loop for light in left minimize (overlay-get light 'romacs-glow-end))))))

(defun romacs-glow--cloned ()
  "Delete the lights this buffer was cloned with: nothing would end them."
  ;; Those outside a narrowing too.
  (dolist (overlay (car (overlay-lists)))
    (when (overlay-get overlay 'romacs-glow-end) (delete-overlay overlay))))

(add-hook 'clone-indirect-buffer-hook #'romacs-glow--cloned)
(add-hook 'clone-buffer-hook #'romacs-glow--cloned)

;;;###autoload
(cl-defun romacs-ui-glow (beg end name &key (face 'romacs-ui-flash) ms start)
  "Light the text from BEG to END once with the glow NAME, in FACE's foreground.
It takes MS milliseconds, by default the glow's own, from START, by default
now (`romacs-motion-now').  Whole lines of a box light the box, all of it or
those lines, and part of a line that part.  Text that is drawn again loses
its light: light it again with the START it had, and it goes on.
Return the light, an overlay: deleted, it is out.  Return nil and light
nothing where nothing moves (`romacs-animate-motion-p'), when it would be
over or not have begun, or when NAME is no glow."
  (when-let* (((romacs-animate-motion-p))
              (length (or ms (car (get name 'romacs-glow))))
              ((get name 'romacs-glow))
              (now (romacs-motion-now))
              (start (or start now))
              ((and (<= start now) (< now (+ start length)) (< beg end))))
    (let ((light (make-overlay beg end nil t)))
      (overlay-put light 'evaporate t)
      (overlay-put light 'romacs-glow-end (+ start length))
      (overlay-put light 'romacs-block `(romacs-block :face ,face :motion (,name ,start ,length)))
      (push light romacs-glow--live)
      (romacs-glow--wait (+ start length))
      light)))

(provide 'romacs-glow)
;;; romacs-glow.el ends here
