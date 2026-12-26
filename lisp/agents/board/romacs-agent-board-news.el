;;; romacs-agent-board-news.el --- Show what changed on the agent board  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Wash the lines of a thread once, in its new state's colour, when that
;; state starts to concern the user while the board shows.

;;; Code:
(require 'cl-lib)
(require 'romacs-agent-ui-marks)
(require 'romacs-animate)
(require 'romacs-list)
(require 'romacs-glow)

(defcustom romacs-agent-board-flash t
  "Whether a thread's card is washed once when it needs you or ends."
  :type 'boolean
  :group 'romacs-agent)

(defvar-local romacs-agent-board--states nil
  "The last drawn thread rows by id, including any pending return.")

(defun romacs-agent-board--states-of (rows)
  "Index the threads of ROWS by id."
  (let ((states (make-hash-table :test #'equal)))
    (dolist (row rows states)
      (when (plist-get row :key) (puthash (plist-get row :id) row states)))))

(defun romacs-agent-board--news (rows states)
  "The first of ROWS that came to need the user, fail or end since STATES."
  (cl-find-if (lambda (row)
                (let ((before (plist-get (gethash (plist-get row :id) states) :key)) (key (plist-get row :key)))
                  (and before
                       (memq (romacs-agent-ui--chip-kind key) '(you failed limited done))
                       (not (eq (romacs-agent-ui--chip-kind before) (romacs-agent-ui--chip-kind key))))))
              rows))

(defface romacs-agent-board-wash '((t :inherit romacs-ui-flash))
  "The colour a card is washed in: its state's, halfway to the background.")

(defun romacs-agent-board--wash-face (key)
  "`romacs-agent-board-wash' in the colour of state KEY, or its own face."
  (let* ((face (nth 2 (assq (romacs-agent-ui--chip-kind key) romacs-agent-ui--marks)))
         (colour (romacs-color-hex (face-foreground face nil t)))
         (bg (romacs-color-hex (face-background 'default nil t))))
    (if (not (and colour bg)) face
      (set-face-foreground 'romacs-agent-board-wash (romacs-color-mix colour bg 0.5))
      'romacs-agent-board-wash)))

(defvar-local romacs-agent-board--washed nil
  "The wash under way, (LIGHT ID FACE START), of the thread named ID.")

(defun romacs-agent-board--wash (id face start)
  "Light the card of the thread named ID in FACE, as from START."
  (setq romacs-agent-board--washed
        (when-let* ((at (save-excursion (romacs-list-goto id)))
                    (bounds (romacs-list-row-bounds at))
                    (light (romacs-ui-glow (car bounds) (1- (cdr bounds)) 'romacs-flash :ms 1200 :face face :start start)))
          (list light id face start))))

(defun romacs-agent-board--cloned ()
  "Leave the wash under way to the board this one was cloned from."
  (setq romacs-agent-board--washed nil))

(add-hook 'clone-indirect-buffer-hook #'romacs-agent-board--cloned)
(add-hook 'clone-buffer-hook #'romacs-agent-board--cloned)

(defun romacs-agent-board--show-news (rows)
  "Wash the card of what is new in ROWS, drawn, since this board's last draw.
A wash under way stays on its thread, wherever the draw put it."
  (pcase romacs-agent-board--washed
    (`(,light . ,wash)
     (delete-overlay light)
     (apply #'romacs-agent-board--wash wash)))
  (let ((news (and romacs-agent-board-flash romacs-agent-board--states
                   (romacs-list-windows (current-buffer))
                   (romacs-agent-board--news rows romacs-agent-board--states))))
    (setq romacs-agent-board--states (romacs-agent-board--states-of rows))
    (when news
      (when romacs-agent-board--washed (delete-overlay (car romacs-agent-board--washed)))
      (romacs-agent-board--wash (plist-get news :id) (romacs-agent-board--wash-face (plist-get news :key)) (romacs-motion-now)))))

(provide 'romacs-agent-board-news)
;;; romacs-agent-board-news.el ends here
