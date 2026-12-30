;;; romacs-complete-at-point.el --- Completion beside the text  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; One completion-in-region session.  Its markers and table live in
;; completion-in-region--data.  Only the source asks the table anything.
;; The card keeps the resulting selection and scroll, even in a prompt.

;;; Code:

(require 'romacs-complete-state)
(require 'romacs-popup)
(require 'romacs-complete-mouse)
(require 'cl-lib)

(defvar romacs-fzf-source)
(defvar romacs-fzf--last)
(defvar romacs-capf--listing nil)
(defvar romacs-capf--window nil)
(defvar romacs-capf--source nil)
(defvar romacs-capf--card nil)
(defvar romacs-capf--properties nil)
(defvar romacs-capf--ignored nil)
(defvar romacs-capf--stamp nil)
(defvar romacs-capf--side nil)
(defvar romacs-capf--busy nil)
(defvar romacs-capf--map)
(defvar-local romacs-capf--titles 0)

(defun romacs-capf--here ()
  (and (eq (current-buffer) romacs-capf--source)
       (eq (selected-window) romacs-capf--window)
       (eq (window-buffer) romacs-capf--source)
       completion-in-region--data))

(defun romacs-capf--snapshot ()
  (pcase-let ((`(,start ,end . ,_) completion-in-region--data))
    (list (buffer-chars-modified-tick) (point) (marker-position start) (marker-position end))))

(defun romacs-capf--input ()
  (pcase-let ((`(,start ,end . ,_) completion-in-region--data))
    (cons (buffer-substring-no-properties start end) (- (point) start))))

(defun romacs-capf--bounds ()
  "The token's X and the vertical interval to keep clear, in root pixels."
  (let* ((win romacs-capf--window) (frame (window-frame win))
         (offset (and (frame-parent frame) (frame-position frame)))
         (body (window-edges win t nil t))
         (host (and (window-minibuffer-p win) (romacs--minibuffer-host))))
    (when-let* ((start (posn-at-point (car completion-in-region--data) win))
                (cursor (posn-at-point (point) win)))
      (let ((top (+ (or (cdr offset) 0) (nth 1 body))))
        (list (+ (or (car offset) 0) (car body) (car (posn-x-y start)))
              (if host (- (cdr (frame-position host)) romacs-floater-card-gap) (+ top (cdr (posn-x-y start))))
              (if host (+ (cdr (frame-position host)) (frame-pixel-height host) romacs-floater-card-gap)
                (+ top (cdr (posn-x-y cursor)) (max (window-default-line-height win)
                                                     (cdr (posn-object-width-height cursor))))))))))

(defun romacs-capf--left (root x width)
  "Keep WIDTH pixels inside ROOT and, when possible, under the prompt at X."
  (let* ((margin (max romacs-layer-margin (frame-internal-border-width root)))
         (right (- (frame-native-width root) margin))
         (host (and (window-minibuffer-p romacs-capf--window) (romacs--minibuffer-host root))))
    (when (and host (<= width (frame-pixel-width host)))
      (setq right (min right (+ (car (frame-position host)) (frame-pixel-width host)))))
    (max margin (min x (- right width)))))

(defun romacs-capf--room ()
  "Return (LEFT EDGE COLUMNS CAPACITY LINE BORDER) for the chosen side."
  (when-let* ((area (romacs-capf--bounds)))
    (pcase-let* ((`(,x ,top ,bottom) area)
                 (root (romacs-chrome-root-frame))
                 (line (frame-char-height root))
                 (border (romacs-popup-padding 'card))
                 (above (- top (romacs-chrome-top root)))
                 (below (- (romacs-chrome-bottom root (romacs--minibuffer-host)) bottom))
                 (columns (min 54 (car (romacs-popup-room 'card)))))
      (unless romacs-capf--side
        (setq romacs-capf--side (if (or (>= below (+ (* 2 border) (* line romacs-complete-count)))
                                        (>= below above)) 'below 'above)))
      (let* ((down (eq romacs-capf--side 'below))
             (count (min romacs-complete-count (/ (- (if down below above) (* 2 border)) line))))
        (when (> count 0)
          (list (romacs-capf--left root (- x border) (+ (* 2 border) (* columns (frame-char-width root))))
                (if down bottom top) columns count line border))))))

(defun romacs-capf--paint (room rows held)
  (pcase-let* ((`(,left ,edge ,columns ,count ,line ,border) room)
               (layout (romacs-complete--arrange-candidates rows count romacs-complete--index
                                                             (- columns 2) 0 nil (and held romacs-capf--titles)))
               (lines (cddr layout))
               (height (length lines))
               (top (if (eq romacs-capf--side 'below) edge (- edge (* 2 border) (* height line)))))
    (when lines
      (setq romacs-capf--titles (cadr layout))
      (romacs-complete-mouse--show)
      (erase-buffer)
      (insert (apply #'concat lines))
      (goto-char (point-min))
      (romacs-popup-show 'card (current-buffer) :columns columns :lines height :anchor (cons left top)))))

(defun romacs-capf--draw ()
  "Prepare visible rows in the source, then draw them in the card."
  (when-let* ((room (romacs-capf--room)))
    (let* ((data completion-in-region--data) (card romacs-capf--card)
           (count (nth 3 room))
           (held (with-current-buffer card (romacs-gesture-shows-p (list romacs-complete--candidates))))
           (start (with-current-buffer card
                    (if held romacs-complete--scroll (romacs-complete--compute-scroll count))))
           (completion-extra-properties romacs-capf--properties)
           (romacs-complete--metadata (buffer-local-value 'romacs-complete--metadata card))
           (romacs-complete--candidates (buffer-local-value 'romacs-complete--candidates card))
           (romacs-complete--hilit (buffer-local-value 'romacs-complete--hilit card))
           (romacs-complete--total (length romacs-complete--candidates))
           (rows (romacs-complete--prepare-rows start count)))
      (when (and (eq data (romacs-capf--here)) (equal romacs-capf--stamp (romacs-capf--snapshot)))
        (with-current-buffer card (romacs-capf--paint room rows held))))))

(defun romacs-capf--compute ()
  "Compute the current field without borrowing a reader's selection or cache."
  (let* ((completion-extra-properties romacs-capf--properties)
         (romacs-fzf-source romacs-capf--listing) (romacs-fzf--last nil)
         (romacs-complete--ignored romacs-capf--ignored)
         (romacs-complete--lock-candidate nil) (romacs-complete--lock-groups nil)
         (romacs-complete-preselect 'prompt)
         (stamp (romacs-capf--snapshot))
         (data completion-in-region--data)
         (state (romacs-complete--compute (romacs-capf--input) (nth 2 data) (nth 3 data) nil nil)))
    (when (and (eq data (romacs-capf--here)) (equal stamp (romacs-capf--snapshot)))
      (setq romacs-capf--stamp stamp romacs-capf--ignored romacs-complete--ignored)
      (define-key romacs-capf--map (kbd "RET") nil)
      (with-current-buffer romacs-capf--card
        (dolist (pair state) (set (car pair) (cdr pair)))
        romacs-complete--total))))

(defun romacs-capf--refresh ()
  "Renew a CAPF's answer together, keeping a direct caller's table."
  (when-let* ((data (romacs-capf--here))
              ((<= (car data) (point) (cadr data)))
              (fresh (let ((completion-extra-properties romacs-capf--properties))
                       (funcall completion-in-region-mode--predicate)))
              ((eq data (romacs-capf--here))))
    (pcase fresh
      (`(capf ,_ ,end ,table . ,properties)
       (set-marker (cadr data) end)
       (setcdr (cdr data) (list table (plist-get properties :predicate)))
       (setq romacs-capf--properties properties)))
    (and (<= (car data) (point) (cadr data)) (> (or (romacs-capf--compute) 0) 0))))

(defun romacs-capf--hooks (on)
  (let ((change (if on #'add-hook #'remove-hook)))
    (funcall change 'pre-command-hook #'romacs-capf--before)
    (funcall change 'window-size-change-functions #'romacs-capf--refit)
    (funcall change 'post-command-hook #'romacs-capf--after)
    (funcall change 'window-configuration-change-hook #'romacs-capf--refit)
    (funcall change 'window-scroll-functions #'romacs-capf--scroll)
    (funcall change 'delete-frame-functions #'romacs-capf--deleted)
    (funcall change 'completion-in-region-mode-hook #'romacs-capf--mode)
    (dolist (hook '(kill-buffer-hook change-major-mode-hook minibuffer-exit-hook))
      (if on (add-hook hook #'romacs-capf-cancel nil t)
        (remove-hook hook #'romacs-capf-cancel t)))
    (dolist (hook '(romacs-input-after-fit-hook text-scale-mode-hook))
      (if on (add-hook hook #'romacs-capf--refit nil t)
        (remove-hook hook #'romacs-capf--refit t)))))

(defun romacs-capf-cancel ()
  "Close the card, keeping the text as typed."
  (interactive)
  (when romacs-capf--window
    (let ((source romacs-capf--source) (card romacs-capf--card))
      (setq romacs-capf--window nil romacs-capf--stamp nil
            romacs-capf--properties nil romacs-capf--listing nil romacs-capf--ignored nil romacs-capf--side nil)
      (internal-pop-keymap romacs-capf--map 'overriding-terminal-local-map)
      (with-current-buffer (if (buffer-live-p source) source (current-buffer))
        (romacs-capf--hooks nil)
        (unwind-protect
            (when completion-in-region-mode (completion-in-region-mode -1))
          (setq romacs-capf--source nil completion-in-region-mode--predicate nil)
          (romacs-gesture-end card)
          (romacs-popup-hide card)
          (with-current-buffer card
            (erase-buffer)
            (dolist (sym '(romacs-complete--shown romacs-complete--candidates romacs-complete--input
                           romacs-complete--groups romacs-complete--allow-prompt romacs-complete--total
                           romacs-complete--metadata romacs-complete--hilit romacs-complete--scroll
                           romacs-complete--base romacs-complete--index romacs-complete--lock-candidate))
              (kill-local-variable sym))))))))

(defun romacs-capf--end-unless (data keep)
  "Do not tear down a new session started by an exit function."
  (when (and (not keep) (eq data completion-in-region--data))
    (romacs-capf-cancel)))

(defun romacs-capf--mode ()
  (unless completion-in-region-mode (romacs-capf-cancel)))

(defun romacs-capf--deleted (frame)
  (when (or (eq frame (window-frame romacs-capf--window))
            (eq frame (plist-get (romacs-floater-info romacs-capf--card) :frame)))
    (romacs-capf-cancel)))

(defun romacs-capf--scroll (window _start)
  (when (eq window romacs-capf--window) (romacs-capf--refit)))

(defun romacs-capf--refit (&rest _)
  (when (and (not romacs-capf--busy) (romacs-capf--here)
             (equal romacs-capf--stamp (romacs-capf--snapshot)))
    (let ((romacs-capf--busy t) (data completion-in-region--data) keep)
      (unwind-protect (setq keep (romacs-capf--draw))
        (romacs-capf--end-unless data keep)))))

(defun romacs-capf--before ()
  "Let an unchosen Return or explicit help run without a card."
  (when (or (not (eq (window-buffer) romacs-capf--source))
            (eq this-command 'completion-help-at-point)
            (and (memq last-command-event '(13 return)) (not (eq this-command 'romacs-capf-accept))))
    (romacs-capf-cancel)))

(defun romacs-capf--after ()
  (when (and romacs-capf--window (not romacs-capf--busy))
    (let ((romacs-capf--busy t) (data completion-in-region--data) keep)
      (unwind-protect
          (setq keep (and (romacs-capf--here)
                          (or (equal romacs-capf--stamp (romacs-capf--snapshot))
                              (and (romacs-capf--refresh) (romacs-capf--draw)))))
        (romacs-capf--end-unless data keep)))))

(defun romacs-capf-next (n)
  "Choose the next row, moving N rows."
  (interactive "p")
  (when (and (romacs-capf--here) (equal romacs-capf--stamp (romacs-capf--snapshot)))
    (with-current-buffer romacs-capf--card
      (romacs-complete--goto
       (mod (+ (max 0 romacs-complete--index) n) romacs-complete--total)))
    (define-key romacs-capf--map (kbd "RET") #'romacs-capf-accept)
    (romacs-capf--refit)))

(defun romacs-capf-previous (n)
  "Choose the preceding row, moving N rows."
  (interactive "p")
  (romacs-capf-next (- n)))

(defun romacs-capf--candidate ()
  (with-current-buffer romacs-capf--card
    (aref romacs-complete--candidates (max 0 romacs-complete--index))))

(defun romacs-capf--take (data candidate)
  (pcase-let* ((`(,start ,end ,table ,pred) data)
               (completion-extra-properties romacs-capf--properties)
               (base (buffer-local-value 'romacs-complete--base romacs-capf--card))
               (result (if (string-empty-p base) candidate (concat base candidate)))
               (suffix (buffer-substring-no-properties (point) end))
               (field (completion-boundaries (buffer-substring-no-properties start (point)) table pred suffix))
               (stop (+ (point) (cdr field)))
               (exact (= (length result) (car (completion-boundaries result table pred "")))))
    (when (and (eq data (romacs-capf--here)) (equal romacs-capf--stamp (romacs-capf--snapshot))
               (eq candidate (romacs-capf--candidate)))
      (atomic-change-group
        (when (and (< stop end) (not (string-empty-p result))
                   (= (char-after stop) (aref result (1- (length result)))))
          (setq stop (1+ stop)))
        (completion--replace start stop result)
        (completion--done result (if exact 'exact 'finished)))
      (when (and exact (eq data (romacs-capf--here)))
        (and (romacs-capf--refresh) (romacs-capf--draw))))))

(defun romacs-capf-accept ()
  "Take the chosen row or, with TAB, the offered row."
  (interactive)
  (let ((romacs-capf--busy t) (data completion-in-region--data) keep)
    (unwind-protect
        (when (romacs-capf--here)
          (setq keep (if (equal romacs-capf--stamp (romacs-capf--snapshot))
                         (romacs-capf--take data (romacs-capf--candidate))
                       (and (romacs-capf--refresh) (romacs-capf--draw)))))
      (romacs-capf--end-unless data keep))))

(defvar-keymap romacs-capf--map
  "C-n" #'romacs-capf-next "<down>" #'romacs-capf-next
  "C-p" #'romacs-capf-previous "<up>" #'romacs-capf-previous
  "TAB" #'romacs-capf-accept "<tab>" #'romacs-capf-accept
  "C-g" #'romacs-capf-cancel "<escape>" #'romacs-capf-cancel)

(defun romacs-capf-mouse-press (event)
  "Choose the row pressed by EVENT without leaving the source."
  (declare (completion ignore))
  (interactive "e")
  (when (with-current-buffer romacs-capf--card (romacs-complete-mouse--hold event))
    (with-current-buffer romacs-capf--source
      (define-key romacs-capf--map (kbd "RET") #'romacs-capf-accept)
      (romacs-capf--refit))))

(defun romacs-capf-mouse-choose (event)
  "Take the row where EVENT completes a click."
  (declare (completion ignore))
  (interactive "e")
  (when (with-current-buffer romacs-capf--card (romacs-complete-mouse--choose-p event))
    (with-current-buffer romacs-capf--source (romacs-capf-accept))))

(defun romacs-capf-mouse-wheel (event)
  "Move through the choices by the wheel distance in EVENT."
  (declare (completion ignore))
  (interactive "e")
  (with-current-buffer romacs-capf--source
    (romacs-capf-next (romacs-floater-wheel-lines event))))

(defvar romacs-capf--mouse-map
  (romacs-complete-mouse--map #'romacs-capf-mouse-press #'romacs-capf-mouse-choose
                              #'romacs-capf-mouse-wheel))

(defun romacs-capf--begin (start end table pred)
  (let* ((completion-in-region-mode-predicate (or completion-in-region-mode-predicate #'always))
         (romacs-capf--busy t)
         (data (list (copy-marker start) (copy-marker end t) table pred))
         keep)
    (setq romacs-capf--source (current-buffer) romacs-capf--window (selected-window)
          romacs-capf--listing (list nil)
          romacs-capf--card (get-buffer-create " *completion at point*")
          romacs-capf--properties completion-extra-properties completion-in-region--data data)
    (unwind-protect
        (progn
          (with-current-buffer romacs-capf--card
            (use-local-map romacs-capf--mouse-map)
            (setq-local romacs-layer-choice t
                        face-remapping-alist '((shadow romacs-ui-muted)
                                               (completions-annotations romacs-ui-muted italic)
                                               (romacs-complete-group-title romacs-ui-muted italic)
                                               (romacs-complete-directory romacs-ui-muted)
                                               (romacs-complete-multiline romacs-ui-muted))
                        truncate-lines t cursor-type nil mode-line-format nil
                        header-line-format nil tab-line-format nil buffer-undo-list t))
          (completion-in-region-mode 1)
          (romacs-capf--hooks t)
          (internal-push-keymap romacs-capf--map 'overriding-terminal-local-map)
          (pcase (romacs-capf--compute)
            ((or 0 'nil) nil)
            (1 (romacs-capf-accept) (setq keep (eq data (romacs-capf--here))) t)
            (_ (setq keep (romacs-capf--expand data)))))
      (romacs-capf--end-unless data keep))))

(defun romacs-capf--expand (data)
  (pcase-let* ((`(,start ,end ,table ,pred) data)
               (`(,text . ,pos) (romacs-capf--input))
               (try (completion-try-completion text table pred pos)))
    (when (and (eq data (romacs-capf--here)) (equal romacs-capf--stamp (romacs-capf--snapshot)))
      (if (or (not (consp try)) (equal text (car try)))
          (romacs-capf--draw)
        (completion--replace start end (car try))
        (goto-char (+ start (cdr try)))
        (and (romacs-capf--refresh) (romacs-capf--draw))))))

(defun romacs-complete-at-point (start end table &optional pred)
  "Complete START to END with TABLE and PRED, offering matches beside point."
  (if (or noninteractive (not (display-graphic-p))
          (not (eq (current-buffer) (window-buffer))))
      (completion--in-region start end table pred)
    (romacs-capf-cancel)
    (romacs-capf--begin start end table pred)))

(provide 'romacs-complete-at-point)
;;; romacs-complete-at-point.el ends here
