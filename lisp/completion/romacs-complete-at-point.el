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
(defvar romacs-capf--frame nil)
(defvar romacs-capf--position nil)
(defvar romacs-capf--late nil)
(defvar romacs-capf--opening nil)
(defvar romacs-capf--map)
(defvar-local romacs-capf--titles 0)

(defun romacs-capf--here ()
  (and (eq (current-buffer) romacs-capf--source)
       (eq (selected-window) romacs-capf--window)
       (eq (window-buffer) romacs-capf--source)
       completion-in-region--data))

(defmacro romacs-capf--with-table (&rest body)
  (declare (indent 0))
  `(let ((minibuffer-completion-table (nth 2 completion-in-region--data))
         (minibuffer-completion-predicate (nth 3 completion-in-region--data))
         (completion-extra-properties romacs-capf--properties))
     ,@body))

(defun romacs-capf--return (command)
  (define-key romacs-capf--map (kbd "RET") command)
  (define-key romacs-capf--map [return] command))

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
           (romacs-complete--metadata (buffer-local-value 'romacs-complete--metadata card))
           (romacs-complete--candidates (buffer-local-value 'romacs-complete--candidates card))
           (romacs-complete--hilit (buffer-local-value 'romacs-complete--hilit card))
           (romacs-complete--total (length romacs-complete--candidates))
           (rows (romacs-complete--prepare-rows start count)))
      (when (and (eq data (romacs-capf--here)) (equal romacs-capf--stamp (romacs-capf--input)))
        (setq romacs-capf--position (marker-position (car data))
              romacs-capf--frame (with-current-buffer card (romacs-capf--paint room rows held)))))))

(defun romacs-capf--compute ()
  "Return the number of matches, or late if input cut the pass short."
  (let* ((romacs-fzf-source romacs-capf--listing) (romacs-fzf--last nil)
         (romacs-complete--ignored romacs-capf--ignored)
         (romacs-complete--lock-candidate nil) (romacs-complete--lock-groups nil)
         (romacs-complete-preselect 'prompt)
         (stamp (romacs-capf--input))
         (data completion-in-region--data)
         (state (romacs-complete--compute stamp (nth 2 data) (nth 3 data) nil nil)))
    (when (and (eq data (romacs-capf--here)) (equal stamp (romacs-capf--input)))
      (if (input-pending-p)
          'late
        (setq romacs-capf--stamp stamp romacs-capf--ignored romacs-complete--ignored)
        (romacs-capf--return nil)
        (with-current-buffer romacs-capf--card
          (dolist (pair state) (set (car pair) (cdr pair)))
          romacs-complete--total)))))

(defun romacs-capf--action (opening total)
  "What to do with TOTAL matches, or a pass interrupted by input."
  (cond ((eq total 'late) 'retry)
        ((null total) nil)
        ((zerop total) (and opening 'missing))
        ((not opening) 'draw)
        ((= total 1) 'take)
        (t 'expand)))

(defun romacs-capf--pass ()
  (let* ((data completion-in-region--data)
         (opening (equal romacs-capf--opening (romacs-capf--input)))
         (action (romacs-capf--action opening (romacs-capf--compute))))
    (when (eq data (romacs-capf--here))
      (unless (memq action '(retry expand)) (setq romacs-capf--opening nil))
      (pcase action
        ('retry (romacs-capf--retry))
        ('missing (message "No match") nil)
        ('take (romacs-capf--take data (romacs-capf--candidate)))
        ('expand (romacs-capf--expand data))
        ('draw (romacs-capf--draw))))))

(defun romacs-capf--refresh (fresh)
  "Use the region's FRESH answer once, after a command."
  (when-let* ((data (romacs-capf--here)))
    (cond (romacs-capf--busy)
          ((equal romacs-capf--stamp (romacs-capf--input))
           (or (= romacs-capf--position (car data)) (romacs-capf--refit)))
          (t
           (when (eq (car-safe fresh) completion-in-region--capf)
             (pcase-let ((`(,_ ,end ,table . ,properties) (cdr fresh)))
               (set-marker (cadr data) end)
               (setcdr (cdr data) (list table (plist-get properties :predicate)))
               (setq romacs-capf--properties properties)))
           (and (<= (car data) (point) (cadr data))
                (romacs-capf--run #'romacs-capf--pass))))))

(defun romacs-capf--changed (&rest _)
  "Output can move the field without a command."
  (unless romacs-capf--busy
    (unless (equal (car romacs-capf--stamp) (car (romacs-capf--input)))
      (romacs-capf--return nil))
    (romacs-capf--defer)))

(defun romacs-capf--retry ()
  (romacs-capf--return nil)
  (setq romacs-capf--stamp nil)
  (romacs-capf--defer))

(defun romacs-capf--resume (data)
  (when (eq data completion-in-region--data)
    (setq romacs-capf--late nil)
    (with-current-buffer (window-buffer)
      (when (romacs-capf--here)
        (cond (romacs-capf--busy (romacs-capf--defer))
              ((null romacs-capf--stamp) (romacs-capf--run #'romacs-capf--pass))
              ((equal romacs-capf--stamp (romacs-capf--input)) (romacs-capf--refit))
              (t (romacs-capf-cancel)))))))

(defun romacs-capf--defer ()
  "Wait for input or layout to settle in this session."
  (when romacs-capf--late (cancel-timer romacs-capf--late))
  (setq romacs-capf--late (run-at-time 0.05 nil #'romacs-capf--resume completion-in-region--data)))

(defun romacs-capf--hooks (on)
  (let ((change (if on #'add-hook #'remove-hook)))
    (funcall change 'pre-command-hook #'romacs-capf--before)
    (funcall change 'window-size-change-functions #'romacs-capf--refit)
    (funcall change 'window-configuration-change-hook #'romacs-capf--refit)
    (funcall change 'window-scroll-functions #'romacs-capf--scroll)
    (funcall change 'delete-frame-functions #'romacs-capf--deleted)
    (pcase-dolist (`(,hook ,fn) '((after-change-functions romacs-capf--changed)
                                  (kill-buffer-hook romacs-capf-cancel)
                                  (change-major-mode-hook romacs-capf-cancel)
                                  (minibuffer-exit-hook romacs-capf-cancel)
                                  (text-scale-mode-hook romacs-capf--defer)
                                  (romacs-input-after-fit-hook romacs-capf--refit)))
      (if on (add-hook hook fn nil t) (remove-hook hook fn t)))))

(defun romacs-capf-cancel ()
  "Close the card, keeping the text as typed."
  (interactive)
  (when romacs-capf--source
    (with-current-buffer (if (buffer-live-p romacs-capf--source) romacs-capf--source (current-buffer))
      (completion-in-region-mode -1))))

(defun romacs-capf--close ()
  (when romacs-capf--source
    (with-current-buffer (if (buffer-live-p romacs-capf--source) romacs-capf--source (current-buffer))
      (romacs-capf--hooks nil)
      (when romacs-capf--late (cancel-timer romacs-capf--late))
      (setq romacs-capf--window nil romacs-capf--source nil romacs-capf--stamp nil
            romacs-capf--frame nil romacs-capf--opening nil romacs-capf--late nil romacs-capf--busy nil
            romacs-capf--properties nil romacs-capf--listing nil romacs-capf--ignored nil romacs-capf--side nil)
      (internal-pop-keymap romacs-capf--map 'overriding-terminal-local-map)
      (romacs-gesture-end romacs-capf--card)
      (romacs-popup-hide romacs-capf--card)
      (with-current-buffer romacs-capf--card
        (erase-buffer)
        (dolist (sym '(romacs-complete--shown romacs-complete--candidates romacs-complete--input
                       romacs-complete--groups romacs-complete--allow-prompt romacs-complete--total
                       romacs-complete--metadata romacs-complete--hilit romacs-complete--scroll
                       romacs-complete--base romacs-complete--index romacs-complete--lock-candidate))
          (kill-local-variable sym))))))

(defun romacs-capf--run (function)
  "Keep redisplay out across waits.  A callback can start a new session."
  (let ((data completion-in-region--data) keep)
    (when romacs-capf--late (cancel-timer romacs-capf--late) (setq romacs-capf--late nil))
    (setq romacs-capf--busy data)
    (unwind-protect
        (setq keep (romacs-capf--with-table (funcall function)))
      (when (eq data romacs-capf--busy)
        (setq romacs-capf--busy nil)
        (unless keep (romacs-capf-cancel))))))

(defun romacs-capf--deleted (frame)
  (when (or (eq frame (window-frame romacs-capf--window))
            (eq frame romacs-capf--frame))
    (romacs-capf-cancel)))

(defun romacs-capf--scroll (window _start)
  (when (eq window romacs-capf--window) (romacs-capf--refit)))

(defun romacs-capf--refit (&rest _)
  (when (and (not romacs-capf--busy) (romacs-capf--here)
             (equal romacs-capf--stamp (romacs-capf--input)))
    (romacs-capf--run #'romacs-capf--draw)))

(defun romacs-capf--before ()
  "Let an unchosen Return run without a card."
  (when (or (not (eq (window-buffer) romacs-capf--source))
            (and (memq last-command-event '(13 return)) (not (eq this-command 'romacs-capf-accept))))
    (romacs-capf-cancel)))

(defun romacs-capf-next (n)
  "Choose the next row, moving N rows."
  (interactive "p")
  (when (and (romacs-capf--here) (equal romacs-capf--stamp (romacs-capf--input)))
    (with-current-buffer romacs-capf--card
      (romacs-complete--goto
       (mod (+ (max 0 romacs-complete--index) n) romacs-complete--total)))
    (romacs-capf--return #'romacs-capf-accept)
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
               (base (buffer-local-value 'romacs-complete--base romacs-capf--card))
               (result (if (string-empty-p base) candidate (concat base candidate)))
               (suffix (buffer-substring-no-properties (point) end))
               (field (completion-boundaries (buffer-substring-no-properties start (point)) table pred suffix))
               (stop (+ (point) (cdr field)))
               (exact (= (length result) (car (completion-boundaries result table pred "")))))
    (when (and (eq data (romacs-capf--here)) (equal romacs-capf--stamp (romacs-capf--input))
               (eq candidate (romacs-capf--candidate)))
      (when (and (< stop end) (not (string-empty-p result))
                 (= (char-after stop) (aref result (1- (length result)))))
        (setq stop (1+ stop)))
      ;; The callback may kill its buffer.  Finish the atomic edit first,
      ;; retaining the undo position for a failed package edit.
      (let ((source (current-buffer)) (undo (unless (eq buffer-undo-list t) (prepare-change-group))) done)
        (atomic-change-group (completion--replace start stop result))
        (unwind-protect
            (progn
              (if exact (romacs-capf--retry) (romacs-capf-cancel))
              (completion--done result (if exact 'exact 'finished))
              (setq done t))
          (when (and (not done) undo (buffer-live-p source)) (cancel-change-group undo)))))))

(defun romacs-capf-accept ()
  "Take the chosen row or, with TAB, the offered row."
  (interactive)
  (when-let* ((data (romacs-capf--here)) ((not romacs-capf--busy))
              ((equal romacs-capf--stamp (romacs-capf--input))))
    (romacs-capf--run (lambda () (romacs-capf--take data (romacs-capf--candidate))))))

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
      (romacs-capf--return #'romacs-capf-accept)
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
  (if romacs-capf--source (romacs-capf-cancel)
    (when completion-in-region-mode (completion-in-region-mode -1)))
  (when (minibuffer--completions-visible)
    (remove-hook 'after-change-functions #'completions--after-change t)
    (minibuffer-hide-completions))
  (let* ((completion-in-region-mode-predicate (or completion-in-region-mode-predicate #'always))
         (data (list (copy-marker start) (copy-marker end t) table pred)))
    (setq romacs-capf--source (current-buffer) romacs-capf--window (selected-window)
          romacs-capf--listing (list nil)
          romacs-capf--card (get-buffer-create " *completion at point*")
          romacs-capf--properties completion-extra-properties completion-in-region--data data)
    (romacs-capf--hooks t)
    (romacs-capf--run
     (lambda ()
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
       (when (eq data (romacs-capf--here))
         (internal-push-keymap romacs-capf--map 'overriding-terminal-local-map)
         (setq romacs-capf--opening (romacs-capf--input))
         (romacs-capf--pass))))))

(defun romacs-capf--expand (data)
  (pcase-let* ((`(,start ,end ,table ,pred) data)
               (`(,text . ,pos) (romacs-capf--input))
               (try (completion-try-completion text table pred pos)))
    (when (and (eq data (romacs-capf--here)) (equal romacs-capf--stamp (romacs-capf--input)))
      (if (input-pending-p) (romacs-capf--retry)
        (setq romacs-capf--opening nil)
        (if (or (not (consp try)) (equal text (car try)))
            (romacs-capf--draw)
          (completion--replace start end (car try))
          (goto-char (+ start (cdr try)))
          (romacs-capf--retry))))))

(defun romacs-complete-at-point (start end table &optional pred)
  "Complete START to END with TABLE and PRED, offering matches beside point."
  (if (or noninteractive (not (display-graphic-p))
          (not (eq (current-buffer) (window-buffer))))
      (completion--in-region start end table pred)
    (romacs-capf--begin start end table pred)))

(provide 'romacs-complete-at-point)
;;; romacs-complete-at-point.el ends here
