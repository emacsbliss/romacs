;;; completion-region.el --- Drive completion beside point  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Only post-command asks about lifetime.  An interrupted pass resumes
;; with the checked answer unless the field itself has changed.

;;; Code:

(require 'romacs-complete-at-point)

;; Ordinary text always falls through to the source.  C-g and Escape
;; cancel in every phase.  A typed trigger can also choose the first row.
(defvar-keymap romacs-capf--cancel-map
  "C-g" #'romacs-capf-cancel "<escape>" #'romacs-capf-cancel)

(defvar-keymap romacs-capf--offer-map
  :parent romacs-capf--cancel-map
  "C-n" #'romacs-capf-next "<down>" #'romacs-capf-next
  "C-p" #'romacs-capf-previous "<up>" #'romacs-capf-previous
  "TAB" #'romacs-capf-accept "<tab>" #'romacs-capf-accept)

(defvar-keymap romacs-capf--chosen-map
  :parent romacs-capf--offer-map
  "RET" #'romacs-capf-accept "<return>" #'romacs-capf-accept)

(defvar-keymap romacs-capf--missed-map
  :parent romacs-capf--offer-map
  "RET" #'ignore "<return>" #'ignore)

(defvar-keymap romacs-capf--lost-map
  :parent romacs-capf--cancel-map
  "RET" #'romacs-capf-cancel "<return>" #'romacs-capf-cancel)

(defvar-keymap romacs-capf--dismiss-map
  :parent romacs-capf--offer-map
  "RET" #'romacs-capf-cancel "<return>" #'romacs-capf-cancel)

(defun completion-region--keymap (phase movement &optional requested)
  "Keys for PHASE and the last MOVEMENT since the field changed.
Movement and TAB require a ready row.  Return normally runs the
source command.  When an update loses a choice, Return dismisses it.
REQUESTED means the trigger itself asked to choose the first row."
  (cond
   ((null phase) nil)
   ((eq phase 'searching) romacs-capf--cancel-map)
   ((eq phase 'lost) romacs-capf--lost-map)
   ((or (eq phase 'hidden) (eq movement 'lost)) romacs-capf--dismiss-map)
   ;; Keep the same map through an edit.  Accept itself requires ready rows.
   ((or (and (eq phase 'shown) (eq movement 'chosen))
        (and (memq phase '(stale retrying)) (eq movement 'refresh))
        (and requested (not (eq phase 'shown)))) romacs-capf--chosen-map)
   ((and requested (not (eq movement 'notice))) romacs-capf--dismiss-map)
   ((or movement requested) romacs-capf--missed-map)
   (t romacs-capf--offer-map)))

(defvar romacs-capf--map nil)
(defvar completion-region--missed nil)

(defun romacs-capf--chosen-p ()
  "Whether the displayed listing has a chosen row."
  (>= (buffer-local-value 'romacs-complete--index romacs-capf--card) 0))

(defun completion-region--notice-p ()
  (and (plist-get romacs-capf--properties :romacs-choose)
       (eq (nth 2 (romacs-capf--candidate)) #'ignore)))

(defun completion-region--keys (phase &optional missed)
  (let* ((movement (or (when (eq phase 'shown)
                         (cond ((romacs-capf--chosen-p) 'chosen) ((completion-region--notice-p) 'notice)))
                       (if (and (eq phase 'shown) (eq missed 'refresh)) 'lost missed)))
         (base (completion-region--keymap phase movement (plist-get romacs-capf--properties :romacs-choose)))
         (extra (plist-get romacs-capf--properties :romacs-map))
         (map (if (and base (cdr extra)) (make-composed-keymap extra base) base)))
    (setq completion-region--missed (and (memq movement '(missed refresh lost)) movement))
    (unless (equal map romacs-capf--map)
      (when romacs-capf--map (internal-pop-keymap romacs-capf--map 'overriding-terminal-local-map))
      (setq romacs-capf--map map)
      (when map (internal-push-keymap map 'overriding-terminal-local-map)))))

(defun romacs-capf--selected-p ()
  (and (eq (selected-window) romacs-capf--window) (eq (window-buffer) romacs-capf--source)))

(defun romacs-capf--here ()
  (and (eq (current-buffer) romacs-capf--source) (romacs-capf--selected-p) completion-in-region--data))

(defun romacs-capf--input ()
  (pcase-let ((`(,start ,end . ,_) completion-in-region--data))
    ;; Even edits outside the field can invalidate numeric edits in a callback.
    (without-restriction
      (cl-list* (buffer-chars-modified-tick) (buffer-substring-no-properties start end) (- (point) start)))))

(defun completion-region--current (data field)
  (and (eq data (romacs-capf--here)) (equal field (romacs-capf--input))))

(defun completion-region--draw (data field)
  (let ((trigger (plist-get romacs-capf--properties :romacs-choose)))
    (cond
     ((and (or (nth 2 data) (not trigger))
           (romacs-capf--draw (lambda () (completion-region--current data field))))
      (when (and trigger (not (completion-region--notice-p)))
        (setf (plist-get romacs-capf--properties :romacs-seen) t))
      t)
     ;; Only a real choice seen for this text can hold Return.
     ((and trigger (plist-get romacs-capf--properties :romacs-seen)
           (completion-region--current data field))
      (setq romacs-capf--position (marker-position (car data)) romacs-capf--frame nil)
      (romacs-popup-hide romacs-capf--card)
      'hidden))))

(defmacro romacs-capf--with-table (&rest body)
  (declare (indent 0))
  `(let* ((completion--outer-context (completion--outer-context))
          (minibuffer-completion-table (nth 2 completion-in-region--data))
          (minibuffer-completion-predicate (nth 3 completion-in-region--data))
          (completion-extra-properties romacs-capf--properties))
     ,@body))

(defun completion-region--next (phase event opening &optional active owner)
  "Return (NEW-PHASE . ACTION) for one region event."
  (pcase (if (eq active owner) event 'obsolete)
    ((or 'obsolete 'occupied) (list phase))
    ((or 'edited 'late) '(stale . retry))
    ('queued '(queued . schedule))
    ('pending '(waiting . wait))
    ('searching '(searching . release))
    ('moved '(retrying . retry))
    ('lost '(lost . dismiss))
    ((or 'empty 'invalid) '(stale . close))
    ('displayed '(shown . keep))
    ('hidden '(hidden . keep))
    ('post (if (memq phase '(running lost)) (list phase) '(running . check)))
    ('timer (pcase phase
              ('queued '(running . search))
              ((or 'shown 'hidden) '(running . refit))
              ((or 'waiting 'searching 'stale 'retrying) '(running . resume))
              (_ (list phase))))
    (0 '(stale . close))
    (1 (if opening '(running . take) '(shown . draw)))
    ((pred numberp) (if opening '(running . expand) '(shown . draw)))
    ('accept (if (eq phase 'shown) '(running . take) (list phase)))
    ('replace '(running . replace))
    ('open '(running . match))))

(defvar completion-region--phase nil)
(defvar completion-region--field nil)
(defvar completion-region--opening nil)
(defvar completion-region--timer nil)
(defvar completion-region--provider nil)
(defvar completion-region--command nil
  "The command whose source edits have yet to reach post-command.")

(defun completion-region--defer (&optional delay)
  (when (and completion-region--timer (eql delay 0))
    (cancel-timer completion-region--timer)
    (setq completion-region--timer nil))
  (unless completion-region--timer
    (setq completion-region--timer
          (run-at-time (or delay 0.05) nil #'completion-region--wake completion-in-region--data
                       (if (eq completion-region--phase 'shown) completion-region--field (romacs-capf--input))))))

(defun completion-region-refresh ()
  (when (memq completion-region--phase '(waiting searching))
    (completion-region--defer 0)))

(defun completion-region--wake (data field)
  (when (eq data completion-in-region--data)
    (setq completion-region--timer nil)
    (with-current-buffer (window-buffer)
      (cond (completion-region--command (completion-region-step 'occupied))
            ((and (eq completion-region--phase 'queued) (input-pending-p)) (completion-region--defer))
            ((or (not (romacs-capf--here)) (memq completion-region--phase '(queued waiting searching))
                 (plist-get romacs-capf--properties :romacs-choose)
                 (equal (cadr field) (cadr (romacs-capf--input))))
             (completion-region-step 'timer))
            ((eq completion-region--phase 'stale) (completion-region--defer))))))

(defun completion-region--changed (beg _end _old)
  (when completion-region--command (setq completion-region--missed nil))
  (unless (or (eq completion-region--phase 'lost)
              (eql (car completion-region--field) (buffer-chars-modified-tick)))
    (cond
     ;; A trigger looks up its token again on acceptance.  Changes elsewhere
     ;; only move its anchor, unlike a provider's numeric edit ranges.
     ((and (plist-get romacs-capf--properties :romacs-choose)
           completion-region--field (equal (cadr completion-region--field) (cadr (romacs-capf--input))))
      (setcar completion-region--field (buffer-chars-modified-tick))
      (unless completion-region--command (completion-region--defer)))
     ;; A direct caller cannot renew callbacks after an unrelated edit.
     ((and (not completion-region--provider) (not (plist-get romacs-capf--properties :romacs-choose))
           (or (not (<= (car completion-in-region--data) beg (cadr completion-in-region--data)))
               (and completion-region--field (equal (cadr completion-region--field) (cadr (romacs-capf--input))))))
      (romacs-capf-cancel))
     (t
      ;; Output above a choice must not turn Return into a shell command.
      (completion-region--keys 'stale
                               (unless completion-region--command
                                 (or completion-region--missed (and (romacs-capf--chosen-p) 'refresh))))
      (setq completion-region--opening nil completion-region--field nil)
      (unless (memq completion-region--phase '(running searching retrying)) (setq completion-region--phase 'stale))
      (unless (or completion-region--command (eq completion-region--phase 'running))
        (completion-region--defer))))))

(defun completion-region--match (data field &optional reply)
  (setq romacs-capf--position nil)
  (let* ((answer (romacs-capf--compute (cdr field)))
         (total (alist-get 'romacs-complete--total (cdr answer)))
         (event (cond (romacs-complete-loading 'pending) ((input-pending-p) 'late) (t total)))
         (next (completion-region--next 'running event completion-region--opening)))
    (when (completion-region--current data field)
      (pcase (cdr next)
        ('wait (unless (eq romacs-complete-loading 'failed) 'pending))
        ('retry 'stale)
        ('close (when (or reply completion-region--opening) (message "No match")) 'empty)
        ('expand (completion-region--expand data field answer))
        ('take (romacs-capf--install answer) (completion-region--take data field))
        ('draw (romacs-capf--install answer) (completion-region--draw data field))))))

(defun completion-region--check (action data field phase)
  (let* ((start (marker-position (car data)))
         (same (equal field completion-region--field))
         (shown (and same romacs-capf--position))
         (ask (if (eq action 'check) completion-in-region-mode--predicate
                (and (or shown (not same)) completion-region--provider)))
         (answer (if ask (funcall ask) t)))
    ;; A CAPF may probe by inserting and deleting text.  Use its fresh
    ;; answer if the field is intact, never the listing from before the edit.
    (when (and (eq data (romacs-capf--here)) (equal (cdr field) (cdr (romacs-capf--input))))
      (unless (= (car field) (buffer-chars-modified-tick))
        (setq same nil shown nil))
      (cond
       ;; A provider may have captured numeric bounds before output moved us.
       ((/= start (car data)) (setq completion-region--field nil))
       ((not answer) nil)
       ((and (not shown) (plist-get romacs-capf--properties :romacs-choose))
        (and same (romacs-capf--offer data field)))
       ((and same romacs-complete-loading)
        (unless (eq romacs-complete-loading 'failed)
          (when (and (eq action 'resume) (not romacs-capf--frame)) (romacs-capf--searching))
          'pending))
       (shown (or (= romacs-capf--position start) (completion-region--draw data field)))
       (t
        (when (eq (car-safe answer) completion-in-region--capf)
          (pcase-let ((`(,_ ,end ,table . ,props) (cdr answer)))
            (set-marker (cadr data) end)
            (setcdr (cdr data) (list table (plist-get props :predicate)))
            (setq romacs-capf--properties props)))
        (when (<= (point) (cadr data))
          (setq completion-region--field (romacs-capf--input))
          ;; The command checks lifetime.  Let redisplay show the edit
          ;; before searching the latest checked table.
          (if (and (eq action 'check) (eq phase 'stale) romacs-capf--frame (not same))
              'queued
            (romacs-capf--with-table
              (completion-region--match data completion-region--field (memq phase '(waiting searching)))))))))))

(defun completion-region--finish (data outcome)
  "Commit OUTCOME only to the region that began this step."
  ;; After output took a choice away, the first Return dismisses it.
  (when (and (memq outcome '(invalid empty)) (memq completion-region--missed '(refresh lost))
             (eq data (romacs-capf--here)))
    (setq outcome 'lost))
  (let ((next (completion-region--next completion-region--phase outcome completion-region--opening
                                       completion-in-region--data data)))
    (pcase (cdr next)
      ('dismiss
       (setq completion-region--phase 'lost)
       (completion-region--keys 'lost)
       (romacs-popup-hide romacs-capf--card))
      ('close (romacs-capf-cancel))
      ((or 'release 'keep 'wait 'retry 'schedule)
       (setq completion-region--phase (car next))
       (completion-region--keys (car next) completion-region--missed)
       ;; A reply may offer a sole match but must never edit on its own.
       (unless (eq (cdr next) 'retry) (setq completion-region--opening nil))
       (pcase (cdr next)
         ('wait
          (romacs-capf--waiting)
          (unless romacs-capf--frame (completion-region--defer 0.3)))
         ('schedule
          ;; Output before the search must not restore a choice for the old text.
          (setq romacs-capf--position nil)
          (with-current-buffer romacs-capf--card (romacs-complete--select -1))
          (completion-region--defer 0))
         ('retry (completion-region--defer)))
       (when-let* ((hint (plist-get romacs-capf--properties :romacs-hint)))
         (funcall hint (if (and (eq (car next) 'shown) (not completion-region--missed) (romacs-capf--chosen-p))
                           romacs-capf--map 'held)))))))

(defun completion-region--interrupted (event phase data start)
  ;; Give output moving the bounds one more pass.  Never loop on a
  ;; provider that edits its own input.
  (cond ((not (eq event 'timer)) 'edited)
        ((and (not (eq phase 'retrying)) (eq data (romacs-capf--here)) (/= start (car data))) 'moved)
        (t 'invalid)))

(defun completion-region-step (event)
  "Run one EVENT, including the lifetime check, under the same session guard."
  (when (eq event 'post)
    (setq completion-region--command nil)
    ;; A trigger supplies its new rows in post-command, before this hook.
    ;; With the same field and position there is no provider to ask again.
    (when (and (plist-get romacs-capf--properties :romacs-choose)
               (romacs-capf--settled-p) (= romacs-capf--position (car completion-in-region--data)))
      (setq event 'occupied)))
  (let* ((data completion-in-region--data)
         (phase completion-region--phase)
         (next (completion-region--next phase event completion-region--opening))
         (action (cdr next))
         (outcome 'invalid))
    (when action
      (setq completion-region--phase (car next))
      (unwind-protect
          (when (and (romacs-capf--here) (<= (car data) (point) (cadr data)))
            (let* ((start (marker-position (car data)))
                   (field (romacs-capf--input))
                   (result (romacs-capf--with-table
                            (pcase action
                              ('match (romacs-capf--setup data field))
                              ('search (when (equal field completion-region--field)
                                         (completion-region--match data field)))
                              ('refit (completion-region--draw data field))
                              ('replace (romacs-capf--offer data field))
                              ('take (completion-region--take data field))
                              (_ (completion-region--check action data field phase))))))
              (setq outcome
                    (cond ((eq result 'stale) 'late)
                          ((not (completion-region--current data (if result completion-region--field field)))
                           (completion-region--interrupted event phase data start))
                          ((eq result 'pending)
                           (if (and romacs-capf--frame
                                    (not (buffer-local-value 'romacs-complete--candidates romacs-capf--card)))
                               'searching 'pending))
                          ((memq result '(hidden queued empty)) result)
                          (result 'displayed)
                          (t 'invalid)))))
        (completion-region--finish data outcome))
      (if (eq outcome 'empty) (and (eq action 'search) 'empty) (not (eq outcome 'invalid))))))

(defun completion-region--callback (function &rest args)
  (when function
    (pcase-let ((`(,minibuffer-completion-table ,minibuffer-completion-predicate
                   ,completion-extra-properties ,completion-in-region-mode-predicate
                   ,completion--provider) completion--outer-context))
      (let ((completion--outer-context nil))
        (apply function args)))))

(defun completion-region--take (data input)
  (if-let* ((choose (plist-get romacs-capf--properties :romacs-choose)))
      (if (completion-region--notice-p) t
        (let ((row (romacs-capf--candidate)))
          (romacs-capf-cancel)
          (completion-region--callback choose row)))
    (completion-region--insert data input)))

(defun completion-region--insert (data input)
  (pcase-let* ((`(,start ,end ,table ,pred) data)
               (candidate (romacs-capf--candidate))
               (base (buffer-local-value 'romacs-complete--base romacs-capf--card))
               (result (if (string-empty-p base) candidate (concat base candidate)))
               (suffix (buffer-substring-no-properties (point) end))
               (field (completion-boundaries (buffer-substring-no-properties start (point)) table pred suffix))
               (valid (completion-region--current data input))
               (exact (and valid (= (length result) (car (completion-boundaries result table pred "")))))
               (stop (+ (point) (cdr field))))
    (when (and valid (completion-region--current data input)
               (eq candidate (romacs-capf--candidate)))
      (when (and (< stop end) (not (string-empty-p result))
                 (= (char-after stop) (aref result (1- (length result)))))
        (setq stop (1+ stop)))
      ;; The callback may kill its buffer.  Finish the atomic edit first,
      ;; retaining the undo position for a failed package edit.
      (let ((source (current-buffer)) (undo (unless (eq buffer-undo-list t) (prepare-change-group))) done)
        (setq completion-region--opening nil completion-region--field nil)
        (atomic-change-group (completion--replace start stop result))
        (unwind-protect
            (progn
              (when (eq data (romacs-capf--here))
                (unless exact (romacs-capf-cancel))
                (completion-region--callback (plist-get completion-extra-properties :exit-function)
                                             result (if exact 'exact 'finished)))
              (setq done t)
              (and exact 'stale))
          (when (and (not done) undo (buffer-live-p source)) (cancel-change-group undo)))))))

(defun completion-region--expand (data input answer)
  (pcase-let* ((`(,start ,end ,table ,pred) data)
               (`(,text . ,pos) (cdr input))
               (try (completion-try-completion text table pred pos)))
    (when (completion-region--current data input)
      (if (input-pending-p) 'stale
        (setq completion-region--opening nil)
        (if (or (not (consp try)) (equal text (car try)))
            (progn (romacs-capf--install answer) (completion-region--draw data input))
          (completion--replace start end (car try))
          (when (eq data (romacs-capf--here)) (goto-char (+ start (cdr try))))
          'stale)))))

(defun romacs-capf--hooks (on)
  (let ((change (if on #'add-hook #'remove-hook)))
    (funcall change 'minibuffer-setup-hook #'romacs-capf-cancel)
    (funcall change 'pre-command-hook #'romacs-capf--before)
    (funcall change 'window-selection-change-functions #'romacs-capf--selection)
    (funcall change 'window-buffer-change-functions #'romacs-capf--selection)
    (funcall change 'window-size-change-functions #'romacs-capf--refit)
    (funcall change 'window-configuration-change-hook #'romacs-capf--refit)
    (funcall change 'window-scroll-functions #'romacs-capf--refit)
    (funcall change 'romacs-floater-hide-functions #'romacs-capf--hidden)
    (funcall change 'delete-frame-functions #'romacs-capf--deleted)
    (pcase-dolist (`(,hook ,fn) '((after-change-functions completion-region--changed)
                                  (kill-buffer-hook romacs-capf-cancel)
                                  (change-major-mode-hook romacs-capf-cancel)
                                  (minibuffer-exit-hook romacs-capf-cancel)
                                  (text-scale-mode-hook completion-region--defer)
                                  (romacs-input-after-fit-hook romacs-capf--refit)))
      (if on (add-hook hook fn nil t) (remove-hook hook fn t)))))

(defun romacs-capf-cancel ()
  "Close the card, keeping the text as typed."
  (interactive)
  (when romacs-capf--source
    (with-current-buffer (if (buffer-live-p romacs-capf--source) romacs-capf--source (current-buffer))
      (completion-in-region-mode -1))))

(defun romacs-capf--close ()
  (with-current-buffer (if (buffer-live-p romacs-capf--source) romacs-capf--source (current-buffer))
    (romacs-capf--hooks nil)
    (kill-local-variable 'romacs-complete-loading)
    (completion-region--keys nil nil)
    (when completion-region--timer (cancel-timer completion-region--timer))
    (setq romacs-capf--window nil romacs-capf--source nil completion-region--field nil
          romacs-capf--frame nil completion-region--opening nil completion-region--timer nil completion-region--phase nil
          completion-region--command nil completion-region--provider nil
          romacs-capf--properties nil romacs-capf--listing nil romacs-capf--ignored nil romacs-capf--side nil)
    (romacs-gesture-end romacs-capf--card)
    (with-current-buffer romacs-capf--card
      (erase-buffer)
      (dolist (sym '(romacs-complete--shown romacs-complete--candidates romacs-complete--input
                     romacs-complete--groups romacs-complete--titles romacs-complete--note-column
                     romacs-complete--allow-prompt romacs-complete--total
                     romacs-complete--metadata romacs-complete--hilit romacs-complete--scroll
                     romacs-complete--base romacs-complete--index romacs-complete--lock-candidate))
        (kill-local-variable sym)))
    (romacs-popup-hide romacs-capf--card)))

(defun romacs-capf--hidden (_frame buffer)
  (when (eq buffer romacs-capf--source) (romacs-capf-cancel)))

(defun romacs-capf--selection (_frame)
  (unless (romacs-capf--selected-p) (romacs-capf-cancel)))

(defun romacs-capf--deleted (frame)
  (when (memq frame (list (window-frame romacs-capf--window) romacs-capf--frame))
    (romacs-capf-cancel)))

(defun romacs-capf--refit (&optional object &rest _)
  (when (and (or (not (windowp object)) (eq object romacs-capf--window)) (romacs-capf--settled-p))
    (completion-region-step 'timer)))

(defun romacs-capf--ready ()
  (and (eq completion-region--phase 'shown) (romacs-capf--settled-p)))

(defun romacs-capf--settled-p ()
  (and (memq completion-region--phase '(shown hidden)) (romacs-capf--here)
       (equal completion-region--field (romacs-capf--input))))

(defun romacs-capf--before ()
  "Let an unchosen Return run without a card."
  (setq completion-region--command this-command)
  (when (or (not (eq (window-buffer) romacs-capf--source))
            (eq completion-region--phase 'lost)
            (and (memq last-command-event '(13 return))
                 (not (memq this-command '(ignore romacs-capf-cancel)))
                 (not (eq (indirect-function this-command) (indirect-function 'romacs-capf-accept)))))
    (romacs-capf-cancel)))

(defun romacs-capf--unmatched-tab ()
  "Run the source's TAB if this key would have arrived after the card closed."
  (when (and (memq last-command-event '(9 tab)) (not completion-in-region-mode))
    (let ((command (or (key-binding (vector last-command-event)) (key-binding "\t"))))
      (when (and (commandp command)
                 (not (eq (indirect-function command) (indirect-function 'romacs-capf-accept))))
        (setq this-command command)
        (command-execute command)))))

(defun romacs-capf--command-ready (action)
  "Finish a queued search before ACTION can use its rows.
A click belongs to the old rows.  Return after outside output also
needs its choice restored by name."
  (when-let* ((data (romacs-capf--here)))
    (let* ((queued (eq completion-region--phase 'queued))
           (refresh (and (eq action 'accept) (eq completion-region--missed 'refresh)))
           (result (when (or queued refresh) (completion-region-step 'timer))))
      (cond
       ((and (eq result 'empty) (eq action 'accept)) (romacs-capf--unmatched-tab) nil)
       ((not (eq data (romacs-capf--here))) nil)
       ((and queued (eq action 'click)) nil)
       ((and (romacs-capf--ready) (not (completion-region--notice-p))
             (or (not refresh) (romacs-capf--chosen-p))) t)
       (refresh (romacs-capf-cancel) nil)
       ((eq action 'move) (completion-region--keys completion-region--phase 'missed) nil)))))

(defun romacs-capf-next (&optional n)
  "Choose the next row, moving N rows."
  (interactive "p")
  (when (romacs-capf--command-ready 'move)
    (with-current-buffer romacs-capf--card
      (romacs-complete--goto (mod (romacs-capf--row (or n 1)) romacs-complete--total)))
    (setq completion-region--missed nil)
    (romacs-capf--refit)))

(defun romacs-capf-previous (&optional n)
  "Choose the preceding row, moving N rows."
  (interactive "p")
  (romacs-capf-next (- (or n 1))))

(defun romacs-capf-accept ()
  "Take the chosen row or, with TAB, the offered row."
  (interactive)
  (when (romacs-capf--command-ready 'accept) (completion-region-step 'accept)))

(defun romacs-capf-mouse-press (event)
  "Choose the row pressed by EVENT without leaving the source."
  (declare (completion ignore))
  (interactive "e")
  (with-current-buffer romacs-capf--source
    (when (and (romacs-capf--command-ready 'click)
               (with-current-buffer romacs-capf--card (romacs-complete-mouse--hold event)))
      (setq completion-region--missed nil)
      (romacs-capf--refit))))

(defun romacs-capf-mouse-choose (event)
  "Take the row where EVENT completes a click."
  (declare (completion ignore))
  (interactive "e")
  (with-current-buffer romacs-capf--source
    (if (romacs-capf--command-ready 'click)
        (when (with-current-buffer romacs-capf--card (romacs-complete-mouse--choose-p event))
          (completion-region-step 'accept))
      (romacs-gesture-end romacs-capf--card))))

(defun romacs-capf-mouse-wheel (event)
  "Move through the choices by the wheel distance in EVENT."
  (declare (completion ignore))
  (interactive "e")
  (with-current-buffer romacs-capf--source
    (let ((romacs-complete-scroll-margin 0))
      (when (and (romacs-capf--command-ready 'wheel)
                 (with-current-buffer romacs-capf--card
                   (romacs-complete--scroll-by (romacs-floater-wheel-lines event)
                                               (count-lines (point-min) (point-max)) t)))
        (setq completion-region--missed nil)
        (romacs-capf--refit)))))

(defvar romacs-capf--mouse-map
  (romacs-complete-mouse--map #'romacs-capf-mouse-press #'romacs-capf-mouse-choose
                              #'romacs-capf-mouse-wheel))

(defun romacs-capf--begin (start end table pred)
  (if romacs-capf--source (romacs-capf-cancel)
    (when completion-in-region-mode (completion-in-region-mode -1)))
  (when (minibuffer--completions-visible)
    (remove-hook 'after-change-functions #'completions--after-change t)
    (minibuffer-hide-completions))
  (let ((data (list (copy-marker start) (copy-marker end t) table pred)))
    (setq romacs-capf--source (current-buffer) romacs-capf--window (selected-window)
          romacs-capf--listing (list nil)
          romacs-capf--card (get-buffer-create " *completion at point*")
          romacs-capf--properties completion-extra-properties completion-in-region--data data)
    (setq completion-region--command this-command
          completion-region--opening t completion-region--field (romacs-capf--input)
          completion-region--provider (and (eq completion--provider completion-in-region-mode-predicate) completion--provider))
    (completion-region-step 'open)))

(defun romacs-capf--setup (data field)
  (romacs-capf--hooks t)
  (with-current-buffer romacs-capf--card
    (use-local-map romacs-capf--mouse-map)
    (setq-local romacs-layer-choice t
                face-remapping-alist (append '((shadow romacs-complete-note)
                                               (romacs-complete-multiline romacs-complete-note))
                                             (romacs-complete--row-faces nil))
                truncate-lines t cursor-type nil mode-line-format nil
                header-line-format nil tab-line-format nil buffer-undo-list t))
  (let ((completion-in-region-mode-predicate (or completion-in-region-mode-predicate #'always)))
    (completion-in-region-mode 1))
  (when (eq data (romacs-capf--here))
    (completion-region--keys 'running nil)
    (when (completion-region--current data field)
      (if (plist-get romacs-capf--properties :romacs-choose)
          (romacs-capf--offer data field)
        (completion-region--match data field)))))

(defun completion-region-offering-p (choose)
  "Whether the current buffer owns a card with handler CHOOSE."
  (and (eq (current-buffer) romacs-capf--source) (eq choose (plist-get romacs-capf--properties :romacs-choose))))

(defun completion-region-offer (start rows choose top &optional hint map)
  "Offer already ranked ROWS from START to point, anchored above TOP.
The trigger chose the first row.  CHOOSE takes a (LABEL NOTE ACTION)
row instead of inserting its label.  A sole ignore action is a notice.
If visible actions disappear without an edit, Return dismisses the
trigger once.  An empty result or no room at opening leaves Return alone.
MAP supplies caller bindings over the card's keys.
HINT receives the active choice map or `held' while Return is ignored."
  (if (completion-region-offering-p choose)
      (progn
        (set-marker (car completion-in-region--data) start)
        (set-marker (cadr completion-in-region--data) (point))
        (setf (nth 2 completion-in-region--data) rows)
        (completion-region-step 'replace))
    (let ((completion-extra-properties (list :romacs-choose choose :romacs-top top :romacs-hint hint :romacs-map map))
          (completion-in-region-mode-predicate #'always))
      (romacs-capf--begin start (point) rows nil))))

(defun romacs-capf--offer (data field)
  (let ((same (equal (cdr field) (cdr completion-region--field)))
        (rows (vconcat (nth 2 data))))
    (unless same (setf (plist-get romacs-capf--properties :romacs-seen) nil))
    (setq completion-region--field field completion-region--missed nil)
    (with-current-buffer romacs-capf--card
      (unless same
        (setq romacs-complete--lock-candidate nil)
        (romacs-complete--reset-column)
        (romacs-complete--fit-scroll))
      (setq romacs-complete--index
            (cond ((or (zerop (length rows)) (eq (nth 2 (aref rows 0)) #'ignore)) -1)
                  ((not romacs-complete--lock-candidate) 0)
                  ((< romacs-complete--index 0) -1)
                  (t (or (seq-position rows (romacs-capf--candidate) #'equal) -1)))
            romacs-complete--candidates rows romacs-complete--total (length rows)))
    (if (input-pending-p)
        (progn
          (setq romacs-capf--position nil)
          (completion-region--keys 'stale)
          'stale)
      (completion-region--draw data field))))

(defun romacs-complete-at-point (start end table &optional pred)
  "Complete START to END with TABLE and PRED, offering matches beside point."
  (if (or noninteractive (not (display-graphic-p))
          (not (eq (current-buffer) (window-buffer))))
      (completion--in-region start end table pred)
    (romacs-capf--begin start end table pred)))

(provide 'completion-region)
;;; completion-region.el ends here
