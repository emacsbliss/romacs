;;; romacs-problems-display.el --- Marks, margins, inline diagnostics and Eldoc  -*- lexical-binding: t; -*-

;; Copyright (C) 2003-2026 Free Software Foundation, Inc.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Draws problems: marks in the text, fringe and margin indicators, and
;; messages at line ends.  The flymake- options set how they look.
;; Adapted from GNU flymake.el.

;;; Code:

(require 'romacs-problems-check)
(require 'compile)

(defcustom flymake-error-bitmap '(flymake-double-exclamation-mark
                                  flymake-error-fringe)
  "Fringe bitmap or (BITMAP FACE) for errors.
See `fringe-bitmaps' and `flymake-fringe-indicator-position'."
  :group 'flymake
  :version "31.1"
  :type '(choice (symbol :tag "Bitmap")
                 (list :tag "Bitmap and face"
                       (symbol :tag "Bitmap")
                       (face :tag "Face"))))

(defcustom flymake-warning-bitmap '(exclamation-mark flymake-warning-fringe)
  "Fringe bitmap or (BITMAP FACE) for warnings.
See `fringe-bitmaps' and `flymake-fringe-indicator-position'."
  :group 'flymake
  :version "31.1"
  :type '(choice (symbol :tag "Bitmap")
                 (list :tag "Bitmap and face"
                       (symbol :tag "Bitmap")
                       (face :tag "Face"))))

(defcustom flymake-note-bitmap '(exclamation-mark flymake-note-fringe)
  "Fringe bitmap or (BITMAP FACE) for info notes.
See `fringe-bitmaps' and `flymake-fringe-indicator-position'."
  :group 'flymake
  :version "31.1"
  :type '(choice (symbol :tag "Bitmap")
                 (list :tag "Bitmap and face"
                       (symbol :tag "Bitmap")
                       (face :tag "Face"))))

(defcustom flymake-fringe-indicator-position 'left-fringe
  "The position to put Flymake fringe indicator.
The value can be nil (do not use indicators), `left-fringe' or `right-fringe'.
See `flymake-error-bitmap' and `flymake-warning-bitmap'."
  :group 'flymake
  :version "24.3"
  :type '(choice (const left-fringe)
		 (const right-fringe)
		 (const :tag "No fringe indicators" nil)))

(defcustom flymake-indicator-type 'auto
  "Show bitmaps in fringes, text in margins, or just marks with nil.
The default `auto' prefers fringes.  See `flymake-autoresize-margins'."
  :group 'flymake
  :version "31.1"
  :type '(choice (const :tag "Use Fringes" fringes)
                 (const :tag "Use Margins" margins)
                 (const :tag "Use fringes if possible, otherwise margins" auto)
                 (const :tag "No indicators" nil)))

(defcustom flymake-margin-indicators-string
  '((error "‼" compilation-error)
    (warning "!" compilation-warning)
    (note "!" compilation-info))
  "Margin indicators as (TYPE STRING FACE) entries.  FACE is optional.
See `flymake-margin-indicator-position'.  Use !! when ‼ cannot display."
  :group 'flymake
  :version "30.1"
  :type '(repeat :tag "Error types lists"
                 (list :tag "String and face for error types"
                       (symbol :tag "Error type")
                       (string :tag "String")
                       (face :tag "Face"))))

(defcustom flymake-autoresize-margins t
  "If non-nil, automatically resize margin-width.

Only relevant if `flymake-indicator-type' is set to `margins' or `auto'."
  :group 'flymake
  :version "30.1"
  :type 'boolean)

(defcustom flymake-margin-indicator-position 'left-margin
  "The position to put Flymake margin indicator.
The value can be nil (do not use indicators), `left-margin' or `right-margin'.
See `flymake-margin-indicators-string'."
  :group 'flymake
  :version "30.1"
  :type '(choice (const left-margin)
                 (const right-margin)
                 (const :tag "No margin indicators" nil)))

(define-fringe-bitmap 'flymake-double-exclamation-mark
  [0 0 0 0 102 102 102 102 102 102 102 102 0 102 0 0 0])

(defface flymake-error
  '((((supports :underline (:style wave)))
     :underline (:style wave :color "Red1"))
    (t
     :inherit error))
  "Face used for marking error regions."
  :group 'flymake
  :version "24.4")

(defface flymake-warning
  '((((supports :underline (:style wave)))
     :underline (:style wave :color "DarkOrange"))
    (t
     :inherit warning))
  "Face used for marking warning regions."
  :group 'flymake
  :version "24.4")

(defface flymake-note
  '((((supports :underline (:style wave)))
     :underline (:style wave :color "deep sky blue"))
    (t
     :inherit warning))
  "Face used for marking note regions."
  :group 'flymake
  :version "26.1")

(defface flymake-error-echo
  '((t :inherit compilation-error))
  "Face used for showing summarized descriptions of errors."
  :group 'flymake
  :package-version '(Flymake . "1.3.4"))

(defface flymake-warning-echo
  '((t :inherit compilation-warning))
  "Face used for showing summarized descriptions of warnings."
  :group 'flymake
  :package-version '(Flymake . "1.3.4"))

(defface flymake-note-echo
  '((t :inherit compilation-info))
  "Face used for showing summarized descriptions of notes."
  :group 'flymake
  :package-version '(Flymake . "1.3.4"))

(defface flymake-inline-annotation-face
  '((t :height 0.85))
  "Face used for inline diagnostics text.
See variable `flymake-inline-diagnostics'."
  :group 'flymake
  :package-version '(Flymake . "1.4.5"))

(defface flymake-error-inline
  '((t :inherit (flymake-inline-annotation-face compilation-error)))
  "Face for error annotations in the buffer."
  :group 'flymake
  :package-version '(Flymake . "1.4.5"))

(defface flymake-warning-inline
  '((t :inherit (flymake-inline-annotation-face compilation-warning)))
  "Face for warning annotations in the buffer."
  :group 'flymake
  :package-version '(Flymake . "1.4.5"))

(defface flymake-note-inline
  '((t :inherit (flymake-inline-annotation-face compilation-info)))
  "Face for note annotations in the buffer."
  :group 'flymake
  :package-version '(Flymake . "1.4.5"))

(defface flymake-eol-information-face
  '((t :inherit (flymake-inline-annotation-face)
       :box nil
       :slant italic))
  "Face used for information about end-of-line diagnostics."
  :group 'flymake
  :package-version '(Flymake . "1.3.6"))

(defface flymake-error-fringe '((t :inherit compilation-error))
  "Face used by default in the `flymake-error-bitmap'."
  :group 'flymake
  :version "31.1"
  :package-version '(Flymake . "1.4.4"))

(defface flymake-warning-fringe '((t :inherit compilation-warning))
  "Face used by default in the `flymake-warning-bitmap'."
  :group 'flymake
  :version "31.1"
  :package-version '(Flymake . "1.4.4"))

(defface flymake-note-fringe '((t :inherit compilation-info))
  "Face used by default in the `flymake-note-bitmap'."
  :group 'flymake
  :version "31.1"
  :package-version '(Flymake . "1.4.4"))

(define-obsolete-variable-alias 'flymake-show-diagnostics-at-end-of-line
  'flymake-inline-diagnostics "32.1")

(defcustom flymake-inline-diagnostics nil
  "How Flymake styles diagnostic text in the buffer itself.

The following values designating styles are possible:

- `nil': no diagnostic info is added in the buffer;
- `eol': diagnostic information is shown at the end of line;
- `short': like `eol' but only the most severe diagnostic is considered;
- `fancy': layout diagnostic information below the affected line with
  Unicode graphics.
- An alist ((WHERE . HOW) ...) where WHERE is `current', `current-line'
  or t.  `current' selects the style for diagnostics that point is on;
  `current-line' selects the style used for diagnostic on the same line
  as point; and t selects the style used for every other diagnostic.  If
  both `current' and `current-line' are given, `current' takes
  precedence.  HOW is one of the symbols above.

Regardless of styles, see variable `flymake-diagnostic-format-alist' for
exactly which elements of information are included for each possibility."
  :group 'flymake
  :type
  '(choice
    (const :tag "No inline diagnostics" nil)
    (const :tag "All diagnostics inlined at end of line" eol)
    (const :tag "Most severe diagnostic inlined at end of line" short)
    (const :tag "All diagnostics laid out with Unicode graphics" fancy)
    (alist
     :tag "Different inlining styles depending on situation"
     :key-type (choice (const :tag "Diagnostics near point" current)
                       (const :tag "Diagnostics on current line" current-line)
                       (const :tag "Every other diagnostic" t))
     :value-type (choice (const :tag "No inline diagnostics" nil)
                         (const :tag "All diagnostics" eol)
                         (const :tag "Only the most severe" short)
                         (const :tag "Fancy Unicode graphics" fancy))))
  :package-version '(Flymake . "1.4.5"))

(define-obsolete-face-alias 'flymake-warnline 'flymake-warning "26.1")
(define-obsolete-face-alias 'flymake-errline 'flymake-error "26.1")
(define-obsolete-face-alias 'flymake-end-of-line-diagnostics-face
  'flymake-inline-annotation-face "32.1")
(define-obsolete-face-alias 'flymake-error-echo-at-eol
  'flymake-error-inline "32.1")
(define-obsolete-face-alias 'flymake-warning-echo-at-eol
  'flymake-warning-inline "32.1")
(define-obsolete-face-alias 'flymake-note-echo-at-eol
  'flymake-note-inline "32.1")

(defcustom flymake-diagnostic-format-alist
  '((:help-echo . (origin code oneliner))
    (:inline-eol . (oneliner code))
    (:inline-short . (oneliner))
    (:inline-fancy . (oneliner code))
    (:eldoc . (origin code message))
    (:eldoc-echo . (origin code oneliner))
    (t . (origin code oneliner)))
  "Parts to show at each destination, in order.
Use origin, code, message or oneliner (first line).  The destination t
is the fallback.  Inline keys match `flymake-inline-diagnostics'.
Help echoes also appear when navigating.  Eldoc uses :eldoc-echo
when only one line fits."
  :group 'flymake
  :package-version '(Flymake . "1.4.0")
  :type '(alist :key-type (choice (const :help-echo)
                                  (const :inline-eol)
                                  (const :inline-short)
                                  (const :inline-fancy)
                                  (const :eldoc)
                                  (const :eldoc-echo)
                                  (const t))
                :value-type (set (const origin)
                                 (const code)
                                 (const message)
                                 (const oneliner))))

(defun romacs-problems--format-diagnostic (diag destination face-prop)
  (when (eq destination :eol) (setq destination :inline-eol)) ;; backward compat
  (let ((txt (romacs-problems-diagnostic-text
              diag (alist-get destination flymake-diagnostic-format-alist
                              (alist-get t flymake-diagnostic-format-alist
                                         '(origin code message))))))
    (if face-prop
        (propertize txt 'face
                    (romacs-problems--type-property
                     (romacs-problem-type diag) face-prop
                     'flymake-error))
      txt)))

(defun romacs-problems-diagnostic-oneliner (diag &optional nopaintp)
  "Return one line for DIAG, with its echo face unless NOPAINTP."
  (let ((txt (romacs-problems-diagnostic-text diag '(origin code oneliner))))
    (if nopaintp txt
      (propertize txt 'face
                  (romacs-problems--type-property
                   (romacs-problem-type diag) 'echo-face 'flymake-error)))))

(pcase-dolist (`(,type ,level ,category ,bitmap ,face ,inline)
                '((:error error flymake-error flymake-error-bitmap flymake-error-echo flymake-error-echo-at-eol)
                  (:warning warning flymake-warning flymake-warning-bitmap flymake-warning-echo flymake-warning-echo-at-eol)
                  (:note note flymake-note flymake-note-bitmap flymake-note-echo flymake-note-echo-at-eol)))
  (put type 'flymake-category category)
  (put category 'face category)
  (put category 'flymake-bitmap bitmap)
  (put category 'flymake-margin-string (alist-get level flymake-margin-indicators-string))
  (put category 'severity (warning-numeric-level (if (eq level 'note) :debug type)))
  (put category 'mode-line-face face)
  (put category 'echo-face face)
  (put category 'eol-face inline)
  (put category 'flymake-type-name (symbol-name level)))

(defun romacs-problems--help-echo (window _overlay position)
  "What the diagnostics at POSITION in WINDOW say, for the mouse."
  (with-selected-window window
    (mapconcat (lambda (diag) (romacs-problems--format-diagnostic diag :help-echo 'echo-face))
               (romacs-problems position)
               "\n")))

(defun romacs-problems--indicator (type)
  "The string that shows TYPE's indicator in the fringe or the margin."
  (propertize
   "!" 'display
   (if (eq flymake-indicator-type 'auto)
       `((when (romacs-problems--suitably-fringed-p) . ,(romacs-problems--bs-display type 'fringes))
         (when (not (romacs-problems--suitably-fringed-p)) . ,(romacs-problems--bs-display type 'margins)))
     (romacs-problems--bs-display type flymake-indicator-type))))

(defun romacs-problems--overlay-properties (type own)
  "The overlay properties of a diagnostic of TYPE with its OWN, an alist.
Of two values for one property the last holds, as when each is put."
  (let* ((given (append (reverse own)
                        ;; Of these the first of two holds.
                        (reverse (romacs-problems--type-property type 'flymake-overlay-control))
                        (alist-get type flymake-diagnostic-types-alist)))
         (default (lambda (property value)
                    (unless (assq property given)
                      (list (cons property (romacs-problems--type-property type property value))))))
         (severity (or (cdr (assq 'severity (reverse given)))
                       (romacs-problems--type-property type 'severity (warning-numeric-level :error)))))
    (append `((category . ,(romacs-problems--type-property type 'flymake-category)))
            given
            (funcall default 'face 'flymake-error)
            (unless (assq 'before-string given)
              (list (cons 'before-string
                          (romacs-problems--type-property type 'before-string (romacs-problems--indicator type)))))
            (funcall default 'help-echo #'romacs-problems--help-echo)
            (funcall default 'severity (warning-numeric-level :error))
            ;; (PRIMARY . SECONDARY), not to clash with the `region' face (bug#34022).
            (funcall default 'priority (cons nil (+ 40 severity)))
            '((flymake-overlay . t)))))

(defun romacs-problems--settle-looks (diags)
  "Give each of DIAGS its level and overlay properties, from its type now."
  (let ((looks (make-hash-table :test #'equal)))
    (dolist (diag diags)
      (let* ((type (or (romacs-problem-type diag) :error))
             (own (romacs-problem-overlay-properties diag))
             (look (with-memoization (gethash (if own (cons type own) type) looks)
                     (cons (romacs-problems--level type) (romacs-problems--overlay-properties type own)))))
        (setf (romacs-problem-level diag) (car look)
              (romacs-problem-properties diag) (cdr look))))))

(defvar-local romacs-problems--eol-current-overlay nil
  "Eol overlay, if any, currently styled for the diagnostic at point.")

(defvar-local romacs-problems--annotations nil
  "The overlays that show diagnostics after this buffer's lines.")

(defun romacs-problems--prepare-display ()
  "Prepare margins for diagnostics in the displaying window."
  (when-let* (((and (eq flymake-indicator-type 'auto) flymake-autoresize-margins))
              (window (romacs-problems--window))
              ((not (romacs-problems--suitably-fringed-p window))))
    (romacs-problems--resize-margins)))

(defun romacs-problems--eldoc-texts (diags destination)
  "What DIAGS say at DESTINATION, a line each, after a glyph of its severity."
  (mapconcat
   (lambda (diag)
     (let* ((name (romacs-problem-level diag))
            (face (romacs-problems--type-property (romacs-problem-type diag) 'echo-face 'flymake-error-echo))
            (glyph (and (fboundp 'romacs-icon) (romacs-icon name face))))
       (propertize (concat glyph (and glyph " ") (string-trim-left (romacs-problems--format-diagnostic diag destination nil)))
                   'wrap-prefix (and glyph (make-string (1+ (string-width glyph)) ?\s)))))
   diags "\n"))

(defun romacs-problems-eldoc (report-doc &rest _)
  "Document diagnostics at point.
Intended for `eldoc-documentation-functions' (which see)."
  (when-let* ((diags (romacs-problems (point))))
    (funcall report-doc
             (romacs-problems--eldoc-texts diags :eldoc)
             :echo (romacs-problems--eldoc-texts diags :eldoc-echo))))

(cl-defun romacs-problems--update-current-eol-overlay
    (&aux style-entry (fid flymake-inline-diagnostics)
          (old-o romacs-problems--eol-current-overlay))
  "Maybe paint nearby eol diagnostics with special `current-*' styles."
  (when (and (consp fid)
             (setq style-entry (or (assoc 'current fid)
                                   (assoc 'current-line fid)))
             (not (region-active-p))
             (not flymake-timer))
    (cl-loop
     for style = (cdr style-entry)
     for o in (overlays-at (line-end-position))
     for src-ovs = (overlay-get o 'flymake-eol-source-overlays)
     when (and src-ovs
               (or (eq (car style-entry) 'current-line)
                   (cl-some (lambda (o) (<= (overlay-start o) (point)
                                            (overlay-end o)))
                            src-ovs)))
     do
     (unless (eq o old-o)
       (when (and old-o (overlay-buffer old-o))
         (overlay-put old-o 'display (romacs-problems--eol-overlay-summary old-o)))
       (overlay-put o 'display (romacs-problems--eol-overlay-summary o style))
       (setq romacs-problems--eol-current-overlay o))
     (cl-return-from romacs-problems--update-current-eol-overlay))
    (when old-o
      (overlay-put old-o 'display (romacs-problems--eol-overlay-summary old-o))
      (setq romacs-problems--eol-current-overlay nil))))

(defun romacs-problems-clear-annotations (&optional clone)
  "Forget this buffer's inline text.
In a CLONE leave the original buffer's overlays alone."
  (unless clone (mapc #'delete-overlay romacs-problems--annotations))
  (setq romacs-problems--annotations nil romacs-problems--eol-current-overlay nil))

(defun romacs-problems--annotate-lines ()
  "Show this buffer's diagnostics after their lines anew.
`flymake-inline-diagnostics' says whether and how."
  (romacs-problems-clear-annotations)
  (romacs-problems--follow-annotations flymake-inline-diagnostics)
  (when flymake-inline-diagnostics
    (save-restriction
      (widen)
      (let ((lines (make-hash-table)))
        (dolist (diag (romacs-problems))
          (let ((mark (romacs-problem-overlay diag)))
            (push mark (gethash (save-excursion (goto-char (overlay-start mark)) (line-end-position)) lines))))
        (maphash #'romacs-problems--annotate-line lines))
      (romacs-problems--update-current-eol-overlay))))

(defun romacs-problems--annotate-line (end marks)
  "Show what MARKS, those of the line that ends at END, say after it."
  (let ((annotation (make-overlay end (min (1+ end) (point-max)) nil t nil)))
    (overlay-put annotation 'flymake-overlay t)
    (overlay-put annotation 'flymake--eol-overlay t)
    (overlay-put annotation 'flymake-eol-source-overlays marks)
    (overlay-put annotation 'evaporate (< end (point-max)))
    (overlay-put annotation 'display (romacs-problems--eol-overlay-summary annotation))
    (push annotation romacs-problems--annotations)))

(defun romacs-problems--follow-annotations (follow)
  "Keep annotations by their lines and point as either moves, if FOLLOW."
  (let ((set (if follow #'add-hook #'remove-hook)))
    (apply set 'after-change-functions 'romacs-problems--keep-annotations (if follow '(nil t) '(t)))
    (apply set 'post-command-hook 'romacs-problems--update-current-eol-overlay (if follow '(nil t) '(t)))))

(defun romacs-problems--keep-annotations (start stop length)
  "Keep annotations after their lines when a line is broken in two.
START, STOP and LENGTH are as in `after-change-functions'."
  (when (zerop length)
    (save-excursion
      (goto-char start)
      (when-let* ((probe (search-forward "\n" stop t))
                  (annotations (cl-remove-if-not
                                (lambda (overlay)
                                  (let ((first (cl-loop for mark in (overlay-get overlay 'flymake-eol-source-overlays)
                                                        minimizing (overlay-start mark))))
                                    (and first (< first (1- probe)))))
                                (overlays-at (line-end-position)))))
        (goto-char start)
        (let ((end (line-end-position)))
          (dolist (overlay annotations) (move-overlay overlay end (1+ end))))))))

(defun romacs-problems--eol-default-style ()
  "The inline style away from point."
  (if (consp flymake-inline-diagnostics)
      (alist-get t flymake-inline-diagnostics)
    flymake-inline-diagnostics))

(cl-defun romacs-problems--eol-overlay-summary
    (overlay &optional (style (romacs-problems--eol-default-style)))
  "Show the problems on OVERLAY's line using STYLE."
  (when style
    (let* ((marks (overlay-get overlay 'flymake-eol-source-overlays))
           (diags (cl-sort (mapcar (lambda (mark) (overlay-get mark 'flymake-diagnostic)) marks)
                           #'> :key (lambda (d) (romacs-problems--severity (romacs-problem-type d)))))
           (destination (pcase style ('short :inline-short) ('fancy :inline-fancy) (_ :inline-eol)))
           (summarize (lambda (d) (romacs-problems--format-diagnostic d destination 'eol-face)))
           (summary
            (pcase style
              ('short (concat (funcall summarize (car diags))
                              (when (cdr diags)
                                (concat " " (propertize (format "(%s more)" (length (cdr diags)))
                                                        'face 'flymake-eol-information-face)))))
              ('fancy (romacs-problems--eol-draw-fancy diags summarize))
              ('eol (mapconcat summarize diags " ")))))
      (when summary
        (concat (propertize " " 'cursor t) " " summary "\n")))))

(defun romacs-problems--pad (offset)
  "Move OFFSET characters from here, padding the line with spaces as needed."
  (let ((end (line-end-position)) (target (+ (point) offset)))
    (goto-char (min end target))
    (when (> target end) (insert (make-string (- target end) ?\s)))))

(defun romacs-problems--draw-label (text face column height left right)
  "Draw a leader from COLUMN past HEIGHT lines to TEXT between LEFT and RIGHT."
  (goto-char (point-min))
  (let ((inhibit-field-text-motion t))
    (dotimes (_ height)
      (romacs-problems--pad column)
      (let ((branch (memq (char-before) '(?╰ ?├))))
        (delete-char -1)
        (insert (propertize (if branch "├" "│") 'face face)))
      (forward-line)
      (when (eobp) (insert "\n")))
    (romacs-problems--pad column)
    (delete-char -1)
    (insert (propertize "╰" 'face face)
            (propertize (make-string (- left column 1) ?─) 'face face) " ")
    (let ((rect (with-temp-buffer
                  (insert text)
                  (let ((fill-column (- right left)))
                    (fill-paragraph)
                    (forward-line 0)
                    (romacs-problems--pad fill-column)
                    (extract-rectangle (point-min) (point-max))))))
      (insert-rectangle rect)
      (+ height (length rect)))))

(cl-defun romacs-problems--eol-draw-fancy (diags summarize-fn &aux (buffer (current-buffer)))
  (with-temp-buffer
    (cl-loop
     with sorted = (cl-sort diags #'> :key #'romacs-problem-beg)
     for diag in sorted
     for text = (funcall summarize-fn diag)
     for beg = (romacs-problem-beg diag)
     for prev-line-beg-col = nil then line-beg-col
     for line-beg-col =
     ;; Where it is marked: one found from another buffer names the file.
     (with-current-buffer buffer
       (save-excursion (goto-char beg) (1+ (current-column))))
     for height-to-clear = 0 then ret
     for prev-adjust = 0 then adjust
     for adjust = (+ prev-adjust (if (eql line-beg-col prev-line-beg-col) 0 2))
     for face = `(:foreground
                  ,(face-attribute
                    (or (get-text-property 0 'face text)
                        'flymake-error)
                    :foreground nil t))
     for text-beg-col = (max (- (max 25 (+ line-beg-col 3)) adjust) (+ line-beg-col 1))
     for text-end-col = (max 80 (+ text-beg-col 50))
     for ret = (romacs-problems--draw-label
                text
                face
                line-beg-col
                height-to-clear
                text-beg-col
                text-end-col))
    (concat " \n" (buffer-string))))


;;; Margins and fringes

(defvar-local romacs-problems--original-margin-width nil
  "Store original margin width.
Used by `romacs-problems--resize-margins' for restoring original margin width
when flymake is turned off.")

(defun romacs-problems--suitably-fringed-p (&optional window)
  "Tell if WINDOW is suitably fringed-up for Flymake."
  (cl-case flymake-fringe-indicator-position
    (left-fringe (< 0 (nth 0 (window-fringes window))))
    (right-fringe (< 0 (nth 1 (window-fringes window))))))

(defun romacs-problems--bs-display (type where)
  "Return a `display' spec for an overlay's `before-string'.
The overlay will represent a diagnostic of type TYPE.  WHERE is the
symbol `fringes' or the symbol `margins'."
  (let* ((indicator (romacs-problems--type-property
                     type
                     (cl-case where
                       (fringes 'flymake-bitmap)
                       (margins 'flymake-margin-string))
                     (alist-get 'bitmap (alist-get type ; backward compat
                                                   flymake-diagnostic-types-alist))))
         (value (if (symbolp indicator)
                    (symbol-value indicator)
                  indicator))
         (valuelist (if (listp value)
                        value
                      (list value)))
         (indicator-car (car valuelist)))
    (cond ((and (symbolp indicator-car)
                flymake-fringe-indicator-position)
           (cons flymake-fringe-indicator-position valuelist))
          ((and (stringp indicator-car)
                flymake-margin-indicator-position)
           `((margin ,flymake-margin-indicator-position)
             ,(propertize
               indicator-car
               'face `(:inherit (,(cdr valuelist)
                                 ,(if (facep 'margin)
                                      'margin
                                    'default)))
               'mouse-face 'highlight
               'help-echo "Open Flymake diagnostics"
               'keymap (let ((map (make-sparse-keymap)))
                         (define-key
                          map `[,flymake-margin-indicator-position mouse-1]
                          #'flymake-show-buffer-diagnostics)
                         map)))))))

(defun romacs-problems--appropriate-margin ()
  (if (eq flymake-margin-indicator-position 'left-margin)
      'left-margin-width 'right-margin-width))

(defun romacs-problems--restore-margins ()
  (when romacs-problems--original-margin-width
    (set (romacs-problems--appropriate-margin) romacs-problems--original-margin-width))
  (romacs-problems--apply-margins))

(defun romacs-problems--suitable-margin-width ()
  (let* ((indicators
          (mapcar (lambda (sym)
                    (let ((ind (get sym 'flymake-margin-string)))
                      (when (and (equal (car ind) "‼")
                                 (not (char-displayable-p ?‼)))
                        (setq ind (cons "!!" (cdr ind)))
                        (put sym 'flymake-margin-string ind))
                      (car ind)))
                  '(flymake-error flymake-warning flymake-note))))
    (apply #'max (mapcar #'string-width indicators))))

(defun romacs-problems--resize-margins ()
  (let* ((sym (romacs-problems--appropriate-margin))
         (width (romacs-problems--suitable-margin-width))
         (curr (symbol-value sym)))
    (unless (eq curr width)
      (setq romacs-problems--original-margin-width (symbol-value sym))
      (set sym width)
      (romacs-problems--apply-margins))))

(defun romacs-problems--apply-margins ()
  ;; FIXME: this destroys any scroll an inactive window showing
  (mapc (lambda (w)
          (set-window-buffer w (window-buffer w)))
        (get-buffer-window-list nil nil 'visible)))

(provide 'romacs-problems-display)
;;; romacs-problems-display.el ends here
