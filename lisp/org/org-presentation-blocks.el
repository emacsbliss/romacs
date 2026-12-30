;;; org-presentation-blocks.el --- Read and edit Org blocks  -*- lexical-binding: t; -*-

;;; Code:

(require 'org)
(require 'romacs-ui-card)

(defvar org-indent--text-line-prefixes)

(defface org-presentation-blocks-quotation
  '((t :slant italic))
  "Text of a quotation."
  :group 'org-faces)

(defface org-presentation-blocks-label
  '((t :inherit romacs-ui-accent :weight semibold))
  "Language and callout names."
  :group 'org-faces)

(defface org-presentation-blocks-surface
  '((t :inherit romacs-ui-code-surface))
  "The surface a source, example or export block stands on: none where the
theme or the user gives `org-block' a background of its own."
  :group 'org-faces)

(defun org-presentation-blocks--derive-surface (&rest _)
  "Leave the blocks' look to an `org-block' with a background."
  (romacs-faces-derive 'org-presentation-blocks-surface
                       (list :inherit (if (face-background 'org-block nil t) 'default 'romacs-ui-code-surface))))

(add-hook 'romacs-chrome-faces-functions #'org-presentation-blocks--derive-surface)
(org-presentation-blocks--derive-surface)

(defvar-local org-presentation-blocks--editing nil
  "The overlays that show the text of the line point is on, for editing.
Its labels are on text that indirect buffers share: only an overlay can
be this buffer's own.")

(defun org-presentation-blocks--label (type)
  (propertize (capitalize type) 'face
              (pcase type
                ("danger" 'error)
                ((or "warning" "important" "caution") 'warning)
                ("tip" 'success)
                ("note" 'romacs-ui-muted)
                (_ 'org-presentation-blocks-label))))

(defun org-presentation-blocks--delimiter (beg end label)
  (unless (text-property-not-all beg end 'display nil)
    (add-text-properties beg end (list 'org-presentation-blocks label 'display label))))

(defun org-presentation-blocks--info (key hash value)
  "Present KEY from HASH up to VALUE unless Org already hides it."
  (unless (get-text-property hash 'invisible)
    (pcase key
      ((or "title" "subtitle") (org-presentation-blocks--delimiter hash value ""))
      ("filetags" (org-presentation-blocks--filetags hash value))
      (_ (org-presentation-blocks--delimiter hash value (org-presentation-blocks--row key))))))

(defun org-presentation-blocks--row (name)
  "NAME, before the text of its row at the head of a note."
  (format "%-7s" (capitalize name)))

(defun org-presentation-blocks--filetags (hash value)
  "Present a note's tags as a row like its author's.
They start at VALUE, in the line at HASH, with colons or spaces between."
  (save-excursion
    (let ((end (progn (goto-char value) (pos-eol))))
      (put-text-property hash end 'face 'org-document-info-keyword)
      (skip-chars-forward ": \t" end)
      (org-presentation-blocks--delimiter hash (point) (org-presentation-blocks--row "tags"))
      (while (< (point) end)
        (let ((tag (point)) (gap (+ (point) (skip-chars-forward "^: \t" end))))
          (put-text-property tag gap 'face 'org-document-info)
          (skip-chars-forward ": \t" end)
          (org-presentation-blocks--delimiter gap (point) (if (= (point) end) "" " · ")))))))

(defun org-presentation-blocks--fontify (type beg head-end lang body close)
  (save-excursion
    (goto-char beg)
    (skip-chars-forward " \t" head-end)
    (let* ((start (point))
           (quote-p (equal type "quote"))
           (source (and (equal type "src") (org-string-nw-p lang)
                        (memq (char-after head-end) '(?\s ?\t))))
           (label (cond (source (propertize lang 'face 'org-presentation-blocks-label))
                        (quote-p "")
                        (t (org-presentation-blocks--label type)))))
      ;; The theme's delimiter faces may extend a background to the edge.
      (put-text-property beg body 'face 'romacs-ui-muted)
      (goto-char head-end)
      (when source
        (skip-chars-forward " \t" body)
        (forward-char (length lang)))
      (org-presentation-blocks--delimiter start (point) label)
      (goto-char close)
      (put-text-property close (line-beginning-position 2) 'face 'romacs-ui-muted)
      (skip-chars-forward " \t")
      ;; Keep a separator even when the next block immediately follows.
      (let ((end (+ (point) (length "#+end_") (length type))))
        (when (eq (char-after end) ?\n)
          ;; Edits on the following line can change the compact separator.
          (put-text-property end (1+ end) 'font-lock-multiline t)
          (when (eq (char-after (1+ end)) ?\n) (setq end (1+ end))))
        (org-presentation-blocks--delimiter (point) end " "))
      (when (and quote-p (< body close))
        (add-face-text-property body close 'org-presentation-blocks-quotation t)
        (put-text-property body close 'romacs-block romacs-ui-quotation-box)
        (put-text-property body close 'org-presentation-blocks 'quotation)))))

;;;; The box a block stands on

(defun org-presentation-blocks-prefix (pos)
  "What the text of the section holding POS is shown after, a string or nil.
`org-indent-mode' gives it by the section's level: read there, it is known
before the mode has marked the line, and in a worker, which never does."
  (if (bound-and-true-p org-indent-mode)
      (aref org-indent--text-line-prefixes (save-excursion (goto-char pos) (or (org-current-level) 0)))
    (get-text-property pos 'line-prefix)))

(defun org-presentation-blocks--column (beg end)
  "The column the text of the block BEG..END is shown from: its first
line's, or the left edge of its lines when one starts before that."
  (save-excursion
    (goto-char beg)
    (let ((indent (current-indentation)) (prefix (org-presentation-blocks-prefix beg)))
      (+ (if (stringp prefix) (string-width prefix) 0)
         (if (and (> indent 0)
                  (re-search-forward (format "^[ \t]\\{0,%d\\}[^ \t\n]" (1- indent)) end t))
             0
           indent)))))

(defun org-presentation-blocks--box-end (close)
  "Where the box of the block whose last line starts at CLOSE ends: before
that line where it is shown as a blank separator, else after its text."
  (save-excursion
    (goto-char close)
    (skip-chars-forward " \t")
    (if (get-text-property (point) 'org-presentation-blocks) close (pos-eol))))

(defun org-presentation-blocks--box (type beg lang close)
  "Stand the block of TYPE from BEG to its last line, at CLOSE, on one box.
A face of the user's own for LANG (`org-src-block-faces') is its look
instead.  Return the box's (START . END), or nil for none."
  (when (and (member type '("src" "example" "export"))
             (not (assoc-string (or lang "") (bound-and-true-p org-src-block-faces) t)))
    (let ((end (org-presentation-blocks--box-end close)))
      (romacs-ui-box-code beg end (org-presentation-blocks--column beg close) 'org-presentation-blocks-surface)
      (cons beg end))))

(defun org-presentation-blocks--follow-prefix (pos)
  "Fit the box of the line at POS, its first or a later one, to the prefix
the line has just been given."
  (when-let* (((romacs-ui-code-at pos))
              (end (next-single-property-change pos 'romacs-block nil (point-max))))
    (if (and (> pos (point-min)) (romacs-ui-code-at (1- pos)))
        (romacs-ui-join-code pos (min end (save-excursion (goto-char pos) (pos-bol 2))))
      (romacs-ui-box-code pos end (org-presentation-blocks--column pos end)
                          'org-presentation-blocks-surface))))

(defun org-presentation-blocks--clear (beg end)
  (let ((pos beg))
    (while (setq pos (text-property-not-all pos end 'org-presentation-blocks nil))
      (let ((next (next-single-property-change pos 'org-presentation-blocks nil end))
            (value (get-text-property pos 'org-presentation-blocks)))
        (if (stringp value)
            (alter-text-property pos next 'display
                                 (lambda (old) (unless (eq old value) old)))
          (alter-text-property pos next 'romacs-block
                               (lambda (old) (unless (equal old romacs-ui-quotation-box) old)))
          (font-lock--remove-face-from-text-property
           pos next 'face 'org-presentation-blocks-quotation))
        (remove-text-properties pos next '(org-presentation-blocks nil))
        (setq pos next)))))

(defun org-presentation-blocks--line-to-edit ()
  "Where the line point edits starts, if it can have a label, or nil."
  (save-excursion
    (beginning-of-line)
    ;; A compact closer shares a row with the following
    ;; blank line.  Keep it reachable with previous-line.
    (when (and (eolp) (> (point) (point-min))
               (stringp (get-text-property (1- (point)) 'org-presentation-blocks)))
      (forward-line -1))
    (skip-chars-forward " \t")
    (and (eq (char-after) ?#) (point))))

(defun org-presentation-blocks--as-text (start)
  "What shows the line at START as its text, each a (BEG END . PROPERTIES).
A block's last line, a blank after its box until then, comes into that."
  (save-excursion
    (goto-char start)
    (let ((bol (pos-bol)))
      ;; Whether it ends a block is known once it has been fontified.
      (unless (get-text-property start 'fontified) (font-lock-ensure bol (pos-eol)))
      ;; A raise replaces no text, and goes before the labels under it.
      (cons (list start (pos-bol 2) 'display '(raise 0.0))
            (when (and (> bol (point-min)) (romacs-ui-code-at (1- bol))
                       (equal (get-text-property start 'org-presentation-blocks) " "))
              (list (cl-list* bol (pos-eol)
                              (cl-loop for key in '(romacs-block line-prefix wrap-prefix)
                                       append (list key (get-text-property (1- bol) key))))))))))

(defun org-presentation-blocks--cover (beg end properties)
  "Return an overlay of ours with PROPERTIES on BEG..END."
  ;; What another buffer of the text inserts at BEG shows as text here too, until point moves.
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'org-presentation-blocks 'text)
    (cl-loop for (key value) on properties by #'cddr do (overlay-put ov key value))
    ov))

(defun org-presentation-blocks--conceal ()
  "Show the labels again of the line this buffer had revealed.
A clone starts with its own copies of the overlays its base has."
  (when-let* ((ours org-presentation-blocks--editing))
    (setq org-presentation-blocks--editing nil)
    (if (eq (overlay-buffer (car ours)) (current-buffer)) (mapc #'delete-overlay ours)
      (remove-overlays (point-min) (point-max) 'org-presentation-blocks 'text))))

(defun org-presentation-blocks--reveal ()
  "Show the line point is on as its text, and the one it left by its labels."
  (save-restriction
    (when (buffer-narrowed-p) (widen))
    (let* ((start (org-presentation-blocks--line-to-edit))
           (shown (and start (org-presentation-blocks--as-text start))))
      (unless (equal (cl-loop for ov in org-presentation-blocks--editing
                              collect (cons (overlay-start ov) (overlay-end ov)))
                     (cl-loop for (beg end) in shown collect (cons beg end)))
        (org-presentation-blocks--conceal)
        (setq org-presentation-blocks--editing
              (cl-loop for (beg end . properties) in shown
                       collect (org-presentation-blocks--cover beg end properties)))))))

(provide 'org-presentation-blocks)
;;; org-presentation-blocks.el ends here
