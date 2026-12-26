;;; romacs-markdown-display.el --- Reading Markdown in its source buffer  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Use the indexed fontifier's faces in the gaps between code boxes.
;; Leave the source marks in place, including the table delimiter row.

;;; Code:

(require 'romacs-markdown)
(require 'romacs-ui-card)

(defun romacs-markdown-display--has (faces kind)
  "Whether FACES includes the configured face of KIND."
  (when-let* ((face (alist-get kind romacs-markdown-faces)))
    (memq face faces)))

(defun romacs-markdown-display-clear (beg end)
  "Release reading boxes and heading prefixes in BEG..END."
  (let ((at beg))
    (while (setq at (text-property-not-all at end 'romacs-markdown-prefix nil))
      (let ((next (next-single-property-change at 'romacs-markdown-prefix nil end)))
        (when (equal (get-text-property at 'line-prefix) (get-text-property at 'romacs-markdown-prefix))
          (remove-list-of-text-properties at next '(line-prefix)))
        (remove-list-of-text-properties at next '(romacs-markdown-prefix))
        (setq at next))))
  (while (setq beg (text-property-not-all beg end 'romacs-block nil))
    (let ((next (next-single-property-change beg 'romacs-block nil end))
          (box (get-text-property beg 'romacs-block)))
      (when (memq (plist-get (cdr box) :id) '(quotation section-rule table-header))
        (remove-list-of-text-properties beg next '(romacs-block)))
      (setq beg next))))

(defconst romacs-markdown-display--header
  (append (romacs-ui-ruled-row) '(:id table-header)))

(defconst romacs-markdown-display--marks
  (rx (or (group (or (repeat 2 6 "#") ">"))
          (group "|")
          (group "[" (any " xX") "]")
          (group "[^" (+ (not (any "] \t\n"))) "]"))))

(defun romacs-markdown-display--task (beg end limit)
  "Give BEG..END its checkbox state, dimming finished work up to LIMIT."
  (let ((done (not (eq (char-after (1+ beg)) ?\s))))
    (add-face-text-property beg end (if done 'romacs-ui-success 'romacs-ui-info))
    (when done (add-face-text-property end (min limit (pos-eol)) 'romacs-ui-muted t))))

(defun romacs-markdown-display--heading (start faces end)
  "Align the text after the hashes at START if FACES confirm a heading."
  (let* ((level (- (point) start))
         (kind (aref [nil nil heading-2 heading-3 heading-4 heading-5 heading-6] level)))
    (when (and (< (point) end) (memq (char-after) '(?\s ?\t))
               (romacs-markdown-display--has faces kind))
      ;; The marks keep the column width of ordinary text.  A display
      ;; replacement even on one space slows typing throughout the file.
      (when (romacs-markdown-display--has faces 'markup)
        (font-lock--remove-face-from-text-property start (1+ (point)) 'face (alist-get kind romacs-markdown-faces)))
      (let* ((bol (pos-bol))
             (width (- 6 level (- start bol))))
        (when (and (> width 0) (not line-prefix) (not (get-text-property bol 'line-prefix)))
          (let ((prefix (list 'space :align-to width)))
            (add-text-properties bol (1+ bol) (list 'line-prefix prefix 'romacs-markdown-prefix prefix)))))
      (and (= level 2) romacs-ui-section-rule))))

(defun romacs-markdown-display--mark (end)
  "Style the matched mark in prose up to END, returning a box if any."
  (let* ((pos (or (match-beginning 1) (match-beginning 0)))
         (faces (ensure-list (get-text-property pos 'face))))
    (cond
     ((match-beginning 1)
      (when (save-excursion (goto-char pos) (skip-chars-backward " \t" (pos-bol)) (bolp))
        (if (eq (char-after pos) ?>)
            (and (romacs-markdown-display--has faces 'quote) romacs-ui-quotation-box)
          (romacs-markdown-display--heading pos faces end))))
     ((match-beginning 2)
      ;; The first pipe tells us the row's kind.  Leave literal pipes
      ;; in prose alone, as a note or task can follow one.
      (when (romacs-markdown-display--has faces 'table)
        (goto-char (min end (pos-eol)))
        (and (romacs-markdown-display--has faces 'table-header) romacs-markdown-display--header)))
     ((match-beginning 3)
      (when (romacs-markdown-display--has faces 'task)
        (romacs-markdown-display--task pos (point) end))
      nil)
     ((not (or (eq (char-before pos) ?\\)
               (cl-some (lambda (kind) (romacs-markdown-display--has faces kind))
                        '(code code-block link html url))))
      (add-face-text-property pos (point) 'romacs-markdown-markup)
      nil))))

(defun romacs-markdown-display-prose (beg end)
  "Update presentation between code blocks in the fontified range BEG..END."
  (romacs-ui-unbox-code beg end)
  (save-excursion
    (save-match-data
      (goto-char beg)
      (while (and (progn (skip-chars-forward "^#>|[" end) (< (point) end))
                  (re-search-forward romacs-markdown-display--marks end t))
        (when-let* ((box (romacs-markdown-display--mark end))
                    (start (max beg (pos-bol)))
                    (stop (min end (if (eq box romacs-ui-quotation-box) (pos-bol 2) (pos-eol)))))
          (unless (get-text-property start 'romacs-block)
            (put-text-property start stop 'romacs-block box)))))))

(provide 'romacs-markdown-display)
;;; romacs-markdown-display.el ends here
