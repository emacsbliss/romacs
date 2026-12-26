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
  "Release reading boxes in BEG..END."
  (while (setq beg (text-property-not-all beg end 'romacs-block nil))
    (let ((next (next-single-property-change beg 'romacs-block nil end))
          (box (get-text-property beg 'romacs-block)))
      (when (memq (plist-get (cdr box) :id) '(quotation section-rule table-header))
        (remove-list-of-text-properties beg next '(romacs-block)))
      (setq beg next))))

(defconst romacs-markdown-display--header
  (append (romacs-ui-ruled-row) '(:id table-header)))

(defconst romacs-markdown-display--marks
  (rx (or (group (repeat 1 6 "#"))
          (group "|")
          (group "[" (any " xX") "]")
          (group "[^" (+ (not (any "] \t\n"))) "]"))))

(defun romacs-markdown-display--task (beg end limit)
  "Give BEG..END its checkbox state, dimming finished work up to LIMIT."
  (let ((done (not (eq (char-after (1+ beg)) ?\s))))
    (add-face-text-property beg end (if done 'romacs-ui-success 'romacs-ui-info))
    (when done (add-face-text-property end (min limit (pos-eol)) 'romacs-ui-muted t))))

(defun romacs-markdown-display--heading (start faces end)
  "Keep heading marks at START in body size and return non-nil for level two."
  (let* ((level (- (point) start))
         (kind (aref [nil heading-1 heading-2 heading-3 heading-4 heading-5 heading-6] level)))
    (when (and (< (point) end) (memq (char-after) '(?\s ?\t))
               (romacs-markdown-display--has faces kind))
      (when (romacs-markdown-display--has faces 'markup)
        (font-lock--remove-face-from-text-property
         start (1+ (point)) 'face (alist-get kind romacs-markdown-faces)))
      (= level 2))))

(defun romacs-markdown-display--quotes (beg end)
  "Put one rail on each run of marked quote lines in BEG..END."
  (goto-char beg)
  (while (re-search-forward "^[ \t]*>" end t)
    (let ((start (match-beginning 0)))
      (when (romacs-markdown-display--has (ensure-list (get-text-property (1- (point)) 'face)) 'quote)
        (goto-char (if (re-search-forward "^[ \t]*\\(?:[^> \t]\\|$\\)" end t)
                       (match-beginning 0) end))
        (romacs-markdown-display-clear beg start)
        (when (text-property-not-all start (point) 'romacs-block romacs-ui-quotation-box)
          (put-text-property start (point) 'romacs-block romacs-ui-quotation-box))
        (setq beg (point)))))
  (romacs-markdown-display-clear beg end))

(defun romacs-markdown-display--table (pos faces end)
  "Rule a header at POS with FACES, skipping a top-level table up to END."
  (goto-char (min end (pos-eol)))
  (when (romacs-markdown-display--has faces 'table-header)
    (let ((start (pos-bol)) (bounds (romacs-markdown--block-at pos)))
      (unless (get-text-property start 'romacs-block)
        (put-text-property start (point) 'romacs-block romacs-markdown-display--header))
      (when (and (= start (car bounds))
                 (romacs-markdown-display--has (ensure-list (get-text-property start 'face)) 'table))
        (goto-char (min end (cdr bounds)))))))

(defun romacs-markdown-display--mark (beg end task)
  "Style the matched mark in BEG..END, using TASK for checkboxes."
  (let* ((pos (match-beginning 0))
         (faces (ensure-list (get-text-property pos 'face))))
    (cond
     ((match-beginning 1)
      (when (and (<= beg (pos-bol))
                 (save-excursion (goto-char pos) (skip-chars-backward " \t" (pos-bol)) (bolp))
                 (romacs-markdown-display--heading pos faces end)
                 (not (get-text-property (pos-bol) 'romacs-block)))
        (put-text-property (pos-bol) (min end (pos-eol)) 'romacs-block romacs-ui-section-rule)))
     ((match-beginning 2)
      (when (and (<= beg (pos-bol)) (romacs-markdown-display--has faces 'table))
        (romacs-markdown-display--table pos faces end)))
     ((match-beginning 3)
      (when (and task (memq task faces))
        (romacs-markdown-display--task pos (point) end)))
     ((not (or (eq (char-before pos) ?\\)
               (cl-some (lambda (kind) (romacs-markdown-display--has faces kind))
                        '(code code-block link html url))))
      (add-face-text-property pos (point) 'romacs-markdown-markup)))))

(defun romacs-markdown-display-prose (beg end)
  "Update presentation between code blocks in the fontified range BEG..END."
  (romacs-ui-unbox-code beg end)
  (save-excursion
    (save-match-data
      (romacs-markdown-display--quotes beg end)
      (goto-char beg)
      (let ((task (alist-get 'task romacs-markdown-faces)))
        (while (re-search-forward romacs-markdown-display--marks end t)
          (romacs-markdown-display--mark beg end task))))))

(provide 'romacs-markdown-display)
;;; romacs-markdown-display.el ends here
