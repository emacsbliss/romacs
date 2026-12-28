;;; romacs-agent-codex-markup.el --- Codex app directives as Markdown -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Only a complete reply has enough Markdown context to distinguish a
;; desktop directive from an example in code.  The decoder keeps neither
;; pending text nor formatting state.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'romacs-markdown)

(defconst romacs-agent-codex-markup--open
  ":codex-file-citation{\\|::code-comment{\\|::browser-complete{"
  "Starts of the desktop directives Romacs can show.")

(defconst romacs-agent-codex-markup--attribute
  (rx (group (+ (in "a-zA-Z0-9_-"))) "="
      (or (seq "\"" (group (* (or (not (in "\"\\")) (seq "\\" anything)))) "\"")
          (group (+ (not (in " \t\n\"{}"))))))
  "One attribute, with a quoted or bare value.")

(defun romacs-agent-codex-markup--attributes ()
  "Read up to the closing brace, returning nil on malformed attributes."
  (let (fields malformed)
    (skip-chars-forward " \t")
    (while (and (not malformed) (looking-at romacs-agent-codex-markup--attribute))
      (let ((key (match-string 1)) (quoted (match-string 2)) (bare (match-string 3)))
        (goto-char (match-end 0))
        (push (cons key (if quoted (replace-regexp-in-string "\\\\\\([\"\\\\]\\)" "\\1" quoted t) bare)) fields))
      (unless (or (> (skip-chars-forward " \t") 0) (eq (char-after) ?}))
        (setq malformed t)))
    (and (not malformed) (eq (char-after) ?}) fields)))

(defun romacs-agent-codex-markup--literal (text)
  "Quote TEXT as inline code if Markdown could change how it reads.
Backslash escapes themselves would remain visible in the chat."
  (if (not (string-match-p "[][~*_`<>\\\\]" text)) text
    (let ((at 0) (width 1))
      (while (string-match "`+" text at)
        (setq at (match-end 0) width (max width (1+ (- at (match-beginning 0))))))
      (let ((ticks (make-string width ?`)))
        (if (or (string-prefix-p "`" text) (string-suffix-p "`" text))
            (concat ticks " " text " " ticks)
          (concat ticks text ticks))))))

(defun romacs-agent-codex-markup--link (path place fragment)
  "Link PATH with PLACE after its name and FRAGMENT after its target."
  (when (and path (not (string-empty-p path))
             (not (string-match-p "[<>#\n\r\\\\]\\|\\`[[:alpha:]][[:alnum:]+.-]*:" path)))
    (let* ((target (concat path fragment))
           (name (file-name-nondirectory (directory-file-name path)))
           (label (concat (if (string-empty-p name) path name) place)))
      (format "[%s](%s)" (romacs-agent-codex-markup--literal label)
              (if (string-match-p "[ ()]" target) (concat "<" target ">") target)))))

(defun romacs-agent-codex-markup--citation (fields)
  "A citation showing all locators in FIELDS, nil if any would be lost."
  (let ((page (cdr (assoc "page_number" fields)))
        (sheet (cdr (assoc "sheet" fields)))
        (range (cdr (assoc "range" fields))))
    (when (and (or (not page) (string-match-p "\\`[1-9][0-9]*\\'" page))
               (cl-loop for ((key . value) . rest) on fields
                        always (and (member key '("path" "purpose" "artifact_kind" "mode"
                                                  "page_number" "sheet" "range" "object_id" "object_kind" "label"))
                                    (not (assoc key rest)) (not (string-empty-p value)))))
      (romacs-agent-codex-markup--link
       (cdr (assoc "path" fields))
       (concat (and page (concat ", p. " page))
               (and sheet (concat ", " sheet))
               (and range (concat (if sheet " " ", ") range))
               (mapconcat (lambda (key)
                            (when-let* ((value (cdr (assoc key fields)))) (concat ", " value)))
                          '("object_kind" "object_id" "label") ""))
       (and page (concat "#page=" page))))))

(defun romacs-agent-codex-markup--comment-body (beg body)
  "Keep BODY inside the list item that starts with the directive at BEG."
  (let ((prefix (save-excursion (goto-char beg) (buffer-substring-no-properties (pos-bol) beg))))
    (if (not (string-match-p (rx string-start (* blank) (or (in "-*+") (seq (+ digit) (in ".)"))) (+ blank) string-end)
                             prefix))
        body
      (let ((pad (make-string (length prefix) ?\s)))
        (concat pad (string-replace "\n" (concat "\n" pad) body))))))

(defun romacs-agent-codex-markup--directive (open fields beg)
  "Read OPEN and FIELDS at BEG as Markdown, or nil if incomplete."
  (let ((title (cdr (assoc "title" fields))))
    (pcase open
      (":codex-file-citation{" (romacs-agent-codex-markup--citation fields))
      ("::code-comment{"
       (when-let* ((title title) (body (cdr (assoc "body" fields)))
                   (file (cdr (assoc "file" fields))) ((not (string-empty-p file)))
                   (start (cdr (assoc "start" fields)))
                   ((string-match-p "\\`[1-9][0-9]*\\'" start))
                   (place (concat ":" start)))
         (concat "**" title "** "
                 (or (romacs-agent-codex-markup--link file place (concat "#L" start))
                     (romacs-agent-codex-markup--literal (concat file place)))
                 "\n\n" (romacs-agent-codex-markup--comment-body beg body))))
      ("::browser-complete{" (and title (not (string-empty-p title)) title)))))

(defun romacs-agent-codex-markup (text)
  "Replacements for desktop directives in finished Codex reply TEXT.
Read Markdown in private with only code marked, independent of theme,
syntax colouring and the stream's earlier, possibly partial, faces."
  (save-match-data
    (when-let* ((first (let ((case-fold-search nil)) (string-match-p romacs-agent-codex-markup--open text))))
      (with-temp-buffer
        (setq-local case-fold-search nil)
        (insert text)
        (with-silent-modifications
          (romacs-markdown--fontify (point-min) (point-max) '((code . code) (code-block . code))))
        (goto-char (1+ first))
        (let (edits)
          (while (re-search-forward romacs-agent-codex-markup--open nil t)
            (when-let* ((beg (match-beginning 0))
                        ((not (get-text-property beg 'face)))
                        ((not (memq (char-before beg) '(?: ?\\))))
                        (open (match-string 0))
                        (fields (romacs-agent-codex-markup--attributes))
                        (markdown (romacs-agent-codex-markup--directive open fields beg)))
              (push (list (1- beg) (point) markdown) edits)))
          edits)))))

(provide 'romacs-agent-codex-markup)
;;; romacs-agent-codex-markup.el ends here
