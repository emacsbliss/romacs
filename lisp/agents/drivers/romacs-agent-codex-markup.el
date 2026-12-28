;;; romacs-agent-codex-markup.el --- Codex app directives as Markdown -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Only a complete reply has enough Markdown context to distinguish a
;; desktop directive from an example in code.  The decoder keeps neither
;; pending text nor formatting state.

;;; Code:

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

(defun romacs-agent-codex-markup--link (path place fragment)
  "Link PATH with PLACE after its name and FRAGMENT after its target."
  (when (and path (not (string-empty-p path))
             (not (string-match-p "[][<>#\n\r\\\\]\\|\\`[[:alpha:]][[:alnum:]+.-]*:" path)))
    (let ((target (concat path fragment)))
      (format "[%s%s](%s)" (file-name-nondirectory path) place
              (if (string-match-p "[ ()]" target) (concat "<" target ">") target)))))

(defun romacs-agent-codex-markup--directive (open fields)
  "Read OPEN and FIELDS as Markdown, or nil if incomplete."
  (let ((title (cdr (assoc "title" fields))))
    (pcase open
      (":codex-file-citation{"
       (let ((page (cdr (assoc "page_number" fields))))
         (when (or (not page) (string-match-p "\\`[1-9][0-9]*\\'" page))
           (romacs-agent-codex-markup--link
            (cdr (assoc "path" fields)) (and page (concat ", p. " page)) (and page (concat "#page=" page))))))
      ("::code-comment{"
       (when-let* ((title title) (body (cdr (assoc "body" fields)))
                   (start (cdr (assoc "start" fields)))
                   ((string-match-p "\\`[1-9][0-9]*\\'" start))
                   (link (romacs-agent-codex-markup--link
                          (cdr (assoc "file" fields)) (concat ":" start) (concat "#L" start))))
         (concat "**" title "** " link "\n\n" body)))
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
                        (markdown (romacs-agent-codex-markup--directive open fields)))
              (push (list (1- beg) (point) markdown) edits)))
          edits)))))

(provide 'romacs-agent-codex-markup)
;;; romacs-agent-codex-markup.el ends here
