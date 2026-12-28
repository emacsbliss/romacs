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
(require 'romacs-agent-drivers)

(defconst romacs-agent-codex-markup--open
  (rx (or ":codex-file-citation{" (seq "::" (+ (in "a-zA-Z0-9_-")) "{")
          (group bol "<oai-mem-citation>\n<citation_entries>\n" (* (not "<")) "</citation_entries>" (+ "\n")
                 "<rollout_ids>\n" (* (not "<")) "</rollout_ids>\n</oai-mem-citation>" (* space) eos)))
  "Desktop directive starts or a complete trailing memory citation.")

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
  "Use code spans where Markdown escapes would show in chat."
  (when (string-match-p "[\r\n]" text) (setq text (decode-coding-string (json-serialize text) 'utf-8)))
  (if (not (string-match-p "[][{}&|~*_`<>\\\\]" text)) text
    (let ((at 0) (width 1) (pad (if (or (string-prefix-p "`" text) (string-suffix-p "`" text)) " " "")))
      (while (string-match "`+" text at)
        (setq at (match-end 0) width (max width (1+ (- at (match-beginning 0))))))
      (let ((ticks (make-string width ?`))) (concat ticks pad text pad ticks)))))

(defun romacs-agent-codex-markup--file-destination (path)
  "Read PATH without expanding it, or return nil if expansion could expose a host."
  (if-let* ((host (file-remote-p path 'host 'never)))
      (cons host (or (file-remote-p path 'localname 'never) ""))
    ;; Only the opener knows the base directory.  Expanding here could
    ;; contact a host if removing components exposes a remote prefix.
    (unless (string-match-p (rx (or "//" "/./" (seq (or bos "/") "../"))
                                (* (not (in "/:"))) ":")
                            path)
      (cons nil path))))

(defun romacs-agent-codex-markup--destination (path)
  "Return (HOST . PATHNAME) for a linkable PATH, with nil HOST for local files."
  (when (and path (not (string-blank-p path)) (not (string-match-p "[<>[:cntrl:]\\\\]" path)))
    (let ((case-fold-search t)
          (https "\\`https://\\([^@/?#[:space:]]+\\)\\(/[^?#[:space:]]*\\)?\\(?:[?#][^[:space:]]*\\)?\\'"))
      (cond
       ((string-match https path)
        (cons (match-string 1 path) (or (match-string 2 path) "")))
       ((string-match-p "#\\|\\`[[:alpha:]][[:alnum:]+.-]*:" path) nil)
       (t (romacs-agent-codex-markup--file-destination path))))))

(defun romacs-agent-codex-markup--link (path place fragment)
  "Link PATH with its name, host and PLACE.  Append FRAGMENT if absent."
  (when-let* ((destination (romacs-agent-codex-markup--destination path)))
    (let* ((host (car destination))
           ;; A segment like /ssh:h: inside the pathname is just text.
           (name (car (last (split-string (cdr destination) "/" t))))
           (label (cond ((not name) (or host path))
                        (host (format "%s (%s)" name host))
                        (t name)))
           (target (string-replace "&" "&amp;" (concat path (unless (string-search "#" path) fragment)))))
      (format "[%s](%s)" (romacs-agent-codex-markup--literal (concat label place))
              (if (string-match-p "[ ()]" target) (concat "<" target ">") target)))))

(defun romacs-agent-codex-markup--citation (fields)
  "Render FIELDS as a citation, or return nil when there are no fields."
  (when-let* ((rest (reverse fields)))
    (cl-flet ((take (key &optional pattern)
                (when-let* ((pair (assoc key rest)) ((string-match-p (or pattern ".") (cdr pair))))
                  (setq rest (delq pair rest))
                  (cdr pair))))
      (let* ((path (take "path")) (page (take "page_number" "\\`[1-9][0-9]*\\'"))
             (sheet (take "sheet")) (range (take "range"))
             (place (concat (and page (concat ", p. " page)) (and sheet (concat ", " sheet))
                            (and range (concat (if sheet " " ", ") range))
                            (mapconcat (lambda (k) (when-let* ((v (take k))) (concat ", " v)))
                                       '("object_kind" "object_id" "label") "")))
             (link (romacs-agent-codex-markup--link path place (and page (concat "#page=" page))))
             (extra (cl-loop for (k . v) in (if link rest (reverse fields))
                             unless (and link (member k '("purpose" "artifact_kind" "mode")))
                             collect (romacs-agent-codex-markup--literal (concat k "=" v)))))
        (string-join (if link (cons link extra) extra) " ")))))

(defun romacs-agent-codex-markup--comment-body (beg body)
  "Keep BODY inside a list item at BEG."
  (save-excursion
    (goto-char beg)
    (beginning-of-line)
    (if (not (looking-at (rx (* blank) (or (in "-*+") (seq (+ digit) (in ".)"))) (+ blank)))) body
      (let ((pad (make-string (- (match-end 0) (point)) ?\s)))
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
                   (place (concat ":" start (when-let* ((end (cdr (assoc "end" fields)))
                                                        ((string-match-p "\\`[1-9][0-9]*\\'" end))
                                                        ((> (string-to-number end) (string-to-number start))))
                                               (concat "-" end)))))
         (concat "**" title "** "
                 (or (romacs-agent-codex-markup--link file place (concat "#L" start))
                     (romacs-agent-codex-markup--literal (concat file place)))
                 "\n\n" (romacs-agent-codex-markup--comment-body beg body))))
      ("::browser-complete{" (and title (not (string-empty-p title)) title))
      (_ (when (memq (char-before beg) '(nil ?\s ?\t ?\n))
           (romacs-agent--unread 'codex (substring open 2 -1)))))))

(defun romacs-agent-codex-markup (text)
  "Replacements for desktop directives in finished Codex reply TEXT.
Read Markdown in private with only code marked, independent of theme,
syntax colouring and the stream's earlier, possibly partial, faces."
  (save-match-data
    (when-let* ((first (let ((case-fold-search nil)) (string-match-p romacs-agent-codex-markup--open text))))
      (with-temp-buffer
        (insert text)
        (with-silent-modifications
          (romacs-markdown--fontify (point-min) (point-max) '((code . code) (code-block . code))))
        (goto-char (1+ first))
        (let ((case-fold-search nil) edits)
          (while (re-search-forward romacs-agent-codex-markup--open nil t)
            (when-let* ((beg (match-beginning 0))
                        ((not (get-text-property beg 'face)))
                        ((not (memq (char-before beg) '(?: ?\\))))
                        (open (match-string 0)))
              (if (match-beginning 1)
                  (push (list (1- beg) (1- (point)) "") edits)
                (let ((fields (romacs-agent-codex-markup--attributes)))
                  (when-let* (((or fields (eq (char-after) ?})))
                              (markdown (romacs-agent-codex-markup--directive open fields beg)))
                    (push (list (1- beg) (point) markdown) edits))))))
          edits)))))

(provide 'romacs-agent-codex-markup)
;;; romacs-agent-codex-markup.el ends here
