;;; romacs-agent-complete-paths.el --- Draft references to files and buffers  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Keep file discovery off the input path.  Live buffers take precedence
;; over disk, and accepting a live reference leaves its target in the draft.

;;; Code:

(require 'cl-lib)
(require 'romacs-agent-core)
(require 'romacs-fzf)
(require 'romacs-link)
(require 'seq)
(require 'subr-x)

(declare-function project-current "project" (&optional maybe-prompt directory))
(declare-function project-files "project" (project &optional dirs))
(defvar project-files-relative-names)
(defvar isolate-boot)

(defun romacs-agent-complete-paths--index (dir &optional prefix)
  "Collect paths under DIR in a worker, using PREFIX outside projects."
  (let* ((default-directory dir)
         (project-files-relative-names t)
         (project (project-current nil dir))
         (folder (if prefix (expand-file-name prefix dir) dir))
         (files (cond (project (project-files project (list dir)))
                      ((and (string-prefix-p dir folder) (file-directory-p folder))
                       (directory-files folder t directory-files-no-dot-files-regexp))))
         (seen (make-hash-table :test #'equal))
         paths)
    (dolist (file files)
      (unless (string-match-p "[[:cntrl:]]" file)
        (let ((name (if (file-name-absolute-p file) (file-relative-name file dir) file)))
          (when (and (not project) (file-directory-p file))
            (setq name (file-name-as-directory name)))
          (while (and name (not (gethash name seen)))
            (puthash name t seen)
            (push name paths)
            (setq name (file-name-directory (directory-file-name name)))))))
    (cons (if project 'project prefix) (nreverse paths))))

(defun romacs-agent-complete-paths-start (dir prefix finish)
  "Index DIR for PREFIX and call FINISH with the result and any failure."
  (condition-case err
      (isolate-on-done
       (let ((isolate-boot (if (eq isolate-boot 'bare) 'source isolate-boot)))
         (isolate-spawn 'romacs-agent-complete-paths--index dir prefix
                        :require '(project romacs-agent-complete-paths)))
       (lambda (done)
         (condition-case failure
             (funcall finish (condition-case nil (isolate-await done) (quit nil)) nil)
           (error (funcall finish nil (error-message-string failure))))))
    (error (funcall finish nil (error-message-string err)))))

(defun romacs-agent-complete-paths--region ()
  "Return the active region's character range and buffer tick."
  (when (use-region-p)
    (list (region-beginning) (region-end) (buffer-modified-tick))))

(defun romacs-agent-complete-paths--reference (buffer suffix &optional region)
  "Return a resolver for a live BUFFER reference with SUFFIX or REGION."
  (let ((name (buffer-name buffer)))
    (lambda ()
      (unless (and (buffer-live-p buffer) (equal name (buffer-name buffer)))
        (user-error "Buffer no longer available"))
      (when (and region (not (equal region (with-current-buffer buffer (romacs-agent-complete-paths--region)))))
        (user-error "Selected region changed"))
      (concat (format "Romacs buffer %S" name)
              (if region (apply #'format " (characters %d to %d exclusive, tick %d)" region)
                suffix)
              (when-let* ((link (romacs-agent-complete-paths--link buffer))) (format " (%s)" link))))))

(defun romacs-agent-complete-paths--link (buffer)
  "The link to what BUFFER shows, which outlasts its name, or nil.  A file has its path."
  (with-current-buffer buffer
    (unless buffer-file-name (car (romacs-link-here)))))

(defun romacs-agent-complete-paths--label (path)
  "Distinguish a file named PATH from the active region shortcut."
  (if (equal path "region") "./region" path))

(defun romacs-agent-complete-paths--buffers (dir suffix seen exclude buffers)
  "Rows of BUFFERS with SUFFIX, in their order, recording SEEN paths.
A file's is relative to DIR, or outside it from `~/'."
  (let (region rows)
    (dolist (buffer buffers)
      (unless (or (memq buffer exclude)
                  (string-match-p "\\` \\|[[:cntrl:]]" (buffer-name buffer)))
        (with-current-buffer buffer
          (let* ((file (buffer-file-name))
                 (path (cond ((null file) (romacs-agent-complete-paths--label (buffer-name)))
                             ((string-prefix-p dir file) (romacs-agent-complete-paths--label (substring file (length dir))))
                             (t (abbreviate-file-name file))))
                 (live (or (not file) (buffer-modified-p))))
            (when (and (not region) (string-empty-p suffix) (use-region-p))
              (setq region (list "@region" (concat "selection in " (buffer-name))
                                 (romacs-agent-complete-paths--reference
                                  buffer nil (romacs-agent-complete-paths--region)))))
            (unless (or (gethash path seen) (string-match-p "[[:cntrl:]]" path))
              (puthash path t seen)
              (let ((text (concat "@" path suffix)))
                (push (if live
                          (list text (if file "modified buffer" "live buffer")
                                (romacs-agent-complete-paths--reference buffer suffix))
                        (list text "open file"))
                      rows)))))))
    (nconc (and region (list region)) (nreverse rows))))

(defun romacs-agent-complete-paths--matches (query files)
  "FILES that QUERY abbreviates in either case, best first, as completion
ranks file names (`romacs-fzf-all-completions'); all of them, in their
order, for no QUERY.  FILES is read once while it stays the same list."
  (if (string-empty-p query) files
    (romacs--fzf-filter files query t romacs-fzf-parallel-threshold)))

(defun romacs-agent-complete-paths--matching-buffers (query rows)
  "The buffer ROWS that QUERY abbreviates in either case, still the most
recent first.  They are matched apart from the files, whose list stays read."
  (romacs-match-rows rows (mapconcat (lambda (word) (concat "'" word)) (split-string (downcase query)) " ") '(0)))

(defun romacs-agent-complete-paths--top (name files)
  "The first 80 of FILES for NAME, the one so named before all, whatever
its characters mean to a search (`!', `^')."
  (let* ((query (if (equal name "./region") "region" name))
         (matches (romacs-agent-complete-paths--matches query files)))
    (seq-take (cond ((string-empty-p query) matches)
                    ((string-suffix-p "/" query) (remove query matches))
                    ((or (member query matches)
                         ;; A search reads these as syntax, so may miss the name.
                         (and (string-match-p "[!'^$|\\]" query) (member query files)))
                     (cons query (remove query matches)))
                    (t matches))
              80)))

(defun romacs-agent-complete-paths (session query exclude files-for)
  "Complete @QUERY in SESSION using FILES-FOR, omitting buffers in EXCLUDE."
  (when-let* ((cwd (romacs-agent-cwd session))
              ((not (file-remote-p cwd))))
    (let* ((dir (file-name-as-directory (expand-file-name cwd)))
           (suffix (or (and (string-match ":[0-9]+\\(?:-[0-9]*\\)?\\'" query)
                            (match-string 0 query)) ""))
           (name (string-remove-suffix suffix query))
           (seen (make-hash-table :test #'equal))
           (open (buffer-list))
           ;; Nothing typed offers the recent ones, a name finds any.
           (buffers (romacs-agent-complete-paths--buffers
                     dir suffix seen exclude (if (string-empty-p name) (seq-take open 100) open)))
           (files (funcall files-for dir (unless (file-name-absolute-p name) (file-name-directory name))))
           rows)
      (dolist (path (romacs-agent-complete-paths--top name files))
        (let ((directory (string-suffix-p "/" path))
              (file (romacs-agent-complete-paths--label path)))
          (unless (or (gethash file seen) (and directory (not (string-empty-p suffix))))
            (push (list (concat "@" file suffix) (if directory "directory" "file")) rows))))
      (append (romacs-agent-complete-paths--matching-buffers name buffers) (nreverse rows)))))

(provide 'romacs-agent-complete-paths)
;;; romacs-agent-complete-paths.el ends here
