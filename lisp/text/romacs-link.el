;;; romacs-link.el --- Links shared by notes, cards and Markdown  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Org, Markdown and cards share link types.  Each type can define how
;; to open a link, get its title, check it and extract its target.
;; Gnosis stores the resulting destination keys in its index.

;;; Code:

(require 'subr-x)
(autoload 'gnosis-card-target "gnosis-card")
(autoload 'romacs-mail-link-target "romacs-mail-link")
(autoload 'gnosis-card-open "gnosis-card")
(autoload 'gnosis-card-check "gnosis-card")
(autoload 'gnosis-card-title "gnosis-card")
(autoload 'romacs-agent-link-open "romacs-agent-session")
(autoload 'romacs-agent-link-title "romacs-agent-index")
(autoload 'romacs-agent-link-check "romacs-agent-index")
(autoload 'romacs-agent-research-follow "romacs-agent-research-view")
(autoload 'romacs-mail-link-open "romacs-mail-link")
(autoload 'gnosis-lecture-open "gnosis-lecture")
(autoload 'gnosis-model-follow "gnosis-model-explore")
(autoload 'gnosis-link-title "gnosis-links")
(autoload 'gnosis-link-check "gnosis-links")
(autoload 'gnosis-nodes-visit "gnosis-nodes")
(autoload 'library-link-parts "library-query")
(autoload 'library-link-id "library-query")
(autoload 'library-follow "library")
(autoload 'library-link-title "library")
(autoload 'library-link-check "library")
(autoload 'org-id-open "org-id")
(autoload 'url-unhex-string "url-util")
(defvar gnosis-db)
(defvar gnosis-dir)
(declare-function gnosis-journal-live-id-file "gnosis-journal" (id))
(declare-function gnosis-nodes-path "gnosis-nodes-index" (id))
(declare-function org-link-set-parameters "ol" (type &rest parameters))
(declare-function org-mark-ring-push "org" (&optional pos buffer))
(declare-function org-export-data "ox" (data info))

(defvar romacs-link-types
  '(("id" :open romacs-link-open-id :title gnosis-link-title :check gnosis-link-check)
    ("library" :open library-follow :title library-link-title :check library-link-check
     :target library-link-id)
    ("gnosis-lecture" :open gnosis-lecture-open :title romacs-link-lecture-title
     :target romacs-link-lecture-file)
    ("gnosis-model" :open gnosis-model-follow :title romacs-link-model-resource
     :target romacs-link-model-resource)
    ("research" :open romacs-agent-research-follow)
    ("agent" :open romacs-agent-link-open :title romacs-agent-link-title :check romacs-agent-link-check)
    ("mail" :open romacs-mail-link-open :target romacs-mail-link-target)
    ("card" :open gnosis-card-open :target gnosis-card-target :title gnosis-card-title :check gnosis-card-check))
  "Link operations by scheme.  A missing checker means unknown.")

(defconst romacs-link-prefixes
  '("id" "library" "gnosis-lecture" "gnosis-model" "research" "agent" "mail" "card")
  "Permanent storage namespaces, independent of installed handlers.")

(defun romacs-link-split (link)
  "Split LINK at its first colon into (TYPE . PATH), or return nil."
  (when-let* ((i (string-search ":" link)))
    (cons (downcase (substring link 0 i)) (substring link (1+ i)))))

(defun romacs-link-path (type value)
  "Return the path if VALUE is a TYPE link, nil for a bare argument."
  (when-let* ((parts (and (stringp value) (romacs-link-split value))))
    (and (equal (car parts) type) (cdr parts))))

(defun romacs-link-operation (type operation)
  "Return TYPE's function for OPERATION, if any."
  (plist-get (cdr (assoc type romacs-link-types)) operation))

(defun romacs-link-key (type target)
  "Encode TYPE and place-free TARGET as a destination key."
  (if (and (equal type "id")
           (not (member (car (romacs-link-split target)) romacs-link-prefixes)))
      target
    (concat type ":" target)))

(defun romacs-link-decode (key)
  "Return the (TYPE . TARGET) encoded by KEY."
  (let ((parts (romacs-link-split key)))
    (if (member (car parts) romacs-link-prefixes) parts (cons "id" key))))

(defun romacs-link-node-key (id)
  "Return the destination key for node ID."
  (romacs-link-key "id" id))

(defun romacs-link-node-id (key)
  "Return the node ID in KEY, or nil for another kind of link."
  (when (stringp key)
    (pcase (romacs-link-decode key)
      (`("id" . ,id) (and (equal key (romacs-link-node-key id)) id)))))

(defun romacs-link-destination (link)
  "Return the index key for authored LINK, or nil for an invalid link."
  (when-let* ((parts (romacs-link-split link))
              (type (car parts))
              (path (cdr parts))
              ((not (string-blank-p path)))
              ((member type romacs-link-prefixes))
              ((romacs-link-operation type :open))
              (target (funcall (or (romacs-link-operation type :target) #'identity) path)))
    (romacs-link-key type target)))

(defun romacs-link-lecture (path)
  "Decode lecture PATH into (FILE PAGE), or nil for an invalid citation."
  (when (string-match "\\`\\([0-9]+\\):\\(.+\\)\\'" path)
    (let ((page (string-to-number (match-string 1 path)))
          (file (decode-coding-string (url-unhex-string (match-string 2 path)) 'utf-8)))
      (when (and (file-name-absolute-p file) (not (file-remote-p file)))
        (list (expand-file-name file) (and (> page 0) page))))))

(defun romacs-link-lecture-file (path)
  "Return the local file of lecture PATH."
  (car (romacs-link-lecture path)))

(defun romacs-link-lecture-title (path)
  "Name lecture PATH without reading the document."
  (when-let* ((file (romacs-link-lecture-file path))) (file-name-nondirectory file)))

(defun romacs-link-model (path)
  "Split model PATH into (RESOURCE . HIGHLIGHT)."
  (when (string-match "\\`\\([^#?]+\\)\\(?:[#]\\(.+\\)\\|\\?target=\\([^&]+\\)\\(?:&.*\\)?\\)?\\'" path)
    (cons (match-string 1 path) (or (match-string 2 path) (match-string 3 path)))))

(defun romacs-link-model-resource (path)
  "Return the managed resource in model PATH."
  (car (romacs-link-model path)))

(defun romacs-link-note-file (id)
  "Return the indexed file of ID if Gnosis is available."
  (and (require 'gnosis-nodes-index nil t)
       (or gnosis-db (file-exists-p (expand-file-name "gnosis.db" gnosis-dir)))
       (ignore-errors (gnosis-nodes-path id))))

(defun romacs-link-open-id (id &optional arg)
  "Open ID in Gnosis when indexed, otherwise pass it and ARG to Org."
  (when (string-empty-p id) (user-error "Empty id link"))
  (if-let* ((file (or (romacs-link-note-file id)
                      (and (featurep 'gnosis-journal) (gnosis-journal-live-id-file id)))))
      (progn (org-mark-ring-push) (gnosis-nodes-visit id file))
    (org-id-open id arg)))

(with-eval-after-load 'org-id
  (org-link-set-parameters "id" :follow #'romacs-link-open-id))

(defun romacs-link--org ()
  "Install built-in protocols in Org, except IDs registered separately."
  (dolist (entry romacs-link-types)
    (let ((type (car entry)) (open (plist-get (cdr entry) :open))
          (title (plist-get (cdr entry) :title)))
      (when (and open (not (equal type "id")))
        (org-link-set-parameters
         type :follow (lambda (path &optional _) (funcall open path))
         :insert-description (lambda (link default)
                               (or (org-string-nw-p default)
                                   (and title (funcall title (cdr (romacs-link-split link))))))
         :export (lambda (path description _backend info)
                   (or (org-string-nw-p description)
                       (when-let* (title (text (funcall title path))) (org-export-data text info)))))))))

;;;###autoload (with-eval-after-load 'ol (require 'romacs-link))
(with-eval-after-load 'ol (romacs-link--org))

(provide 'romacs-link)
;;; romacs-link.el ends here
