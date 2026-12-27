;;; romacs-agent-research-org.el --- Canonical research records  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Purity: core

;;; Commentary:
;; Keep multiline fields in Org fixed-width sections.  Percent-escape
;; controls, literal percent signs and the file-local variable marker.
;; The store verifies the entire reconstruction against the original bytes.

;;; Code:

(require 'subr-x)

(defun romacs-agent-research-org--escape (value newline)
  (let ((case-fold-search t))
    (replace-regexp-in-string
     "[%\000-\037\u007f-\u009f]\\|Local Variables:"
     (lambda (match)
       (cond ((equal match "\n") newline)
             ((> (length match) 1) (concat (substring match 0 -1) "%3A"))
             (t (format "%%%02X" (aref match 0)))))
     value t t)))

(defun romacs-agent-research-org--unescape (value)
  (replace-regexp-in-string
   "%[0-9A-F][0-9A-F]"
   (lambda (match) (char-to-string (string-to-number (substring match 1) 16)))
   value t t))

(defun romacs-agent-research-org-encode (entry)
  "Render validated ENTRY as one canonical Org heading."
  (let ((prior (plist-get entry :supersedes)))
    (concat "#+TITLE: " (plist-get entry :kind) "\n"
            "* " (plist-get entry :kind) "\n:PROPERTIES:\n"
            ":ID: " (plist-get entry :id) "\n"
            ":PROJECT: " (plist-get entry :project) "\n"
            ":SEQ: " (number-to-string (plist-get entry :seq)) "\n"
            ":REQUEST_ID: " (plist-get entry :requestId) "\n"
            ":TIME: " (plist-get entry :time) "\n"
            ":SESSION: " (romacs-agent-research-org--escape (plist-get entry :session) "%0A") "\n"
            ":HARNESS: " (romacs-agent-research-org--escape (plist-get entry :harness) "%0A") "\n"
            (when prior (concat ":SUPERSEDES: " prior "\n"))
            ":END:\n** Text\n: " (romacs-agent-research-org--escape (plist-get entry :text) "\n: ")
            "\n** Evidence\n: " (romacs-agent-research-org--escape (plist-get entry :evidence) "\n: ")
            "\n")))

(defun romacs-agent-research-org--body (section)
  (romacs-agent-research-org--unescape (string-replace "\n: " "\n" section)))

(defun romacs-agent-research-org-decode (record)
  "Extract candidate fields from RECORD for validation and re-encoding.
The store supplies the expected project and sequence and recomputes the ID."
  (pcase (split-string (string-remove-suffix "\n" record) "\n[*][*] \\(?:Text\\|Evidence\\)\n: ")
    (`(,header ,text ,evidence)
     (pcase (split-string header "\n")
       (`(,_ ,title ,_ ,_ ,_ ,_ ,request ,time ,session ,harness . ,tail)
        (append
         (list :kind (string-remove-prefix "* " title)
               :requestId (string-remove-prefix ":REQUEST_ID: " request)
               :time (string-remove-prefix ":TIME: " time)
               :session (romacs-agent-research-org--unescape (string-remove-prefix ":SESSION: " session))
               :harness (romacs-agent-research-org--unescape (string-remove-prefix ":HARNESS: " harness))
               :text (romacs-agent-research-org--body text)
               :evidence (romacs-agent-research-org--body evidence))
         (when (cdr tail)
           (list :supersedes (string-remove-prefix ":SUPERSEDES: " (car tail))))))))))

(provide 'romacs-agent-research-org)
;;; romacs-agent-research-org.el ends here
