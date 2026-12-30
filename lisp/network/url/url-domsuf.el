;;; url-domsuf.el --- Say what domain names can have cookies set.  -*- lexical-binding:t -*-

;; Copyright (C) 2012-2026 Free Software Foundation, Inc.

;; Author: Lars Magne Ingebrigtsen <larsi@gnus.org>

;; Keywords: comm, data, processes, hypermedia

;; This file is part of Romacs.
;;
;; Romacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; Romacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with Romacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The rules for what domains can have cookies set is defined here:
;; https://publicsuffix.org/list/

;;; Code:

(defvar url-domsuf-domains nil)
(defvar url-domsuf--index nil
  "Cached lookup index for `url-domsuf-domains'.
A vector [DOMAINS EXACT-TABLE WILDCARD-TABLE].")

(defun url-domsuf--public-suffix-file ()
  "Look for and return a  file name for a recent \"public_suffix_list.dat\".
Romacs ships with a copy of this file, but some systems might have
a newer version available.  Look for it in some standard
locations, and if a newer file was found, then return that."
  (car (sort
        (seq-filter
         #'file-readable-p
         (list (expand-file-name "publicsuffix.txt.gz" data-directory)
               (expand-file-name "publicsuffix.txt" data-directory)
               ;; Debian and Fedora
               "/usr/share/publicsuffix/public_suffix_list.dat"
               ;; FreeBSD port
               "/usr/local/share/public_suffix_list/public_suffix_list.dat"))
        #'file-newer-than-file-p)))

(defun url-domsuf-parse-file ()
  (with-temp-buffer
    (with-auto-compression-mode
      (insert-file-contents (url-domsuf--public-suffix-file)))
    (let ((domains nil)
	  domain exception)
      (while (not (eobp))
	(when (not (looking-at "[/\n\t ]"))
	  ;; !pref.aichi.jp means that it's allowed.
	  (if (not (eq (following-char) ?!))
	      (setq exception nil)
	    (setq exception t)
	    (forward-char 1))
	  (setq domain (buffer-substring (point) (line-end-position)))
	  (cond
	   ((string-match "\\`\\*\\." domain)
	    (setq domain (substring domain 2))
	    (push (cons domain (1+ (length (split-string domain "[.]"))))
		  domains))
	   (exception
	    (push (cons domain t) domains))
	   (t
	    (push (cons domain nil) domains))))
	(forward-line 1))
      (setq url-domsuf-domains (nreverse domains)))))

(defun url-domsuf--build-index (domains)
  (let ((exact (make-hash-table :test 'equal :size (length domains)))
        (wildcard (make-hash-table :test 'equal))
        (idx 0))
    (dolist (elem domains)
      (let ((entry (car elem))
            (modifier (cdr elem)))
        (cond
         ((null modifier)
          (puthash entry (cons idx nil) exact))
         ((eq modifier t)
          (puthash entry (cons idx t) exact))
         ((numberp modifier)
          (push (cons modifier idx) (gethash entry wildcard)))))
      (setq idx (1+ idx)))
    (vector domains exact wildcard)))

(defun url-domsuf--index ()
  (unless url-domsuf-domains
    (url-domsuf-parse-file))
  (unless (and url-domsuf--index
               (eq (aref url-domsuf--index 0) url-domsuf-domains))
    (setq url-domsuf--index (url-domsuf--build-index url-domsuf-domains)))
  url-domsuf--index)

(defun url-domsuf-cookie-allowed-p (domain)
  (let* ((index (url-domsuf--index))
         (exact (aref index 1))
         (wildcard (aref index 2))
         (domain-bits (split-string domain "[.]"))
         (length (length domain-bits))
         (upper-domain (mapconcat #'identity (cdr domain-bits) "."))
         (exact-hit (gethash domain exact))
         (wc-entries (gethash upper-domain wildcard))
         (wildcard-idx nil))
    (while (and wc-entries (null wildcard-idx))
      (if (= length (caar wc-entries))
          (setq wildcard-idx (cdar wc-entries))
        (setq wc-entries (cdr wc-entries))))
    (cond
     ((and exact-hit (or (null wildcard-idx)
                         (> (car exact-hit) wildcard-idx)))
      (cdr exact-hit))
     (wildcard-idx nil)
     (t t))))

(provide 'url-domsuf)

;;; url-domsuf.el ends here
