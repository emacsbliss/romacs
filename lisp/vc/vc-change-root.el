;;; vc-change-root.el --- The repository a view is of, and its revisions  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; What every view of a repository starts from: its root, whether that is
;; still there after a restart, and a revision of it read with completion.

;;; Code:

(require 'vc)
(require 'romacs-desktop-view)
(require 'vc-ref-tag)

(declare-function romacs-complete-refresh "romacs-complete" (minibuffer))
(defvar romacs-complete-loading)

(defun vc-change-cancel (handle)
  "Stop HANDLE, a backend call's stopper; a call already over is left alone."
  (when (functionp handle) (funcall handle)))

(defun vc-change--root ()
  "The repository root of `default-directory', or a user error."
  (let ((backend (vc-responsible-backend default-directory t)))
    (or (and backend (vc-call-backend backend 'root default-directory))
        (user-error "Not in a version-controlled directory"))))

(defun vc-change-path (file root)
  "The absolute name of FILE, a path in the repository at ROOT as the
backend names it: one starting with a tilde is no home directory."
  (expand-file-name (concat "./" file) root))

(defun vc-change-unlinked-path (file root)
  "FILE's path under ROOT, a true name; refused once a link leads there."
  (let* ((path (vc-change-path file root)) (parent (file-name-directory path)))
    (unless (equal (file-truename parent) parent) (error "%s is behind a link now" file))
    path))

(defvar vc-change-revision-history nil
  "Revisions read for change views.")

(defun vc-change-read-name (prompt root fn extract &optional default history)
  "Read a name with PROMPT, completing those that EXTRACT gives of the value
backend FN calls back with for ROOT.  The prompt shows without waiting for
them, and offers them once they come, with the sign of their kind if they
have one (`vc-ref-tag-affixate').  DEFAULT is for empty input, HISTORY the
variable names read are kept in."
  (let* ((names nil) (minibuffer nil) (loading t)
         (stop (vc-call-backend (vc-responsible-backend root) fn root
                                (lambda (value err)
                                  (setq loading nil names (unless err (funcall extract value)))
                                  (when (buffer-live-p minibuffer)
                                    (with-current-buffer minibuffer (setq-local romacs-complete-loading nil))
                                    (when (fboundp 'romacs-complete-refresh)
                                      (romacs-complete-refresh minibuffer)))))))
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (setq minibuffer (current-buffer))
              (setq-local romacs-complete-loading loading))
          (substring-no-properties
           (completing-read prompt
                            (lambda (string predicate action)
                              (if (eq action 'metadata)
                                  (and names (get-text-property 0 'vc-ref-kind (car names))
                                       '(metadata (affixation-function . vc-ref-tag-affixate)))
                                (complete-with-action action names string predicate)))
                            nil nil nil history default)))
      ;; Another prompt may have its buffer next, and stopping the call can answer it.
      (setq minibuffer nil)
      (vc-change-cancel stop))))

(defun vc-change--other-revisions (names)
  "NAMES of revisions but the one that is checked out whatever it is."
  (seq-remove (lambda (name) (eq (get-text-property 0 'vc-ref-kind name) 'head)) names))

(defun vc-change-read-revision (prompt root &optional other)
  "Read a revision of ROOT with PROMPT, completing its names.
With OTHER, the name of the commit checked out is not offered."
  (vc-change-read-name prompt root 'change-revisions (if other #'vc-change--other-revisions #'identity)
                       nil 'vc-change-revision-history))

(defun vc-change-check-root (root backend)
  "Signal why ROOT is no more the root of the BACKEND repository it was when
a view of it was saved, if it is not: gone, or just inside another one."
  (let ((name (abbreviate-file-name (directory-file-name root)))
        (now (and (file-directory-p root) (vc-responsible-backend root t))))
    (cond ((not (file-directory-p root)) (error "%s no longer exists" name))
          ((not now) (error "%s is no longer under version control" name))
          ((not (and (eq now backend) (file-equal-p (vc-call-backend now 'root root) root)))
           (error "%s is no longer a %s repository of its own" name backend)))))

(defun vc-change-read-changed ()
  "Read this view again, its repository or what it shows of it having
changed: a restored one from the start, whatever it was reading."
  (or (romacs-desktop-view-supersede) (funcall revert-buffer-function nil t)))

(provide 'vc-change-root)
;;; vc-change-root.el ends here
