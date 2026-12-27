;;; romacs-release.el --- Check for a newer Romacs release  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; GitHub's latest release redirects to the tag.  Read just that
;; destination, without following it or fetching the release page.

;;; Code:

(defcustom romacs-check-for-updates-at-startup t
  "Whether the welcome page checks GitHub for a new Romacs release.
Check at most once a day with curl.  Romacs never installs updates."
  :type 'boolean
  :group 'romacs)

(defconst romacs-release--url "https://github.com/romacs-org/romacs/releases/")

(defun romacs-release--newer (current redirect)
  "Return the stable version in REDIRECT if newer than CURRENT."
  (let ((prefix (concat romacs-release--url "tag/v")))
    (when (string-prefix-p prefix redirect)
      (let ((version (substring redirect (length prefix))))
        (and (string-match-p "\\`[0-9]+\\.[0-9]+\\.[0-9]+\\'" version)
             (version< current version)
             version)))))

(defun romacs-release--report (redirect notify)
  (when-let* (romacs-check-for-updates-at-startup
              (version (romacs-release--newer (romacs-version) redirect)))
    (funcall notify version)))

(defun romacs-release--fetch (file notify)
  "Ask for the release redirect alone and cache it in FILE."
  (let ((default-directory temporary-file-directory) (output ""))
    (make-process
     :name "romacs-release" :noquery t :connection-type 'pipe
     :command (list "curl" "-q" "--silent" "--fail" "--max-time" "8"
                    "--head" "--output" "/dev/null" "--write-out" "%{redirect_url}"
                    (concat romacs-release--url "latest"))
     :filter (lambda (_process chunk) (setq output (concat output chunk)))
     :sentinel
     (lambda (process _event)
       (when (and (eq (process-status process) 'exit)
                  (zerop (process-exit-status process)))
         (ignore-errors (romacs-replace-file-private file output))
         (romacs-release--report output notify))))))

(put 'romacs-release--fetch 'romacs-lint-cost '(process . "starts curl asynchronously"))

(defun romacs-release-check (notify)
  "Call NOTIFY with a newer stable Romacs version if available.
Use the cached redirect for a day.  An empty file records an attempt
so that starting offline does not cause a request on every launch."
  (when romacs-check-for-updates-at-startup
    (require 'xdg)
    (require 'romacs-replace-file)
    (condition-case nil
        (let* ((file (expand-file-name "romacs/latest-release" (xdg-cache-home)))
               (attrs (file-attributes file))
               (modified (and attrs (file-attribute-modification-time attrs))))
          (if (and modified (<= 0 (- (float-time) (float-time modified)) 86400))
              (romacs-release--report
               (with-temp-buffer (insert-file-contents file nil 0 256) (buffer-string)) notify)
            (make-directory (file-name-directory file) t)
            (romacs-replace-file-private file "")
            (romacs-release--fetch file notify)))
      (file-error nil))))

(put 'romacs-release-check 'romacs-lint-cost '(process . "may start an asynchronous release check"))

(provide 'romacs-release)
;;; romacs-release.el ends here
