;;; command-completion.el --- PATH entries for Shell and Eshell -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(declare-function romacs--command-completions "romacs-vm/src/prims/filename.rs"
                  (file directory access directories))

(defun command-completion-files (prefix dir cwd access seen &optional ignored skip-denied)
  "Collect commands matching PREFIX in accessible PATH directory DIR.
Allow directories only in CWD.  ACCESS is a file predicate or nil.
Skip names matching IGNORED or already accepted in hash table SEEN.
With SKIP-DENIED, ignore permission errors listing DIR.
Return new names in directory order, recording them in SEEN."
  (let* ((directories (string-equal dir cwd))
         (fallback (or completion-regexp-list
                       (and access (not (subrp (indirect-function access))))
                       (not (subrp (symbol-function 'file-name-all-completions)))
                       (not (subrp (symbol-function 'file-directory-p)))))
         (files
          (condition-case err
              (let ((local (if fallback t
                             (romacs--command-completions prefix dir access directories))))
                ;; Handlers own both the listing and the individual file tests.
                (if (eq local t)
                    (progn (setq fallback t) (file-name-all-completions prefix dir))
                  local))
            (permission-denied
             (unless skip-denied (signal (car err) (cdr err))))))
         result)
    (dolist (file files result)
      (unless (or (gethash file seen) (and ignored (string-match ignored file)))
        (when (or (not fallback)
                  (let ((path (concat dir file)))
                    (and (or directories (not (file-directory-p path)))
                         (or (null access) (funcall access path)))))
          (puthash file t seen)
          (push file result))))))

(provide 'command-completion)
;;; command-completion.el ends here
