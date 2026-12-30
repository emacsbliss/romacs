;;; romacs-mail-buffer-test-support.el --- Which mail buffers are a test's  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A mail fixture ends the views and drafts made in it, and none that its user
;; had: a test can run in a session that is in use.

;;; Code:

(require 'message)
(require 'romacs-mail-search)
(require 'romacs-mail-show)
(require 'romacs-mail-tree)

(defvar romacs-mail-test-buffers--kept t
  "The buffers from before the fixture that runs, which binds this.
Outside one it is t: no buffer is a test's.")

(defun romacs-mail-test-buffers--ours-p (buffer)
  "Whether BUFFER is a mail view or draft made since the fixture began."
  (and (listp romacs-mail-test-buffers--kept)
       (not (memq buffer romacs-mail-test-buffers--kept))
       (or (string-match-p "\\`\\*\\(?:romacs-mail\\|Mail HTML: \\|Mail: \\|Thread: \\|Message: \\|unsent mail\\)"
                           (buffer-name buffer))
           ;; A thread's view goes by its subject, an answer by whom it is to.
           (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                                    '(romacs-mail-show-mode romacs-mail-tree-mode romacs-mail-search-mode message-mode)))))

(defun romacs-mail-test-buffers--kill ()
  "Kill the mail views and drafts made since the fixture began."
  (dolist (buffer (buffer-list))
    ;; One can take another with it.
    (when (and (buffer-live-p buffer) (romacs-mail-test-buffers--ours-p buffer))
      (let ((kill-buffer-query-functions nil)) (kill-buffer buffer)))))

(defmacro romacs-mail-test-buffers--excursion (&rest body)
  "Run BODY, then have the windows as they were and end its views and drafts."
  (declare (indent 0) (debug t))
  `(let ((romacs-mail-test-buffers--kept (buffer-list))
         (message-buffer-list nil)) ; Message kills the oldest of these.
     (unwind-protect (save-window-excursion ,@body)
       (romacs-mail-test-buffers--kill))))

(provide 'romacs-mail-buffer-test-support)
;;; romacs-mail-buffer-test-support.el ends here
