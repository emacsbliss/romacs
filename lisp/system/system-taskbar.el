;;; system-taskbar.el --- System GUI taskbar/dock/launcher status display -*- lexical-binding: t -*-

;; Copyright (C) 2025-2026 Free Software Foundation, Inc.

;; Author: Stephane Marks
;; Maintainer: emacs-devel@gnu.org
;; Keywords: system-interface
;; Package-Requires: ((emacs "31.1"))

;; This file is part of Romacs.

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
;; Keep the mode and status API available to callers on hosts without
;; a taskbar implementation.
;;; Code:

(defgroup system-taskbar nil
  "System GUI taskbar icon badge, progress report, alerting."
  :group 'system-interface
  :version "31.1")

(defcustom system-taskbar-use-progress-reporter t
  "Supplement progress-reporters with GUI taskbar icon progress bars.
Set this before enabling `system-taskbar-mode'."
  :type 'boolean
  :version "31.1")

(defcustom system-taskbar-clear-attention-on-frame-focus t
  "Clear the icon attention indicator when any GUI frame is focused.
Back ends that automatically clear the attention indicator, such as
macOS/GNUstep, ignore this option."
  :type 'boolean
  :version "31.1")

(defun system-taskbar-progress-reporter-install ()
  "Install system taskbar progress reporter."
  (add-hook 'progress-reporter-update-functions
            #'system-taskbar--progress-reporter-update))

(defun system-taskbar-progress-reporter-remove ()
  "Remove system taskbar progress reporter."
  (remove-hook 'progress-reporter-update-functions
               #'system-taskbar--progress-reporter-update))

;;;###autoload
(define-minor-mode system-taskbar-mode
  "System GUI taskbar icon badge, progress report, alerting."
  :global t
  (when noninteractive
    (warn "Batch mode does not support `system-taskbar'"))
  (if system-taskbar-mode
      (progn
        (setq system-taskbar-mode nil)
        (warn "`system-taskbar' could not be initialized"))
    (system-taskbar-progress-reporter-remove)))

(defun system-taskbar-badge (&optional _count)
  "Display COUNT as an overlay on the system taskbar Romacs icon.
If COUNT is an integer, display that.
If COUNT is a string on back ends that support strings, display that.
The string should be short.
On back ends which do not support strings, convert COUNT to an integer
using `string-to-number' and testing `integerp', or nil if that fails.
If COUNT is nil or an empty string, remove the counter."
  nil)

(defun system-taskbar-attention (&optional _urgency _timeout)
  "Flash the system taskbar icon and/or frame to alert the user.
URGENCY can be one of the symbols `informational', or `critical'.
If URGENCY is nil, clear the attention indicator.

The attention indicator is cleared by the earliest of bringing the Romacs
GUI into focus, or after TIMEOUT seconds.  If TIMEOUT is nil, the system
GUI behavior has priority.

On some back ends, `critical' has the same effect as `informational'."
  nil)

(defun system-taskbar-progress (&optional _progress)
  "Display a progress indicator overlay on the system taskbar icon.
PROGRESS is a float in the range 0.0 to 1.0.
If PROGRESS is nil, remove the progress indicator."
  nil)

(defun system-taskbar--progress-reporter-update (_reporter _state _text)
  nil)

(provide 'system-taskbar)

;;; system-taskbar.el ends here
