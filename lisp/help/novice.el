;;; novice.el --- handling of disabled commands ("novice mode")  -*- lexical-binding: t -*-

;; Copyright (C) 1985-1987, 1994, 2001-2026 Free Software Foundation,
;; Inc.

;; Maintainer: emacs-devel@gnu.org
;; Keywords: internal, help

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

;; This mode provides a hook which is, by default, attached to various
;; putatively dangerous commands in a (probably futile) attempt to
;; prevent lusers from shooting themselves in the feet.

;;; Code:

;; This function is called (by autoloading)
;; to handle any disabled command.
;; The command is found in this-command
;; and the keys are returned by (this-command-keys).

;;;###autoload
(defvar disabled-command-function 'disabled-command-function
  "Function to call to handle disabled commands.
If nil, the feature is disabled, i.e., all commands work normally.")

(defun disabled-command--help (cmd keys)
  "What a question about the disabled CMD, invoked by KEYS, explains.
What was asked for and what each answer does come first, then why CMD is
disabled or the first paragraph of its documentation."
  (concat
   (if (string-prefix-p "M-x" (key-description keys))
       (format "The command %s is disabled.\n" cmd)
     (substitute-command-keys
      (format "\\`%s' runs %s, which is disabled.\n" (key-description keys) cmd)))
   (substitute-command-keys "\
\\`n'    (also \\`C-g') leave it disabled and do nothing
\\`y'    enable it, and never ask again
\\`SPC'  use it this once, and leave it disabled
\\`!'    use it, and enable all disabled commands this session\n\n")
   (if (stringp (get cmd 'disabled))
       (get cmd 'disabled)
     (concat
      "It is disabled because new users often find it confusing.\n\n"
      (car (split-string (or (ignore-errors (documentation cmd)) "Not documented.") "\n\n"))))))

;; It is ok here to assume that this-command is a symbol
;; because we won't get called otherwise.
;;;###autoload
(defun disabled-command-function (&optional cmd keys)
  (let* ((cmd (or cmd this-command))
         (keys (or keys (this-command-keys)))
         (help-string (disabled-command--help cmd keys))
         (char (car (read-multiple-choice "Use this command?"
                                          '((?n "no")
                                            (?y "yes")
                                            (?\s "only once")
                                            (?! "use and enable all"))
                                          help-string
                                          "*Disabled Command*"))))
    (pcase char
      (?\C-g (setq quit-flag t))
      (?! (setq disabled-command-function nil))
      (?y (enable-command cmd)))
    (unless (char-equal char ?n)
      (call-interactively cmd))))

(defun en/disable-command (command disable)
  "Set COMMAND's `disabled' property to DISABLE.
Nothing is written: the image keeps it, and the init is its owner's."
  (unless (commandp command)
    (error "Invalid command name `%s'" command))
  (put command 'disabled disable))

;;;###autoload
(defun enable-command (command)
  "Allow COMMAND to be executed without special confirmation from now on.
COMMAND must be a symbol.  To keep this past an image reset, put
\=`(put \='COMMAND \='disabled nil)' in your init."
  (interactive "CEnable command: ")
  (en/disable-command command nil))

;;;###autoload
(defun disable-command (command)
  "Require special confirmation to execute COMMAND from now on.
COMMAND must be a symbol.  To keep this past an image reset, put
\=`(put \='COMMAND \='disabled t)' in your init."
  (interactive "CDisable command: ")
  (en/disable-command command t))

(provide 'novice)

;;; novice.el ends here
