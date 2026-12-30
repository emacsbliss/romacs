;;; romacs-mail-search-state.el --- Present mail search counts and errors -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Format the state from romacs-mail-search-core.el for the search field
;; and the thread list.

;;; Code:

(require 'romacs-mail-search-core)
(require 'romacs-quantity)

(defun romacs-mail-search-state-says (state)
  "What to say beside the query typed: how many threads it finds, why none
can be found, or that this is not known yet."
  (cond ((null (romacs-mail-search-state-wanted state)) "")
        ((romacs-mail-search-state-error state))
        ((not (romacs-mail-search-state-own-p state)) "...")
        ((romacs-mail-search-state-total state) (romacs-counted (romacs-mail-search-state-total state) "thread"))
        ("")))

(defun romacs-mail-search-state-count (state)
  "How many threads STATE's list has, as `romacs-mail-search-state-says' has it."
  (if (romacs-mail-search-state-error state) "" (romacs-mail-search-state-says state)))

(provide 'romacs-mail-search-state)
;;; romacs-mail-search-state.el ends here
