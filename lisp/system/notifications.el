;;; notifications.el --- Desktop notifications for packages  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(autoload 'romacs-notify "romacs-notify")

;; Some clients remove their callbacks from these even without action support.
(defvar notifications-on-action-map nil)
(defvar notifications-on-action-object nil)

(defun notifications-notify (&rest params)
  "Send a desktop notification using the supported keys of PARAMS.
Use :title and :body, plus :timeout in milliseconds and :urgency on
Linux.  The local helper provides no notification ID or callbacks."
  (romacs-notify (or (plist-get params :title) "Romacs")
                 (plist-get params :body)
                 (plist-get params :timeout)
                 (plist-get params :urgency))
  nil)

(defun notifications-close-notification (_id &optional _bus)
  "Return nil because local notifications cannot be withdrawn."
  nil)

(defun notifications-get-capabilities (&optional _bus)
  "Return nil because the helper advertises no optional capabilities."
  nil)

(defun notifications-get-server-information (&optional _bus)
  "Return nil because the helper exposes no server information."
  nil)

(provide 'notifications)
;;; notifications.el ends here
