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
  (with-demoted-errors "Notification error: %S"
    (romacs-notify (or (plist-get params :title) "Romacs")
                   (plist-get params :body)
                   (plist-get params :timeout)
                   (pcase (plist-get params :urgency)
                     ('low 'low)
                     ('critical 'critical)
                     (_ 'normal)))
    nil))

(defun notifications-close-notification (_id &optional _bus)
  "Return nil because local notifications cannot be withdrawn."
  nil)

(defun notifications-get-capabilities (&optional _bus)
  "Return nil because the helper advertises no optional capabilities."
  nil)

(provide 'notifications)
;;; notifications.el ends here
