;;; package-compat-tests.el --- Installed package entry points  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'dbus)
(require 'battery)

(ert-deftest package-compat-notifications-deliver-without-a-bus ()
  (require 'notifications)
  (let ((system-type 'gnu/linux) command)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args) (setq command (plist-get args :command)))))
      (notifications-notify :title "-title" :body "-body" :timeout 0
                            :urgency 'critical :actions '("open" "Open"))
      (should (equal command '("notify-send" "--app-name=Romacs" "--expire-time=0"
                               "--urgency=critical" "--" "-title" "-body")))
      (notifications-notify :title "Update" :urgency 'unknown)
      (should (member "--urgency=normal" command))
      (should-not (notifications-close-notification 1))
      (should-not (notifications-get-capabilities)))))

(ert-deftest package-compat-notifications-missing-helper ()
  (require 'notifications)
  (let ((system-type 'gnu/linux) (exec-path nil))
    (should-not (notifications-notify :title "Update"))))

(ert-deftest package-compat-dbus-probes-and-errors ()
  (should-not (dbus-list-activatable-names))
  (should-not (dbus-list-known-names :session))
  (should-not (dbus-ping :session "org.example.Test"))
  (should-error (dbus-register-signal :session nil "/" "org.example.Test" "Changed" #'ignore)
                :type 'dbus-error)
  (should-error (dbus-call-method :session "org.example.Test" "/" "org.example.Test" "Ping")
                :type 'dbus-error)
  (should-not (dbus-ignore-errors
                (dbus-get-property :session "org.example.Test" "/" "org.example.Test" "State"))))

(ert-deftest package-compat-fj-entities-and-multipart ()
  (require 'mm-url)
  (should (equal (mm-url-decode-entities-string "&amp;&#65;&#x42;") "&AB"))
  (let ((body (mm-url-encode-multipart-form-data
               '(("file" . (("filename" . "a.txt") ("filedata" . "data")))) "bound")))
    (should (string-search "filename=\"a.txt\"" body))
    (should (string-suffix-p "\r\n\r\ndata\r\n--bound--\r\n" body))))

(ert-deftest package-compat-saved-upower-selector ()
  (let ((battery-status-function 'battery-upower)
        (battery-mode-line-format "%p") (battery-echo-area-format "%p")
        (battery-update-timer nil) (display-battery-mode nil)
        (global-mode-string nil) (battery-mode-line-string ""))
    (battery)
    (display-battery-mode 1)
    (should-not display-battery-mode)
    (should-not battery-update-timer)
    (battery-update)
    (should (equal battery-mode-line-string ""))))

(provide 'package-compat-tests)
;;; package-compat-tests.el ends here
