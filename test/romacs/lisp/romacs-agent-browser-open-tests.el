;;; romacs-agent-browser-open-tests.el --- Pages as they open: events and their text -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'romacs-agent-browser)
(require 'romacs-agent-browser-tests)
(require 'romacs-browser-read)

(defvar romacs-browser-adblock-lists)
(defvar romacs-browser-adblock--sent)
(defvar romacs-browser-popup-claim-functions)
(defvar romacs-browser-popup-close-action)
(defvar romacs-browser-dialogs-claim-functions)

(ert-deftest romacs-agent-browser-open-hears-load-during-show ()
  (let* ((request (list :cancelled nil))
         (romacs-mcp-serving t) (romacs-mcp--active request)
         (romacs-agent-browser--watches nil)
         (romacs-agent-browser--opened (make-hash-table))
         (romacs-agent-browser--owners (make-hash-table))
         (romacs-agent-browser--late (make-hash-table))
         (romacs-agent-browser--last (make-hash-table))
         (romacs-browser-page-functions nil)
         (romacs-browser-popup-claim-functions nil)
         (romacs-browser-dialogs-claim-functions nil)
         (romacs-agent-browser--timer nil)
         (romacs-browser-opened-functions nil)
         (romacs-browser--buffers (make-hash-table)))
    (cl-letf (((symbol-function 'romacs-browser--open) (lambda (&rest _) 42))
              ((symbol-function 'romacs-browser-close-page) #'ignore)
              ((symbol-function 'romacs-agent-browser--show)
               (lambda (page) (run-hook-with-args 'romacs-browser-page-functions page 'load-finished nil)))
              ((symbol-function 'romacs-browser-load-ended) #'always)
              ((symbol-function 'romacs-browser-page-state) (lambda (_) '(:url "u")))
              ((symbol-function 'romacs-browser-read-head)
               (lambda (page &rest _)
                 (romacs-agent-browser--hear page 'popup '(:popup-page 8 :url "p"))
                 (setf (plist-get request :cancelled) t)
                 (error "No document"))))
      (unwind-protect
          (progn
            (should (equal (gethash "note" (romacs-agent-browser--open
                                           (romacs-mcp--object "url" "http://127.0.0.1/" "show" t)))
                           "The page could not be read: No document"))
            (should-not romacs-agent-browser--watches)
            (should (equal (romacs-agent-browser--take-late 42) '("after browser_open: opened page 8 p"))))
        (when (timerp romacs-agent-browser--timer) (cancel-timer romacs-agent-browser--timer))
        (when-let* ((buffer (gethash 42 romacs-browser--buffers))) (kill-buffer buffer))))))

(ert-deftest romacs-agent-browser-shown-popup-closes-itself-on-cef ()
  "Showing a hidden login popup preserves its close action and the user's window."
  (romacs-agent-browser-tests--on-cef '(("one.html" . "<title>Opener</title>"))
    (save-window-excursion
      (delete-other-windows)
      (let* ((original (selected-window))
             (buffer (window-buffer original))
             (opener (gethash "page" (romacs-agent-browser-tests--call
                                      #'romacs-agent-browser--open "url" (funcall url "one.html")))))
        (dolist (romacs-browser-popup-close-action '(kill bury keep))
          (romacs-agent-browser-tests--value opener "window.login = open('about:blank', '_blank', 'width=400'), 1")
          (let* ((page (romacs-agent-browser-tests--until
                        (lambda () (car (remq opener (romacs-browser-pages))))))
                 (popup (car (gethash page romacs-agent-browser--opened))))
            (should (buffer-live-p popup))
            (should-not (get-buffer-window popup))
            (unwind-protect
                (progn
                  (romacs-agent-browser-tests--call #'romacs-agent-browser--show-tool "page" page)
                  (should (get-buffer-window popup))
                  (romacs-agent-browser-tests--value page "onmessage = () => window.close(), 1")
                  (romacs-agent-browser-tests--value opener "login.postMessage('done', '*')")
                  (should (romacs-agent-browser-tests--until (lambda () (not (romacs-browser-page-buffer page)))))
                  (should (eq (selected-window) original))
                  (should (eq (window-buffer original) buffer))
                  (if (eq romacs-browser-popup-close-action 'keep)
                      (should (get-buffer-window popup))
                    (should (equal (window-list) (list original))))
                  (should (eq (buffer-live-p popup) (not (eq romacs-browser-popup-close-action 'kill)))))
              (when (buffer-live-p popup) (kill-buffer popup)))))))))

(defconst romacs-agent-browser-open-tests--cut-emoji
  '(("cut.html" . "<meta charset=utf-8><p></p>
<script>document.querySelector('p').textContent = 'cut 😀'.slice(0, -1)</script>")))

(ert-deftest romacs-agent-browser-snapshot-cut-emoji-on-cef ()
  (romacs-agent-browser-tests--on-cef romacs-agent-browser-open-tests--cut-emoji
    (let* ((open (romacs-agent-browser-tests--call #'romacs-agent-browser--open
                                                  "url" (funcall url "cut.html") "include" "none"))
           (read (romacs-agent-browser-tests--call #'romacs-agent-browser--snapshot
                                                  "page" (gethash "page" open) "include" "text")))
      (should (equal (gethash "text" read) "cut �")))))

(defun romacs-agent-browser-open-tests--preview (server path &optional owner)
  "Open OWNER's named preview at PATH on the loopback SERVER."
  (let ((romacs-mcp--active (list :peer (or owner 'mine))))
    (romacs-agent-browser-tests--call
     #'romacs-agent-browser--open "url" (format "http://127.0.0.1:%s/%s" (process-contact server :service) path)
     "preview" "site" "show" t)))

(defmacro romacs-agent-browser-open-tests--with-site (&rest body)
  "Run BODY with a private preview server and window layout."
  (declare (indent 0))
  `(romacs-agent-browser-tests--on-cef nil
     (ignore url)
     (save-window-excursion
       (delete-other-windows)
       (let ((server (make-network-process
                      :name "preview" :server t :noquery t :family 'ipv4 :host "127.0.0.1" :service t
                      :filter (lambda (peer _)
                                (process-send-string peer "HTTP/1.0 200 OK\r\n\r\n<title>Site</title>")
                                (process-send-eof peer))))
             (romacs-agent-browser--previews (make-hash-table))
             (romacs-agent-browser--owners (make-hash-table)))
         (unwind-protect (progn ,@body) (delete-process server))))))

(ert-deftest romacs-agent-browser-dead-preview-reuses-its-window-on-cef ()
  "A failed restart and a later retry must keep exactly one shown slot."
  (romacs-agent-browser-open-tests--with-site
    (let* ((open #'romacs-agent-browser-open-tests--preview)
           (page (gethash "page" (funcall open server "one")))
           (buffer (romacs-browser-page-buffer page))
           (window (get-buffer-window buffer)))
      (should window)
      (dolist (path '("two" "failed" "three"))
        (romacs-browser-shutdown)
        (let* ((old page)
               (romacs-browser-helper-program (if (equal path "failed") (expand-file-name "missing" dir)
                                                romacs-browser-helper-program))
               (reply (funcall open server path)))
          (setq page (gethash "page" reply))
          (should-not (eq page old))
          (should (eq buffer (romacs-browser-page-buffer page)))
          (should (eq window (get-buffer-window buffer)))
          (should (= (length (window-list)) 2))
          (should (equal (romacs-browser-pages) (list page)))
          (should (equal (hash-table-keys romacs-agent-browser--previews) (list page)))
          (should (equal (hash-table-keys romacs-agent-browser--owners) (list page)))
          (should (eq (gethash page romacs-agent-browser--owners) 'mine))
          (should-not (gethash page romacs-agent-browser--opened))
          (if (equal path "failed")
              (should (string-match-p "missing" (gethash "note" reply)))
            (should (string-suffix-p path (gethash "url" reply)))
            (should (eq (gethash "shown" reply) (if (plist-get (romacs-browser-status) :headless) :false t))))))
      (romacs-agent-browser-tests--call #'romacs-agent-browser--close "page" page)
      (should-not (buffer-live-p buffer))
      (should (zerop (hash-table-count romacs-agent-browser--previews))))))

(ert-deftest romacs-agent-browser-dead-preview-keeps-other-owners-on-cef ()
  "Watch before any opening hook can wait.  Leave other owners' pages alone."
  (romacs-agent-browser-open-tests--with-site
    (let* ((open #'romacs-agent-browser-open-tests--preview)
           (old (gethash "page" (funcall open server "one")))
           (buffer (romacs-browser-page-buffer old)))
      (romacs-browser-shutdown)
      (let* ((window-min-width (frame-width)) (window-min-height (frame-height))
             (other (gethash "page" (funcall open server "two" 'other))))
        (should (gethash other romacs-agent-browser--opened))
        (should (eq (buffer-local-value 'romacs-browser-page buffer) old))
        (romacs-browser-shutdown)
        (let* ((reply (funcall open server "three" 'other))
               (next (gethash "page" reply)))
          (should (eq (gethash "shown" reply) :false))
          (should (gethash next romacs-agent-browser--opened))
          (should-not (gethash other romacs-agent-browser--owners))
          (should-not (romacs-browser-page-buffer other))))
      (let* (watched released
             (romacs-browser-opened-functions
              (cons (lambda (id)
                      (setq watched (romacs-agent-browser--owner id)
                            released (not (romacs-browser-page-buffer old)))
                      (romacs-browser--deliver old 'closed nil))
                    romacs-browser-opened-functions))
             (new (gethash "page" (funcall open server "four"))))
        (should released)
        (should (eq (car watched) new))
        (should (eq (buffer-local-value 'romacs-browser-page buffer) new))
        (should (eq new (romacs-agent-browser--preview "site" 'mine)))))))

(ert-deftest romacs-agent-browser-preview-leaves-a-replaced-buffer ()
  "The old id can still name a buffer while that buffer already owns another page."
  (let ((romacs-agent-browser--owners (make-hash-table))
        (romacs-agent-browser--previews (make-hash-table))
        (romacs-browser--buffers (make-hash-table)))
    (with-temp-buffer
      (romacs-browser-own-page 7 (current-buffer))
      (puthash 7 'mine romacs-agent-browser--owners)
      (puthash 7 "site" romacs-agent-browser--previews)
      (should (eq 7 (romacs-agent-browser--preview "site" 'mine)))
      (should-not (romacs-agent-browser--preview "other" 'mine))
      (romacs-browser-own-page 8 (current-buffer))
      (should-not (romacs-agent-browser--preview "site" 'mine)))))

(provide 'romacs-agent-browser-open-tests)
;;; romacs-agent-browser-open-tests.el ends here
