;;; url-http-sentinel-tests.el --- url-http sentinels with detached processes  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A connection loses its buffer when the retrieval buffer is killed or
;; the connection is marked free.  Its sentinel must then leave the
;; current buffer alone while still dropping it from the idle pool.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'url-http)

(defvar url-http-response-status)
(defvar url-http-end-of-headers)
(defvar url-http-response-version)

(defmacro url-http-sentinel-tests--with-process (var buffer &rest body)
  "Bind VAR to a pipe process attached to BUFFER and run BODY.
BUFFER nil detaches the process.  Delete the process afterwards."
  (declare (indent 2))
  `(let ((,var (make-pipe-process :name "url-http-sentinel-test"
                                  :buffer ,buffer :noquery t)))
     (unwind-protect (progn ,@body)
       (delete-process ,var))))

(defmacro url-http-sentinel-tests--recording-callback (calls &rest body)
  "Run BODY, pushing the current buffer onto CALLS on each callback."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'url-http-activate-callback)
              (lambda () (push (current-buffer) ,calls))))
     ,@body))

(ert-deftest url-http-end-of-document-sentinel-detached-process ()
  "A detached process leaves the current buffer intact and leaves the pool."
  (url-http-sentinel-tests--with-process proc nil
    (let ((url-http-open-connections (make-hash-table :test #'equal))
          (calls nil))
      (puthash '("example.org" . 80) (list proc) url-http-open-connections)
      (with-temp-buffer
        (insert "unrelated text")
        (url-http-sentinel-tests--recording-callback calls
          (url-http-end-of-document-sentinel proc "deleted\n"))
        (should (equal (buffer-string) "unrelated text")))
      (should-not calls)
      (should-not (gethash '("example.org" . 80) url-http-open-connections)))))

(ert-deftest url-http-end-of-document-sentinel-killed-buffer ()
  "A process whose buffer was killed runs no callback and leaves the pool."
  (let ((buffer (generate-new-buffer " *url-http-sentinel-test*")))
    (url-http-sentinel-tests--with-process proc buffer
      (kill-buffer buffer)
      (let ((url-http-open-connections (make-hash-table :test #'equal))
            (calls nil))
        (puthash '("example.org" . 80) (list proc) url-http-open-connections)
        (with-temp-buffer
          (insert "unrelated text")
          (url-http-sentinel-tests--recording-callback calls
            (url-http-end-of-document-sentinel proc "deleted\n"))
          (should (equal (buffer-string) "unrelated text")))
        (should-not calls)
        (should-not (gethash '("example.org" . 80)
                             url-http-open-connections))))))

(ert-deftest url-http-end-of-document-sentinel-http09-callback ()
  "A live buffer without a status line still reaches its callback."
  (let ((buffer (generate-new-buffer " *url-http-sentinel-test*"))
        (calls nil))
    (unwind-protect
        (url-http-sentinel-tests--with-process proc buffer
          (with-current-buffer buffer
            (insert "old document")
            (setq-local url-http-no-retry t))
          (let ((url-http-open-connections (make-hash-table :test #'equal)))
            (with-temp-buffer
              (url-http-sentinel-tests--recording-callback calls
                (url-http-end-of-document-sentinel proc "finished\n"))))
          (should (equal calls (list buffer)))
          (should (equal (with-current-buffer buffer (buffer-string))
                         "old document")))
      (kill-buffer buffer))))

(ert-deftest url-http-async-sentinel-detached-process ()
  "The connect sentinel ignores a process whose buffer is gone."
  (url-http-sentinel-tests--with-process proc nil
    (let ((calls nil))
      (with-temp-buffer
        (insert "unrelated text")
        (url-http-sentinel-tests--recording-callback calls
          (url-http-async-sentinel proc "open\n"))
        (should (equal (buffer-string) "unrelated text"))
        (should-not (local-variable-p 'url-http-connection-opened)))
      (should-not calls))))

(defun url-http-sentinel-tests--connect (proc origin callback)
  "Deliver a proxy's CONNECT response for redirected ORIGIN to PROC."
  (setq-local url-current-object (url-generic-parse-url origin)
              url-http-target-url url-current-object
              url-http-response-status nil
              url-http-response-version nil
              url-http-end-of-headers nil
              url-http-process proc
              url-http-connection-opened t
              url-http-after-change-function #'url-https-proxy-after-change-function
              url-callback-arguments (list (list :redirect origin))
              url-callback-function callback)
  (set-process-sentinel proc #'url-http-async-sentinel)
  (url-http-generic-filter proc "HTTP/1.1 200 Connection established\r\n\r\n"))

(ert-deftest url-http-proxy-rejected-tunnel ()
  "Deleting the tunnel during verification must not deliver CONNECT as HTTP."
  (with-temp-buffer
    (url-http-sentinel-tests--with-process proc (current-buffer)
      (let ((origin "https://origin.example/archive")
            (url-http-open-connections (make-hash-table :test #'equal))
            calls during-verification)
        (cl-letf (((symbol-function 'gnutls-available-p) #'always)
                  ((symbol-function 'gnutls-negotiate) (lambda (&rest _) proc))
                  ((symbol-function 'nsm-verify-connection)
                   (lambda (connection _host _port)
                     (setq during-verification
                           (list url-http-response-status url-http-end-of-headers
                                 url-http-response-version (buffer-string)))
                     (delete-process connection)
                     nil)))
          (url-http-sentinel-tests--connect proc origin (lambda (status) (push status calls))))
        (should (equal during-verification '(nil nil nil "")))
        (should (= (length calls) 1))
        (should (equal (plist-get (car calls) :redirect) origin))
        (let ((failure (plist-get (car calls) :error)))
          (should (eq (cadr failure) 'tls-failed))
          (should (string-match-p "origin\\.example" (nth 2 failure))))
        (should-not (process-live-p proc))
        (should (zerop (hash-table-count url-http-open-connections)))))))

(ert-deftest url-http-proxy-negotiation-error ()
  "A failed handshake closes the live socket before the callback can throw."
  (with-temp-buffer
    (url-http-sentinel-tests--with-process proc (current-buffer)
      (let ((url-http-open-connections (make-hash-table :test #'equal))
            calls live)
        (cl-letf (((symbol-function 'gnutls-available-p) #'always)
                  ((symbol-function 'gnutls-negotiate)
                   (lambda (&rest _) (error "handshake failed"))))
          (let ((err (should-error
                      (url-http-sentinel-tests--connect
                       proc "https://origin.example/"
                       (lambda (status)
                         (setq live (process-live-p proc))
                         (push (plist-get status :error) calls)
                         (error "caller failed"))))))
            (should (equal err '(error "caller failed")))))
        (should (= (length calls) 1))
        (should-not live)
        (should (eq (cadar calls) 'tls-failed))
        (should (zerop (hash-table-count url-http-open-connections)))))))

(ert-deftest url-http-sync-proxy-failure-after-redirect ()
  "Only TLS failure escapes the callback, after both buffers are cleaned up."
  (let ((first (generate-new-buffer " *url-first*"))
        (last (generate-new-buffer " *url-last*"))
        (failure '(error tls-failed "TLS verification failed for origin.example"))
        returned)
    (unwind-protect
        (cl-letf (((symbol-function 'url-retrieve)
                   (lambda (_url callback args &rest _)
                     (with-current-buffer first (setq-local url-redirect-buffer last))
                     (with-current-buffer last (apply callback (list :error failure) args))
                     (setq returned t)
                     first)))
          (let ((err (should-error (url-retrieve-synchronously "https://first.example"))))
            (should returned)
            (should (equal (error-message-string err) (nth 2 failure))))
          (should-not (buffer-live-p first))
          (should-not (buffer-live-p last)))
      (kill-buffer first)
      (kill-buffer last))))

(ert-deftest url-http-sync-waits-past-collected-redirect ()
  "A later redirect can collect the first buffer before the final reply."
  (with-temp-buffer
    (let ((first (current-buffer))
          (final (generate-new-buffer " *url-final*"))
          (url-dead-buffer-list nil)
          finish)
      (unwind-protect
          (cl-letf (((symbol-function 'url-retrieve)
                     (lambda (_url callback args &rest _)
                       (url-mark-buffer-as-dead first)
                       (setq finish (lambda ()
                                      (with-current-buffer final (apply callback nil args))))
                       first))
                    ((symbol-function 'accept-process-output)
                     (lambda (&rest _)
                       (if (buffer-live-p first)
                           (url-gc-dead-buffers)
                         (funcall finish)))))
            (should (eq (url-retrieve-synchronously "https://first.example" t t 1)
                        final)))
        (kill-buffer final)))))

(ert-deftest url-http-proxy-invalid-post ()
  "A verified tunnel cannot deliver a request that failed to encode."
  (with-temp-buffer
    (url-http-sentinel-tests--with-process proc (current-buffer)
      (let ((url-http-open-connections (make-hash-table :test #'equal))
            calls)
        (setq-local url-http-method "POST" url-http-data "private-λ"
                    url-http-proxy (url-generic-parse-url "http://proxy.example")
                    url-http-extra-headers nil url-http-referer nil
                    url-http-extensions-header nil)
        (cl-letf (((symbol-function 'gnutls-available-p) #'always)
                  ((symbol-function 'gnutls-negotiate) (lambda (&rest _) proc))
                  ((symbol-function 'nsm-verify-connection) (lambda (&rest _) proc)))
          (url-http-sentinel-tests--connect
           proc "https://origin.example/post" (lambda (status) (push status calls))))
        (should (= (length calls) 1))
        (let ((failure (plist-get (car calls) :error)))
          (should (eq (cadr failure) 'request-failed))
          (should (string-match-p "origin\\.example" (nth 2 failure)))
          (should-not (string-match-p "private" (prin1-to-string failure))))
        (should-not (process-live-p proc))
        (should (zerop (hash-table-count url-http-open-connections)))))))

;;; url-http-sentinel-tests.el ends here
