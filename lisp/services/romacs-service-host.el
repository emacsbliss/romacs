;;; romacs-service-host.el --- Paths, launch arguments and JSON codec of external services  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; What `romacs-service' asks of its host around the pure
;; `romacs-service-core': file names resolved on this system, a service's
;; launch arguments, the JSON codec of its wire lines, and whether its
;; `:on-hello' can be called.

;;; Code:

(require 'subr-x)
(require 'romacs-service-core)

;;; Path and program discovery

(defun romacs-service-core-private-ancestors (runtime-dir uid)
  "Return ordered directories that must be user-owned 0700 for RUNTIME-DIR/UID."
  ;; Darwin's /tmp symlink would fail the service ancestor check.
  (let ((root (if (and (stringp runtime-dir) (not (string-empty-p runtime-dir)))
                  (expand-file-name "romacs" runtime-dir)
                (format "%s/romacs-%d" (if (eq system-type 'darwin) "/private/tmp" "/tmp") uid))))
    (list root (expand-file-name "services" root))))

(defun romacs-service-core-socket-dir (runtime-dir uid)
  "Return the private services socket directory for RUNTIME-DIR and UID."
  (car (last (romacs-service-core-private-ancestors runtime-dir uid))))

(defun romacs-service-core-socket-path (spec directory option-val env-val)
  "Return SPEC's Unix socket path: OPTION-VAL, else ENV-VAL, else in DIRECTORY."
  (cond ((and (stringp option-val) (not (string-empty-p option-val))) (expand-file-name option-val))
        ((and (stringp env-val) (not (string-empty-p env-val))) (expand-file-name env-val))
        (t (expand-file-name (romacs-service-spec-socket-name spec) directory))))

(defun romacs-service-core-program-candidates (spec option-val path-match data-dirs)
  "Return ordered executable candidates for SPEC.
OPTION-VAL comes from a user option, PATH-MATCH from PATH lookup, and
DATA-DIRS from XDG data directories."
  (let ((program (romacs-service-spec-program spec))
        (candidates nil))
    (when (and (stringp option-val) (not (string-empty-p option-val)))
      (push (expand-file-name option-val) candidates))
    (when (and (stringp path-match) (not (string-empty-p path-match)))
      (push path-match candidates))
    (when (and (stringp program) (not (string-empty-p program)))
      (dolist (dir data-dirs)
        (when (and (stringp dir) (not (string-empty-p dir)))
          (push (expand-file-name (concat "romacs/services/" program) dir) candidates))))
    (delete-dups (nreverse candidates))))

(defun romacs-service-core-argv (spec socket)
  "Return argument tail for launching SPEC on SOCKET."
  (let ((args (romacs-service-spec-args spec)))
    (cond ((functionp args) (funcall args socket))
          ((listp args) (or args (list "--socket" socket)))
          (t (list "--socket" socket)))))

;;; Wire codec: NDJSON / JSON-RPC 2.0

(defun romacs-service-core-encode-line (message limit)
  "Serialize MESSAGE as a single UTF-8 NDJSON line bounded by LIMIT bytes.
Return `(ok . LINE)' or `(error . REASON)'."
  (condition-case err
      (let* ((line (concat (json-serialize message) "\n"))
             (bytes (1- (string-bytes line))))
        (if (> bytes limit)
            (cons 'error (format "Service message of %d bytes exceeds limit %d" bytes limit))
          (cons 'ok line)))
    (error (cons 'error (format "Failed to serialize service message: %s"
                                (error-message-string err))))))

(defun romacs-service-core-encode-request (id method params limit)
  "Encode a JSON-RPC 2.0 request with ID, METHOD, and PARAMS under LIMIT."
  (romacs-service-core-encode-line
   (romacs-service-core-object "jsonrpc" "2.0" "id" id "method" method
                               "params" (or params (romacs-service-core-object)))
   limit))

(defun romacs-service-core-encode-notification (method params limit)
  "Encode a JSON-RPC 2.0 notification for METHOD and PARAMS under LIMIT."
  (romacs-service-core-encode-line
   (romacs-service-core-object "jsonrpc" "2.0" "method" method
                               "params" (or params (romacs-service-core-object)))
   limit))

(defun romacs-service-core-parse-line (line)
  "Decode NDJSON LINE into a hash table, or nil when invalid."
  (when (and (stringp line) (not (string-empty-p line)))
    (let ((decoded (ignore-errors
                     (json-parse-string
                      (if (multibyte-string-p line) line (decode-coding-string line 'utf-8))
                      :object-type 'hash-table :array-type 'list
                      :null-object :null :false-object :false))))
      (and (hash-table-p decoded) decoded))))

;;; Handshake

(defun romacs-service-host-hello (info spec)
  "Return hello INFO, with `:ungated' t unless SPEC's `:on-hello' can be called.
Ask when the greeting arrives: a gate may be defined after its service is
registered."
  (if (functionp (romacs-service-spec-on-hello spec))
      info
    (append info '(:ungated t))))

(provide 'romacs-service-host)
;;; romacs-service-host.el ends here
