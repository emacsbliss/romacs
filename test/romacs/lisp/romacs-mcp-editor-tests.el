;;; romacs-mcp-editor-tests.el --- Buffer discovery pages -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'romacs-mcp-editor)

(ert-deftest romacs-mcp-editor-overflow-resumes-before-a-later-error ()
  "Consume hidden slots, retry the rejected buffer and expose a later error."
  (let* ((first (generate-new-buffer "page-λ"))
         (hidden (generate-new-buffer " hidden"))
         (next (generate-new-buffer (make-string 130 ?🙂)))
         (broken (generate-new-buffer "page-broken"))
         (buffers (list first hidden next broken))
         (read-entry (symbol-function 'romacs-mcp--editor-entry))
         (romacs-mcp-editor-output-limit 999))
    (unwind-protect
        (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) buffers))
                  ((symbol-function 'romacs-mcp--editor-entry)
                   (lambda (buffer)
                     (if (eq buffer broken) (user-error "Read failed")
                       (funcall read-entry buffer)))))
          (let* ((args (romacs-mcp--object "offset" 0 "limit" 3))
                 (page (romacs-mcp--buffer-list args)))
            (should (equal (mapcar (lambda (row) (gethash "name" row)) (gethash "buffers" page))
                           (list (buffer-name first))))
            (should (= (gethash "scanned" page) 2))
            (puthash "offset" (gethash "nextOffset" page) args)
            (should (= (gethash "offset" args) 2))
            (should-error (romacs-mcp--buffer-list args) :type 'user-error)
            (puthash "limit" 1 args)
            (let ((rows (gethash "buffers" (romacs-mcp--buffer-list args))))
              (should (equal (gethash "name" (aref rows 0)) (buffer-name next))))))
      (mapc #'kill-buffer buffers))))

(ert-deftest romacs-mcp-editor-overflow-before-long-escaped-names ()
  "Return the fitting short names and resume at the first expensive row."
  (let* ((buffers (cl-loop for i below 32 collect
                           (generate-new-buffer
                            (concat (format "page-%02d" i)
                                    (when (>= i 20) (make-string 240 1))))))
         (args (romacs-mcp--object "offset" 0 "limit" 32))
         (romacs-mcp-editor-output-limit 4400))
    (unwind-protect
        (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) buffers)))
          (let ((page (romacs-mcp--buffer-list args)))
            (should (<= (romacs-mcp--editor-result-bytes page) romacs-mcp-editor-output-limit))
            (should (= (length (gethash "buffers" page)) 20))
            (puthash "offset" (gethash "nextOffset" page) args))
          (let ((rows (gethash "buffers" (romacs-mcp--buffer-list args))))
            (should (equal (gethash "name" (aref rows 0)) (buffer-name (nth 20 buffers)))))
          (let ((romacs-mcp-editor-output-limit 1024))
            (should-error (romacs-mcp--buffer-list args) :type 'user-error)))
      (mapc #'kill-buffer buffers))))

(ert-deftest romacs-mcp-editor-eof-can-exceed-reserved-budget ()
  "The last row fits with a numeric next offset but not at EOF."
  (with-temp-buffer
    (rename-buffer "page-eof" t)
    (let ((args (romacs-mcp--object "offset" 0 "limit" 1))
          (buffers (list (current-buffer) (other-buffer)))
          (romacs-mcp-editor-output-limit 999))
      (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) buffers)))
        (setq romacs-mcp-editor-output-limit
              (romacs-mcp--editor-result-bytes (romacs-mcp--buffer-list args)))
        (setq buffers (list (current-buffer)))
        (should-error (romacs-mcp--buffer-list args) :type 'user-error)))))

(provide 'romacs-mcp-editor-tests)
;;; romacs-mcp-editor-tests.el ends here
