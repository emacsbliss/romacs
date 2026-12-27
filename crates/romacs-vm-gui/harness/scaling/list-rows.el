;;; list-rows.el --- shared setups of a list of a source's rows  -*- lexical-binding: t -*-

(defun scaling--list-of-rows (n)
  "A list buffer, and a source of N rows, nothing shown."
  (require 'romacs-list-rows)
  (let ((rows (make-vector n nil)) (buffer (generate-new-buffer " *scaling-rows*")))
    (dotimes (i n) (aset rows i (vector i (format "title %06d" i) "kind")))
    (with-current-buffer buffer
      (romacs-list-rows-mode)
      (setq-local romacs-list-rows-columns '(("Id" 0 8 :align right) ("Title" 1 fill :face bold) ("Kind" 2 8))))
    (cons buffer (romacs-rows-sequence rows))))

(defun scaling--list-of-rows-grown (n)
  "A list buffer and its source of N rows, every one shown."
  (let ((list (scaling--list-of-rows n)))
    (with-current-buffer (car list)
      (romacs-list-rows-show (cdr list))
      (romacs-list-rows-grow))
    list))

(defun scaling--list-of-made-rows (n)
  "A list buffer in the selected window, and a source of N rows made as asked for."
  (let ((list (scaling--list-of-rows 0)))
    (set-window-buffer (selected-window) (car list))
    (cons (car list)
          (romacs-rows-sequence (vconcat (number-sequence 0 (1- n)))
                                :make (lambda (ids) (mapcar (lambda (id) (vector id (format "title %06d" id) "kind")) ids))))))

(provide 'scaling-list-rows)
