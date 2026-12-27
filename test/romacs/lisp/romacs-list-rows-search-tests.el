;;; romacs-list-rows-search-tests.el --- A list's text is searched whole  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'evil)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-list-rows-held-tests))

(defun romacs-list-rows-search-tests--type (keys)
  "Type KEYS in this list, whose keys begin the searches of a plain one."
  (let ((overriding-terminal-local-map
         (define-keymap "<f5>" #'isearch-forward "<f6>" #'isearch-backward "<f7>" #'isearch-forward-regexp "<f8>" #'isearch-backward-regexp)))
    (execute-kbd-macro (kbd keys))))

;; Defect: a search finds nothing in the rows that are not text yet, however it is begun.
(ert-deftest romacs-list-rows-each-search-sees-every-row ()
  (let ((evil-search-wrap t) (isearch-string nil))
    (pcase-dolist (`(,how . ,search)
                   `(("C-s" . ,(lambda () (romacs-list-rows-search-tests--type "<f5> 2 5 0 0 RET")))
                     ("C-r" . ,(lambda () (romacs-list-rows-last) (romacs-list-rows-search-tests--type "<f6> 2 5 0 0 RET")))
                     ("C-M-s" . ,(lambda () (romacs-list-rows-search-tests--type "<f7> 2 5 0 [ 0 ] RET")))
                     ("C-M-r" . ,(lambda () (romacs-list-rows-last) (romacs-list-rows-search-tests--type "<f8> 2 5 0 [ 0 ] RET")))
                     ("evil /" . ,(lambda () (evil-search "title 2500" t)))
                     ("evil ? N" . ,(lambda () (evil-search "title 2500" nil)))
                     ("evil ex /" . ,(lambda () (setq evil-ex-search-pattern (evil-ex-make-search-pattern "title 2500") evil-ex-search-direction 'forward)
                                       (evil-ex-search 1)))))
      (ert-info (how)
        (romacs-list-rows-held-tests--with
          (funcall search)
          (should (= (plist-get (romacs-list-row) :id) 2500)))))
    (romacs-list-rows-held-tests--with
      (should (= (how-many "title 25[0-9][0-9]") 100)))
    (romacs-list-rows-held-tests--with
      (occur "title 25[0-9][0-9]")
      (should (= (with-current-buffer "*Occur*" (how-many "title 25[0-9]" (point-min))) 100))
      (kill-buffer "*Occur*"))))

;; Defect: C-g while the rows come starts the search, or moves something.
(ert-deftest romacs-list-rows-a-search-quit-while-rows-come-does-not-begin ()
  (romacs-list-rows-held-tests--with
    (let ((said nil) (romacs-list-rows--unsaid 0) (at (progn (romacs-list-goto 7) (forward-char 3) (point))) (start (window-start)))
      (cl-letf (((symbol-function 'message) (lambda (&rest args) (when (car args) (push (apply #'format args) said)))))
        (should (romacs-list-rows-held-tests--quits-at 3 #'isearch-forward-regexp)))
      (should (string-match-p "Reading every row.*C-g" (car (last said))))
      (should-not isearch-mode)
      (should (= at (point)))
      (should (= start (window-start)))
      (should (= (plist-get (romacs-list-row) :id) 7))
      (should-not (cdr (romacs-list-rows-held)))
      ;; And begins the next time.
      (romacs-list-rows-search-tests--type "<f7> 2 5 0 0 RET")
      (should (= (plist-get (romacs-list-row) :id) 2500)))))

;; Defect: rows that change while it is said that they come end their coming.
(ert-deftest romacs-list-rows-a-search-sees-rows-changed-as-they-came ()
  (romacs-list-rows-held-tests--with
    (let ((romacs-list-rows--unsaid 0) (told nil))
      (cl-letf (((symbol-function 'sit-for)
                 (lambda (&rest _) (unless told (setq told t) (romacs-rows-changed romacs-list-rows--source '(5))))))
        (romacs-list-rows-search-tests--type "<f7> 2 5 0 0 RET"))
      (should told)
      (should (= (plist-get (romacs-list-row) :id) 2500)))))

;; Defect: a source that lands its pages later is searched before they came.
(ert-deftest romacs-list-rows-a-search-waits-for-pages-that-land ()
  (romacs-list-rows-held-tests--with
    (let* ((plain (romacs-rows-sequence (vconcat (cl-loop for i below 3000 collect (vector i (format "title %04d" i))))))
           (late (romacs-rows-source
                  (lambda (view anchor n land)
                    (let ((page (romacs-rows-ask plain view anchor n #'ignore)))
                      (if (eq anchor 'first) page
                        (run-at-time 0 nil land page)
                        'ticket)))
                  :cancel #'ignore :key (romacs-rows-source-key plain))))
      ;; Also as it is said that they come, which runs timers.
      (dolist (seconds '(100 0))
        (romacs-list-rows-show late)
        (let ((romacs-list-rows--unsaid seconds) (romacs-list-rows--patience seconds))
          (romacs-list-rows-search-tests--type "<f7> 2 5 0 0 RET"))
        (should (= (plist-get (romacs-list-row) :id) 2500))))))

;; Defect: a search of a list at the most rows it holds says a row is not there,
;; and not that there are more.
(ert-deftest romacs-list-rows-a-search-of-a-part-says-so ()
  (pcase-dolist (`(,how . ,search)
                 `(("isearch" . ,(lambda () (let ((said nil))
                                              (isearch-forward nil t)
                                              (isearch-process-search-string "title 2500" "title 2500")
                                              (setq said (isearch-message-suffix))
                                              (isearch-done)
                                              said)))
                   ("how-many" . ,(lambda () (how-many "title 2500" nil nil t)))
                   ("occur" . ,(lambda () (occur "title 2500")))
                   ("evil /" . ,(lambda () (condition-case err (evil-search "title 2500" t) (error (error-message-string err)))))
                   ("evil / there" . ,(lambda () (evil-search "title 0500" t)))
                   ("evil ex n" . ,(lambda ()
                                     (setq evil-ex-search-pattern (evil-ex-make-search-pattern "title 2500") evil-ex-search-direction 'forward)
                                     (condition-case err (evil-ex-search 1) (error (error-message-string err)))))
                   ("evil ex /" . ,(lambda ()
                                     (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "title 2500")))
                                       (condition-case err (evil-ex-start-search 'forward 1) (error (error-message-string err))))))))
    (dolist (limit '(1000 1000000))
      (ert-info ((format "%s %d" how limit))
        (romacs-list-rows-held-tests--with
          (setq-local romacs-list-rows-limit limit)
          (let ((says nil))
            (cl-letf (((symbol-function 'message) (lambda (&rest args) (when (car args) (push (apply #'format args) says)))))
              (let ((said (funcall search))) (when (stringp said) (push said says))))
            (should (eq (= limit 1000)
                        (and (seq-some (lambda (text) (string-match-p "Searched the 1000 rows shown: there may be more" text)) says) t)))))))))

(ert-deftest romacs-list-rows-multi-occur-reports-each-limit-once ()
  "Two lists with the same cap duplicate the warning, a different cap must still show."
  (let ((buffers nil) (said nil))
    (unwind-protect
        (progn
          (dolist (limit '(10 10 20))
            (with-current-buffer (car (push (generate-new-buffer " *capped*") buffers))
              (romacs-list-rows-mode)
              (setq-local romacs-list-rows-limit limit romacs-list-rows-columns '(("Text" 1 fill)))
              (romacs-list-rows-show (romacs-rows-sequence (vconcat (cl-loop for i below 30 collect (vector i "title")))))))
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args) (when fmt (setq said (apply #'format fmt args))))))
            (multi-occur buffers "absent"))
          (dolist (notice '("10 rows" "20 rows"))
            (should (= (length (split-string said notice)) 2))))
      (mapc #'kill-buffer buffers))))

(provide 'romacs-list-rows-search-tests)
;;; romacs-list-rows-search-tests.el ends here
