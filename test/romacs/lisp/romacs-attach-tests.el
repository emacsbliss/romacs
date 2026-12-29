;;; romacs-attach-tests.el --- Attachment preparation, editing and preview -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'cl-lib)
(require 'romacs-attach)

(ert-deftest romacs-attach-prepare-settles-a-failed-spawn ()
  (let* ((romacs-attach-jobs 2)
         (plan '(((:path "/tmp/first") :kind text) ((:path "/tmp/second") :kind text)))
         (spawn (symbol-function 'make-process))
         (outputs nil) (first nil) (results nil) (handle nil))
    (unwind-protect
        (cl-letf (((symbol-function 'romacs-attach--program) (lambda () "sh"))
                  ((symbol-function 'romacs-attach--arguments) (lambda (&rest _) '("-c" "exec sleep 60")))
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (push (plist-get args :buffer) outputs)
                     (if first (error "Cannot start second helper")
                       (setq first (apply spawn args))))))
          (setq handle (romacs-attach-prepare plan temporary-file-directory
                                              (lambda (result) (push result results))))
          (accept-process-output nil 0.01)
          (should (equal results '((:error "Cannot start second helper"))))
          (should (plist-get handle :done))
          (should (zerop (plist-get handle :running)))
          (should-not (process-live-p first))
          (should-not (seq-some #'buffer-live-p outputs)))
      (when (process-live-p first) (delete-process first))
      (mapc (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer))) outputs))))

(defmacro romacs-attach-tests--editing (&rest body)
  "BODY in a tray of two chips in edit mode, its transient map private."
  (declare (indent 0))
  `(let ((overriding-terminal-local-map nil) (romacs-attach--edit-exit nil)
         (pre-command-hook pre-command-hook))
     (with-temp-buffer
       (setq-local romacs-attach--tray (list :redisplay #'ignore)
                   romacs-attach-items (list (list :id "a") (list :id "b")))
       (romacs-attach-edit)
       (unwind-protect (progn ,@body)
         (when romacs-attach--edit-exit (funcall romacs-attach--edit-exit))))))

(ert-deftest romacs-attach-caption-reads-with-edit-keys-set-aside ()
  ;; The prompt's keys are the minibuffer's; edit mode's are back after.
  (romacs-attach-tests--editing
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _)
                 (should-not (memq romacs-attach-edit-map overriding-terminal-local-map))
                 "the log")))
      (should (equal (romacs-attach--read-caption) "the log")))
    (should (memq romacs-attach-edit-map overriding-terminal-local-map))))

(ert-deftest romacs-attach-caption-leaves-an-ended-edit-mode-ended ()
  ;; A command outside the prompt ends edit mode while it reads: its map
  ;; stays gone, not back to take every key.
  (romacs-attach-tests--editing
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) (funcall romacs-attach--edit-exit) "late")))
      (romacs-attach--read-caption))
    (should-not romacs-attach--edit-exit)
    (should-not (memq romacs-attach-edit-map overriding-terminal-local-map))))

(ert-deftest romacs-attach-view-reads-each-file-once-and-keeps-its-siblings ()
  (with-temp-buffer
    (let ((romacs-attach--view-buffer (buffer-name))
          (romacs-attach--view (list :thing "a" :siblings '("a" "b" "c") :zoom 1.0))
          reads)
      (cl-letf (((symbol-function 'romacs-attach-item)
                 (lambda (path)
                   (push path reads)
                   (list :name path :path path :mime "application/pdf" :bytes 12)))
                ((symbol-function 'romacs-layer-text-size) (lambda (&rest _) '(12 . 3)))
                ((symbol-function 'romacs-popup-show) #'ignore))
        (romacs-attach-view-next 1)
        (should (string-prefix-p "b  12 B" (buffer-string)))
        (romacs-attach-view-next 1)
        (should (string-prefix-p "c  12 B" (buffer-string)))
        (should (equal reads '("c" "b")))))))

(ert-deftest romacs-attach-view-video-starts-on-demand-and-releases-on-switch ()
  (require 'romacs-media)
  (require 'romacs-media-client)
  (with-temp-buffer
    (let ((romacs-attach--view-buffer (buffer-name))
          (movie '(:name "film.mp4" :path "/film.mp4" :mime "video/mp4" :bytes 42))
          (events nil))
      (cl-letf (((symbol-function 'romacs-media-client-open)
                 (lambda (file ready status _error)
                   (push file events) (funcall ready 17) (funcall status '((width . 1280)))))
                ((symbol-function 'romacs-media-client-close) (lambda () (push 'closed events)))
                ((symbol-function 'romacs-media-client-command)
                 (lambda (&rest args) (should (equal args '("cycle" "pause"))) (push 'paused events))))
        (romacs-attach-render movie 640 360)
        (should-not events)
        (romacs-attach-view-play)
        (should (equal (overlay-get romacs-media-preview--content 'display)
                       '(surface :id 17 :fit contain :width 640 :height 360)))
        (should (romacs-media-preview-resize "/film.mp4" 320 180))
        (should (equal (overlay-get romacs-media-preview--content 'display)
                       '(surface :id 17 :fit contain :width 320 :height 180)))
        (romacs-attach-view-play)
        (romacs-attach-render '(:name "a.pdf" :path "/a.pdf" :mime "application/pdf" :bytes 12) 640 360)
        (should (equal events '(closed paused "/film.mp4")))
        (should-not romacs-media-preview--content)))))

(ert-deftest romacs-attach-view-only-relevant-keys ()
  (let ((map romacs-attach-view-map)
        (romacs-attach--view (list :image nil :playable nil)))
    (should-not (keymap-lookup map "+"))
    (should-not (string-search "zoom" (romacs-attach--view-keys nil nil)))
    (should-not (string-search "play/pause" (romacs-attach--view-keys nil nil)))
    (setq romacs-attach--view '(:image t))
    (should-not (keymap-lookup map "SPC"))
    (should (eq (keymap-lookup map "+") 'romacs-attach-view-zoom-in))
    (setq romacs-attach--view '(:playable t))
    (should (eq (keymap-lookup map "SPC") 'romacs-attach-view-play))
    (should-not (keymap-lookup map "+"))))

(ert-deftest romacs-attach-a-row-holds-its-width-and-the-selected-chip ()
  ;; However many files and however long their names: a row that ran over
  ;; would lose its end, and a selection outside it could not be seen.
  (with-temp-buffer
    (setq-local romacs-attach--tray (list :redisplay #'ignore)
                romacs-attach-items
                (mapcar (lambda (i) (list :id (number-to-string i) :bytes 9 :path "/none.png"
                                          :mime (if (cl-oddp i) "image/png" "video/mp4")
                                          :pixels (and (cl-oddp i) '(64 . 48))
                                          :name (make-string 40 ?n)))
                        (number-sequence 1 9)))
    (plist-put romacs-attach--tray :plan (mapcar #'list romacs-attach-items))
    (dolist (columns '(60 90 200))
      (dolist (selected '(nil "1" "5" "9"))
        (setq romacs-attach--selected selected)
        (let ((row (romacs-attach-tray-row columns 40)))
          (should (<= (string-width row) columns))
          (should-not (string-search "\n" row))
          (should (seq-some (lambda (i) (equal (get-text-property i 'romacs-attach-id row) (or selected "9")))
                            (number-sequence 0 (1- (length row)))))
          ;; An image's chip has no name: the row's end says the lit one's, and
          ;; with none lit names none, which would be a guess.
          (should (if selected (string-search "nn" row (string-search selected row))
                    (string-suffix-p "9\u00a0files" row))))))))

;; The longest line wrapped for want of its wrap mark's cell and pushed the
;; keys, the last row, out of the viewer; a file without a final newline had
;; them on its last line; and one taller than the viewer had them below it.
(ert-deftest romacs-attach-viewer-shows-its-keys-under-its-text ()
  (dolist (text (list (concat "Notes\n" (make-string 50 ?x) "\nEnd") (concat "Notes\n" (make-string 50 ?x) "\nEnd\n")
                      (string-join (make-list 400 "A line of a long file") "\n") (make-string 9000 ?x)))
    (let ((file (make-temp-file "viewer" nil ".txt" text))
          ;; A batch frame has a pixel a cell: a border of one.
          (romacs-layer-glass nil) (romacs-attach--view nil))
      (unwind-protect
          (cl-letf (((symbol-function 'make-frame) #'romacs--create-frame)
                    ;; Batch finds no text at a pixel; its rows are one high.
                    ((symbol-function 'posn-at-x-y)
                     (lambda (_x y window)
                       (goto-char (point-min))
                       (vertical-motion y)
                       (list window (point)))))
            (setq romacs-attach--view (list :thing file :siblings (list file) :context nil :zoom 1.0))
            (romacs-attach--view-show)
            (let* ((window (get-buffer-window romacs-attach--view-buffer t))
                   (size (cons (window-body-width window) (window-body-height window))))
              (with-selected-window window
                ;; Batch draws no mark and says of no row that it is in view:
                ;; the last row painted, the keys' own, is the window's last.
                (should (= (count-screen-lines (point-min) (point-max) nil window) (cdr size)))
                (goto-char (point-max))
                (should (string-prefix-p "n/p next" (buffer-substring (pos-bol) (point))))
                (forward-line -1)
                (if (> (length text) 100)
                    (should (equal (buffer-substring-no-properties (point) (pos-eol)) "…"))
                  ;; The line's 50 cells and the mark's.
                  (should (equal size '(51 . 5)))))))
        (when (get-buffer romacs-attach--view-buffer) (kill-buffer romacs-attach--view-buffer))
        (delete-file file)))))

;;; romacs-attach-tests.el ends here
