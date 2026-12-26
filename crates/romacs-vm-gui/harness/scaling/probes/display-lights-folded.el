;;; display-lights-folded.el --- scaling probe  -*- lexical-binding: t -*-

;; Typing below N lights on one line in a fold, text above it, which reads
;; none of them.  The line is longer than what is read with its neighbours
;; (`seen').  Held by its slope, instructions per light a step: 5300 measured,
;; of which 4980 are any overlay's there, with no property at all.
(scaling-probe display-lights-folded :gui t :n 200 :k 8 :steps 20 :slope 6500 :work-only t
  :setup (let ((buffer (switch-to-buffer (get-buffer-create "scaling-lights-folded"))))
           (cl-letf (((symbol-function 'romacs-animate-motion-p) #'always))
             (insert "above\n" (make-string 2000 ?h) "\n")
             (dotimes (_ n) (romacs-ui-glow 7 (1- (point)) 'romacs-flash :ms 60000)))
           (setq buffer-invisibility-spec '(folded))
           (overlay-put (make-overlay 7 (point)) 'invisible 'folded)
           (insert "below\n")
           (set-window-start nil (point-min))
           buffer)
  :body (with-current-buffer it (insert "x")))
