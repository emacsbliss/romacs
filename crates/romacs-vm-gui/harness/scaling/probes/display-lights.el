;;; display-lights.el --- scaling probe  -*- lexical-binding: t -*-

;; Typing beside N lights in sight (`romacs-ui-glow'), several on a line:
;; what a key pays for each.  Held by its slope, instructions per light a
;; step (30800 measured).
(scaling-probe display-lights :gui t :n 25 :k 8 :steps 20 :slope 36000 :work-only t
  :setup (let ((buffer (switch-to-buffer (get-buffer-create "scaling-lights"))))
           (cl-letf (((symbol-function 'romacs-animate-motion-p) #'always))
             (dotimes (i n)
               (let ((beg (point)))
                 (insert "lit")
                 (romacs-ui-glow beg (point) 'romacs-flash :ms 60000)
                 (insert (if (= (% i 8) 7) "\n" " beside ")))))
           (insert "\n")
           buffer)
  :body (with-current-buffer it (insert "x")))
