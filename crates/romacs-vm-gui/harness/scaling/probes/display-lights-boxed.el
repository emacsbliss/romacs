;;; display-lights-boxed.el --- scaling probe  -*- lexical-binding: t -*-

;; Typing beside N lights in sight, each on a chip in its line's card and
;; every other one on a part of the chip: each finds its box without a look
;; at the others.  Held by its slope, instructions per light a step
;; (60300 measured, 79100 with a look at every chip).
(scaling-probe display-lights-boxed :gui t :n 125 :k 8 :steps 20 :slope 66000 :work-only t
  :setup (let ((buffer (switch-to-buffer (get-buffer-create "scaling-lights-boxed"))))
           (cl-letf (((symbol-function 'romacs-animate-motion-p) #'always))
             (dotimes (i n)
               (let ((beg (point)) (card `(romacs-block :id ,(/ i 32) :face mode-line)))
                 (insert (propertize "ab" 'romacs-block (list card `(romacs-block :id (chip ,i) :face region :extent inline :radius 3)))
                         (propertize (if (= (% i 32) 31) "\n" " ") 'romacs-block card))
                 (romacs-ui-glow beg (+ beg 1 (% i 2)) 'romacs-flash :ms 60000))))
           (insert "\n")
           buffer)
  :body (with-current-buffer it (insert "x")))
