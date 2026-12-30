;;; terminal-image-churn.el --- scaling probe  -*- lexical-binding: t -*-

;; A terminal with all the image cells it may have: N one-cell placements,
;; one to a line, then a large image. Each step places two more on a new
;; line, which ends the two oldest, and deletes one of its own. The helper
;; then sends every line after the oldest change again. This holds what the
;; session does with them. What the helper does is held by
;; `many_placements_do_not_slow_the_next_one' in terminal/image_costs.rs.
(defvar scaling--churned 0)
(scaling-probe terminal-image-churn :gui t :n 512 :k 8 :steps 8 :budget 0.20
  :setup (progn
           (require 'romacs-term)
           (setq romacs-keeper-enabled nil)
           (romacs-term "/bin/sh")
           (romacs--term-send
            romacs-term-session
            (format
             (concat "stty -echo; printf '\\033_Ga=t,f=32,s=1,v=1,i=1,q=2;AP8A/w==\\033\\\\'; "
                     "place() { printf '\\033_Ga=p,i=1,p=%%d,c=1,r=1,C=1,q=2;\\033\\\\' \"$1\"; }; "
                     "j=1; while [ $j -le %d ]; do place $j; echo; j=$((j+1)); done; "
                     "printf '\\033_Ga=T,f=32,s=1,v=1,c=64,r=%d,q=2;AP8A/w==\\033\\\\\\nstep 0'; "
                     "s=0; while read -r go; do s=$((s+1)); printf '\\nstep %%d ' $s; "
                     "place $((j+2*s)); printf '\\033[C'; place $((j+2*s+1)); "
                     "printf '\\033_Ga=d,d=i,i=1,p=%%d,q=2\\033\\\\' $((j+2*s)); done\n")
             n (/ (- 65536 n) 64)))
           (setq scaling--churned 0)
           (current-buffer))
  :setup-ready (with-current-buffer "*romacs-term*"
                 (save-excursion
                   (goto-char (point-max))
                   (re-search-backward "^step 0" (max (point-min) (- (point) 256)) t)))
  :body (progn
          (setq scaling--churned (1+ i))
          (romacs--term-send (buffer-local-value 'romacs-term-session it) "\n"))
  :ready (with-current-buffer "*romacs-term*"
           (save-excursion
             (goto-char (point-max))
             (re-search-backward (format "^step %d" scaling--churned) (max (point-min) (- (point) 256)) t))))
