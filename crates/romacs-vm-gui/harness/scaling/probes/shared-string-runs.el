;;; shared-string-runs.el --- scaling probe  -*- lexical-binding: t -*-

;; The very same separator each time.  Its property runs can share storage,
;; but appending and seeking through them must still cost O(n log n).
(scaling-probe shared-string-runs :n 1000
  :setup (concat (propertize "left " 'face 'bold)
                 (propertize "right\n" 'face 'italic))
  :body (with-temp-buffer
          (dotimes (_ n) (insert it))
          (goto-char (point-min))
          (while (not (eobp))
            (goto-char (next-property-change (point) nil (point-max))))))
