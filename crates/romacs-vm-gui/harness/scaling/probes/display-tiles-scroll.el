;;; display-tiles-scroll.el --- scaling probe  -*- lexical-binding: t -*-

(require 'scaling-tiles
         (expand-file-name "../tiles.el" (file-name-directory load-file-name)))

(scaling-probe display-tiles-scroll :gui t :n 25000 :k 10 :steps 6 :slope 2
  :setup (scaling--tile-page n)
  :body (with-current-buffer it
          (if (zerop (% i 2)) (scroll-up 3) (scroll-down 3))))
