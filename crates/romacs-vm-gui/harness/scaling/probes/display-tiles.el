;;; display-tiles.el --- scaling probe  -*- lexical-binding: t -*-

(require 'scaling-tiles
         (expand-file-name "../tiles.el" (file-name-directory load-file-name)))

(scaling-probe display-tiles :gui t :n 25000 :k 10 :steps 6 :slope 2
  :setup (scaling--tile-page n)
  :body (with-current-buffer it
          (scaling--tile-move #'next-line i)))
