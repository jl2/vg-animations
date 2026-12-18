;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(defpackage :vg-animations

  (:nicknames :vga)

  (:use #:cl
        #:alexandria
        #:3d-vectors
        #:3d-matrices
        )

  (:export
   #:*debug-log-file*
   #:main
   #:poly-example
   #:mandel-svg
   #:polygon-art
   #:mandel-example
   #:polygon-example
   #:gen-mandel-polys
   ))
