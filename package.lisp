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

   #:animate-linear-interpolation
   #:render
   #:render-svg

   #:image-context
   #:linear-interpolate

   #:mandelbrot-context

   #:rotated-polygon-context

   #:polygon-context

   #:mandelbrot-poly-context
   ))
