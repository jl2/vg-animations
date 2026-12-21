;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(asdf:defsystem #:vg-animations
  :description "Create vector graphic animations from SVG files."
  :author "Jeremiah LaRocco <jeremiah_larocco@fastmail.com>"
  :license  "ISC"
  :version "0.0.1"
  :serial t

  :depends-on (#:alexandria
               #:lparallel
               #:gtools
               #:svg)

  :components
  (
   (:file "package")
   (:file "vg-animations")
   (:file "image-context")
   (:file "mandelbrot-context")
   (:file "mandelbrot-poly-context")
   (:file "rotated-polygon-context")
   (:file "polygon-context")
   (:file "main")
   ))
