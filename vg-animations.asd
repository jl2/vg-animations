;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(asdf:defsystem #:vg-animations
  :description "Create vector graphic animations from SVG files."
  :author "Jeremiah LaRocco <jeremiah_larocco@fastmail.com>"
  :license  "ISC"
  :version "0.0.1"
  :serial t

  :depends-on (#:alexandria
               #:gtools
               #:svg)

  :components ((:file "package")
               (:file "main")
               (:file "vg-animations")))
