;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(defun main (args)
  (declare (ignorable args))
  (vga:animate-linear-interpolation :movie-name (cadr args))
  0
  ;; (with-output-to-file (outf (cadr args))
  ;;   (vga::render-svg outf
  ;;                    (make-instance 'vga:mandelbrot-poly-context))
  ;;   0)
  )
