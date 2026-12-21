;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(defun main (args)
  (declare (ignorable args))
  (with-output-to-file (outf (or (cadr args)
                                 "mandel-poly.svg"))
    (vga::render-svg outf
                     (make-instance 'vga:mandelbrot-poly-context)))
  0)
