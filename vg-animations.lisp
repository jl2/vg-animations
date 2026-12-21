;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(defparameter *debug-log-file* (asdf:system-relative-pathname :vg-animations "parameters.log")
  "A file to log animation parameters to, for debugging and recreating images later.")

(defmacro show-slots (stream obj &rest slots)
  (let (
        (s-symb (gensym))
        (o-symb (gensym)))
    `(let ((,s-symb ,stream)
           (,o-symb ,obj))
       (format ,s-symb
               "~{~a~^ ~} "
               (mapcar
                (lambda (,s-symb)
                  (format nil ":~a ~a"
                          (string-downcase (symbol-name ,s-symb))
                          (slot-value ,o-symb ,s-symb)))
                '(,@slots))))))

(defun log-and-comment (svg-stream fmt &rest parameters)
  "Log a message to *debug-stream* and write a comment into svg-stream."
  (let ((msg (apply
              #'format
              nil
              fmt
              parameters)))
    (svg:comment svg-stream msg)
    (when *debug-log-file*
      (with-output-to-file (outf *debug-log-file* :if-exists :append :if-does-not-exist :create)
        (print msg outf)))))

