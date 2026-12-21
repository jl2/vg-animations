;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(defparameter *default-output-directory* (asdf:system-relative-pathname :vg-animations "images/")
  "The default output directory.")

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

(defun animate (&key
                  (first-context (make-instance 'mandelbrot-context))
                  (second-context (make-instance 'mandelbrot-context))
                  (filename-format-string (format nil "~a~~5,'0d"
                                                  (slot-value first-context 'title)))
                  (seconds 30)
                  (fps 60)
                  (output-directory *default-output-directory*))
  (ensure-directories-exist output-directory)
  ;; TODO: Why does running this in futures make the stroke color wrong???
  ;; (loop
  ;;   :for future
  ;;     :in
  (loop
    :with frame-count = (* seconds fps)
    :for frame-number :below frame-count
    :for file-name = (format nil filename-format-string frame-number)
    :for t-val = (/ frame-number (- frame-count 1) 1.0)
    :for frame-context = (linear-interpolate first-context second-context t-val)
    :for pathname = (make-pathname :defaults output-directory
                                   :name file-name
                                   :type "svg")
    :do
       (format t "Rendering frame ~a of ~a with t-val ~a to ~a~%~a~%"
               frame-number
               frame-count
               t-val
               pathname
               frame-context)
       (render-svg pathname frame-context)
       ;;:collecting (lparallel:future (render-svg pathname frame-context))
    )
    ;;:do (lparallel:force future)
    )
;;)
