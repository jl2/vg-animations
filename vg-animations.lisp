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

(defvar *current-movie-sequence* 51)


(defun animate-linear-interpolation (&key
                                       (movie-sequence-number (incf *current-movie-sequence*))
                                       (context-count 10)
                                       (context-type 'mandelbrot-poly-context)
                                       (contexts (loop :for i :below context-count
                                                        :collecting (make-instance context-type))
                                                 ;; (sort
                                                  ;; (loop :for i :below context-count
                                                  ;;       :collecting (make-instance context-type))
                                                  ;; #'<
                                                  ;; :key (lambda (val) (abs (mc-exp val))))
                                                 )
                                       ;; (first-context (make-instance 'mandelbrot-poly-context))
                                       ;; (second-context (make-instance 'mandelbrot-poly-context))
                                       (movie-name (slot-value (car contexts) 'title))
                                       (filename-format-string (format nil "~a~~8,'0d"
                                                                       (slot-value (car contexts) 'title)))
                                       (mp3-file-name)
                                       (bit-rate (* 64 1024 1024))
                                       (seconds-per-context 8)
                                       (fps 60)
                                       (output-directory *default-output-directory*)
                                       (open-with "mpv")
                                       (output-pathname (make-pathname :defaults output-directory
                                                                       :name (format nil "~a-~d" movie-name movie-sequence-number)
                                                                       :type "mp4")))
  (ensure-directories-exist output-directory)
  (format t
          "Expected frame count: ~a~%"
          (* (length contexts) fps seconds-per-context))
  (loop
    :with overall-frame-number = 0
    :for (first-context sec-context) :on contexts :by #'cdr
    :for second-context = (if (null sec-context)
                              (car contexts)
                              sec-context)
    :for this-seconds = (- seconds-per-context (random (/ seconds-per-context 3.0)))
    :do
       (format t "Rendering ~a frames for ~a to ~a~%~%"
               (floor  (* fps this-seconds))
               first-context
               second-context)
       (loop
         :with frame-count = (floor (* fps seconds-per-context))
         :for frame-number :below frame-count
         :for file-name = (format nil filename-format-string overall-frame-number)
         :for t-val = (/ frame-number (- frame-count 1) 1.0)
         :for frame-context = (linear-interpolate first-context second-context t-val)
         :for pathname = (make-pathname :defaults output-directory
                                        :name file-name
                                        :type "svg")
         :do
            (incf overall-frame-number)

            (render-svg pathname frame-context)
            ;;:collecting (lparallel:future (render-svg pathname frame-context))
         ))
  (gt:make-movie output-directory
                 :image-file-base (slot-value (car contexts) 'title)
                 :image-file-digits 8
                 :image-file-type "svg"
                 :mp3-file-name mp3-file-name
                 :output-file-name output-pathname
                 :delete-images t
                 :image-fps fps
                 :final-fps fps
                 :bit-rate bit-rate
                 :open-with open-with)
  
  
  
  ;; (loop
  ;;   :with movie-process = (gt:stream-movie output-pathname
  ;;                                          :mp3-file-name mp3-file-name
  ;;                                          :bit-rate bit-rate
  ;;                                          :image-fps fps
  ;;                                          :final-fps fps)
  ;;   :with stream = (uiop:process-info-input movie-process)
  ;;   :with frame-count = (* seconds fps)
  ;;   :for frame-number :below frame-count
  ;;   :for t-val = (/ frame-number (- frame-count 1) 1.0)
  ;;   :for frame-context = (linear-interpolate first-context second-context t-val)
  ;;   :do
  ;;      ;;(swank:inspect-in-emacs movie-process :wait t)
  ;;      (format t "Rendering frame ~a of ~a with t-val ~a~%~a~%"
  ;;              frame-number
  ;;              frame-count
  ;;              t-val
  ;;              frame-context)
  ;;      (with-output-to-file (outf ))
  ;;      (render-svg stream frame-context)
  ;;      (force-output stream)
  ;;   :finally (close stream)
  ;;   :finally (gt:maybe-open output-pathname :with open-with))
  )
