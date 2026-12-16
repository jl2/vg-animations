;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(defparameter *debug-log-file* (asdf:system-relative-pathname :vg-animations "parameters.log")
  "A file to log animation parameters to, for debugging and recreating images later.")

(defmacro show-slots (stream type-name obj &rest slots)
  (let ((symb (gensym))
        (s-symb (gensym))
        (tn-symb (gensym))
        (o-symb (gensym)))
    `(let ((,s-symb ,stream)
           (,tn-symb ,type-name)
           (,o-symb ,obj))
       (format ,s-symb
               "(make-instance '~a ~{~a~^ ~})"
               ,tn-symb
               (mapcar (lambda (,symb)
                         (format nil ":~a ~a"
                                 (string-downcase (symbol-name ,symb))
                                 (slot-value ,o-symb ,symb)))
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

(defgeneric render-svg (path-or-stream image-context)
  (:documentation "Render image-context to an SVG file (a pathname or a stream)"))

(defgeneric render (stream image-context)
  (:documentation  "Render image-context to an SVG stream."))

(defclass image-context ()
  ((width :initarg :width :initform 1200)
   (height :initarg :height :initform 1200)
   (title :initarg :title :initform "image")
   (stroke-width :initarg :stroke-width :initform 0.0015)
   (view-min :initarg :view-min :initform nil)
   (view-width :initarg :view-width :initform nil))
  (:documentation "Image context info shared by most SVG images."))




(defmethod render-svg ((out pathname) image-context)
  (with-output-to-file (outf out :if-exists :supersede)
    (render-svg outf image-context)))


(defmethod render-svg (stream (image-context image-context))
  (with-slots (width height stroke-width title view-min view-width) image-context
    (when (and view-min view-width)
      (svg:with-svg (stream width height
                     :default-stroke-width stroke-width
                     :view-min view-min
                     :view-width view-width
                     :title title)
        (log-and-comment stream
                         "~a~%"
                         image-context)
        (render stream image-context))
      (svg:with-svg (stream width height :default-stroke-width stroke-width)
        (log-and-comment stream
                         "~a~%"
                         image-context)
        (render stream image-context)))))

(defclass rotated-polygon-context (image-context)
  ((count :initarg :count :initform (+ 180 (random 180)))
   (center :initarg :center :initform (vec2 0 0))
   (sides :initarg :sides :initform (+ 3 (random 7)))
   (spins :initarg :spins :initform (1+ (random 5.0)))
   (offset :initarg :offset :initform (random (/ pi 2)))
   (step :initarg :step :initform (1+ (random 5))))
  (:documentation "SVG image made of rotated polygons"))

(defmethod print-object ((obj rotated-polygon-context) stream)
  (show-slots stream 'rotated-polygon-context obj count center sides spins offset step))


(defmethod render (stream (image-context rotated-polygon-context))
  (with-slots (count center sides spins offset step) image-context
    (loop :for i :below count :by step :do
      (svg:regular-polygon
       stream
       center
       sides
       (- 1.0 (/ i count))
       :angle-offset (+ offset (* i (/ pi (/ count spins))))
       :stroke-color (vec4 0 0.8 0 1)
       :fill-color (vec4 (random 1.0) (+ 0.2 (random 0.5)) (random 1.0) 0.25)))))

(declaim (inline mandel-iterate
                 complex-to-vector
                 random-complex))

(defun complex-to-vector (num)
  (vec2 (realpart num) (imagpart num)))

(defun random-complex (&optional (width 5.0) (height 5.0))
  (complex (- (/ width 2.0) (random width))
           (- (/ height 2.0) (random height))))


(defun mandel-iterate (z &optional (c 0.0) (exp 2.0))
  (+ c (expt z exp)))

(defclass mandelbrot-context (image-context)
  ((c :initarg :c :initform (random-complex 3.8 3.80))
   (exp :initarg :exp :initform (+ 1.0  (random pi)))
   (x-min :initarg :x-min :initform -1.25)
   (x-max :initarg :x-max :initform 1.25)
   (x-count :initarg :x-count :initform 8)
   (y-min :initarg :y-min :initform -1.25)
   (y-max :initarg :y-max :initform 1.25)
   (y-count :initarg :y-count :initform 256)
   (color-map
    :initarg :color-map
    :initform (list (vec4 (random 0.2) #1=(random 0.4) (random 1.0) #2=(random 0.3))
                    (vec4 (random 0.3) #1# (random 0.9) #2#)
                    (vec4 (random 0.4) #1# (random 0.8) #2#)
                    (vec4 (random 0.5) #1# (random 0.7) #2#)
                    (vec4 (random 0.6) #1# (random 0.6) #2#)
                    (vec4 (random 0.7) #1# (random 0.5) #2#)
                    (vec4 (random 0.8) #1# (random 0.4) #2#)
                    (vec4 (random 0.9) #1# (random 0.3) #2#)
                    (vec4 (random 1.0) #1# (random 0.2) #2#))))
  (:documentation "SVG images based on Mandelbrot set."))

(defmethod render (stream (image-context mandelbrot-context))
  (with-slots (c exp x-min x-max x-count y-min y-max y-count color-map) image-context
    (loop
      :with dx = (/ (- x-max x-min)
                    x-count)
      :for i :below x-count
      :for curx = (+ x-min (* dx i))
      :do
         (loop
           :with dy = (/ (- y-max y-min)
                         y-count)
           :for j :below y-count
           :for cury = (+ y-min (* dy j))
           :for pt = (complex curx cury)

           :do
              (loop
                :for mpt = pt :then goes-to
                :for i :below 9
                :while (< (abs mpt) 4.0)
                :for goes-to = (mandel-iterate mpt c exp)
                  :then (mandel-iterate goes-to c exp)

                :for color :in color-map
                :do
                   (svg:line stream
                             (complex-to-vector mpt)
                             (complex-to-vector goes-to)
                             :stroke-width 0.002
                             :stroke-color color)

                )
           ))
    (svg:circle stream
                (complex-to-vector c)
                (/ 2.5 120)
                :fill-color (vec4 1.0 0.0 0.0 0.5))))

(defclass polygon-context (image-context)
  ((c :initarg :c :initform (random-complex 3.8 3.80))
   (count :initarg :count :initform (+ 180 (random 180)))
   (sides :initarg :sides :initform (+ 3 (random 4)))
   (center :initarg :center :initform (vec2 0 0.0))
   (spins :initarg :spins :initform (1+ (random 2.0)))
   (offset :initarg :offset :initform (random (* pi 7)))
   (step :initarg :step :initform (1+ (random 5))))
  (:documentation "SVG images made of polygons"))

(defmethod render (stream (image-context polygon-context))
  (with-slots (count center sides spins offset step) image-context
    (loop
      :with dt = (/ (* 2 pi) count)
      :for i :below count :by step
      :for tval = (* dt i)
      :do
         (svg:regular-polygon stream
                              (v+ (vec2 (* 0.85 (cos (* 2.0 (+ offset tval))))
                                        (* 0.85 (sin (* offset (+ offset tval)))))
                                  center)
                              sides
                              (* 0.1 (+ 0.1  (* 1.2 (abs (sin (* 9.5 tval))))))
                              :angle-offset (+ offset
                                               (* i
                                                  (/ pi
                                                     (/ count
                                                        spins))))
                              :stroke-color (vec4 0 0.8 0 1)
                              :fill-color (vec4 (random 1.0)
                                                (+ 0.2 (random 0.5))
                                                (random 1.0)
                                                0.25)))))

(defclass mandelbrot-poly-context (mandelbrot-context)
  ((center :initarg :center :initform (vec2 0 0.0))
   (spins :initarg :spins :initform (1+ (random 2.0)))
   (offset :initarg :offset :initform (random (* pi 7))))
  (:documentation "SVG image based on Mandelbrot set, made with polygons."))

(defmethod render (stream (image-context mandelbrot-poly-context))
  (with-slots (c exp
               x-min x-max x-count
               y-min y-max y-count
               color-map
               center spins offset) image-context
    (loop
      :with dx = (/ (- x-max x-min)
                    x-count)
      :for i :below x-count
      :for curx = (+ x-min (* dx i))
      :do
         (loop
           :with dy = (/ (- y-max y-min)
                         y-count)
           :for j :below y-count
           :for cury = (+ y-min (* dy j))
           :for pt = (complex curx cury)

           :do
              (loop
                :for mpt = pt :then goes-to
                :for i :below 8
                :while (< (abs mpt) 6.0)
                :for goes-to = (mandel-iterate mpt c exp)
                  :then (mandel-iterate goes-to c exp)
                :for color :in color-map

                :do
                   (svg:regular-polygon stream
                                        (v* 0.0125 (v+ center
                                                       (complex-to-vector goes-to)
                                                       (vec2 curx cury)
                                                       ))
                                        (+ 3 i)
                                        (* (/ 1 (+ 30 i)) (sqrt (abs mpt)))
                                        :angle-offset (+ spins (+ offset
                                                                  (* (realpart goes-to)
                                                                     (1+ i)
                                                                     pi
                                                                     )))
                                        :stroke-color (vec4 0 0.8 (random 0.3) 1)
                                        :fill-color color))))))
