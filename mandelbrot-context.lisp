;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(declaim (inline mandel-iterate
                 complex-to-vector
                 random-complex))

(defparameter *mandelbrot-color-map*
  (list (vec4 (random 0.2) #1=(random 0.4) (random 1.0) #2=(random 0.3))
        (vec4 (random 0.3) #1# (random 0.9) #2#)
        (vec4 (random 0.4) #1# (random 0.8) #2#)
        (vec4 (random 0.5) #1# (random 0.7) #2#)
        (vec4 (random 0.6) #1# (random 0.6) #2#)
        (vec4 (random 0.7) #1# (random 0.5) #2#)
        (vec4 (random 0.8) #1# (random 0.4) #2#)
        (vec4 (random 0.9) #1# (random 0.3) #2#)
        (vec4 (random 1.0) #1# (random 0.2) #2#)))

(defun gen-mandelbrot-color-map (&key (count 20) (alpha (random 0.5)))
  (setf *mandelbrot-color-map*
        (loop :for i :below count :collecting (vec4 (random 0.8) (random 0.5) (random 0.8) alpha))))

(defun complex-to-vector (num)
  (vec2 (realpart num) (imagpart num)))

(defun random-complex (&optional (width 5.0) (height 5.0))
  (complex (- (/ width 2.0) (random width))
           (- (/ height 2.0) (random height))))


(defun mandel-iterate (z &optional (c 0.0) (exp 2.0))
  (+ c (expt z exp)))

(defclass mandelbrot-context (image-context)
  ((c :initarg :c :initform (+ (complex -2.5 -2.5) (random-complex 5.0 5.0)) :accessor mc-c)
   (title :initform "mandelbrot")
   (exp :initarg :exp :initform (1+ (random 4.0)) :accessor mc-exp)
   (x-min :initarg :x-min :initform -2.5)
   (x-max :initarg :x-max :initform 2.5)
   (x-count :initarg :x-count :initform 24)
   (y-min :initarg :y-min :initform -2.5)
   (y-max :initarg :y-max :initform 2.5)
   (y-count :initarg :y-count :initform 24))
  (:documentation "SVG images based on Mandelbrot set."))

(defgeneric linear-interpoalte (a v t-val)
  )

(defmethod linear-interpolate ((a vec3) (b vec3) t-val)
  (vlerp a b t-val))
(defmethod linear-interpolate ((a vec2) (b vec2) t-val)
  (vlerp a b t-val))
(defmethod linear-interpolate ((a vec4) (b vec4) t-val)
  (vlerp a b t-val))

(defmethod linear-interpolate ((a number) (b number) t-val)
  (+ a (* t-val (- b a))))

(defmethod linear-interpolate ((first-context mandelbrot-context)
                               (second-context mandelbrot-context)
                               t-val)
  (make-instance 'mandelbrot-context
                 :height (slot-value first-context 'height)
                 :width (slot-value first-context 'width)
                 :view-width (slot-value first-context 'view-width)
                 :view-min (slot-value first-context 'view-min)
                 :stroke-width (slot-value first-context 'stroke-width)
                 :stroke-color (slot-value first-context 'stroke-color)
                 :c (linear-interpolate (slot-value first-context 'c)
                                        (slot-value second-context 'c)
                                        t-val)
                 :exp (linear-interpolate (slot-value first-context 'exp)
                                          (slot-value second-context 'exp)
                                          t-val)
                 :x-min (linear-interpolate (slot-value first-context 'x-min)
                                          (slot-value second-context 'x-min)
                                          t-val)
                 :x-max (linear-interpolate (slot-value first-context 'x-max)
                                          (slot-value second-context 'x-max)
                                          t-val)
                 :x-count (linear-interpolate (slot-value first-context 'x-count)
                                          (slot-value second-context 'x-count)
                                          t-val)
                 :y-min (linear-interpolate (slot-value first-context 'y-min)
                                          (slot-value second-context 'y-min)
                                          t-val)
                 :y-max (linear-interpolate (slot-value first-context 'y-max)
                                          (slot-value second-context 'y-max)
                                          t-val)
                 :y-count (linear-interpolate (slot-value first-context 'y-count)
                                          (slot-value second-context 'y-count)
                                          t-val)
                 ))

(defmethod print-object ((obj mandelbrot-context) stream)
  (call-next-method)
  (show-slots stream obj c exp x-min x-max x-count y-min y-max y-count))


(defmethod render (stream (image-context mandelbrot-context))
  (with-slots (c exp x-min x-max x-count y-min y-max y-count count) image-context
    (loop
      :with color-map = *mandelbrot-color-map*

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
                :for i :below count
                :while (< (abs mpt) 8.0)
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
