;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(defclass mandelbrot-poly-context (mandelbrot-context)
  ((title :initform "mandelbrot-poly")
   (center :initarg :center :initform (vec2 0 0.0) :accessor mpc-center)
   (spins :initarg :spins :initform (1- (random 8.0)) :accessor mpc-spins)
   (offset :initarg :offset :initform (random (* pi 2)) :accessor mpc-offset)
   (count :initarg :count :initform (+ 280 (random 90)) :accessor mpc-count)
   (step :initarg :step :initform (1+ (random 3)) :accessor mpc-step))
  (:documentation "SVG image based on Mandelbrot set, made with polygons."))

(defmethod linear-interpolate ((first-context mandelbrot-poly-context)
                               (second-context mandelbrot-poly-context)
                               t-val)
  (make-instance 'mandelbrot-poly-context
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
                 :center (linear-interpolate (slot-value first-context 'center)
                                             (slot-value second-context 'center)
                                             t-val)
                 :spins (linear-interpolate (slot-value first-context 'spins)
                                            (slot-value second-context 'spins)
                                            t-val)
                 :offset (linear-interpolate (slot-value first-context 'offset)
                                             (slot-value second-context 'offset)
                                             t-val)
                 :count (floor (linear-interpolate (slot-value first-context 'count)
                                                   (slot-value second-context 'count)
                                                   t-val))
                 :step (floor (linear-interpolate (slot-value first-context 'step)
                                                   (slot-value second-context 'step)
                                                   t-val))))
(defmethod print-object ((obj mandelbrot-poly-context) stream)
  (call-next-method)
  (show-slots stream obj center spins offset))

(defmethod render (stream (image-context mandelbrot-poly-context))
  (with-slots (c exp
               x-min x-max x-count
               y-min y-max y-count
               center spins offset count step) image-context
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
                :for i :below 9
                :while (< (abs mpt) 20.0)
                :for goes-to = (mandel-iterate mpt c exp)
                  :then (mandel-iterate goes-to c exp)
                :for color :in color-map

                :when (not (zerop i))
                :do
                   (svg:star  stream
                              (v* 0.025 (v+ (complex-to-vector mpt)
                                            center))
                                        (+ 2 i)
                                        (* 0.0075 
                                           (sqrt (abs mpt)))
                                        (* 0.005
                                           (sqrt (abs mpt)))
                                        :angle-offset (+ offset
                                                         (* (abs mpt)
                                                            (/ count
                                                               spins)))
                                        :stroke-color (vec4 0 0.8 (random 0.3) (+ 0.25
                                                                                  (/ (1+ i) 180)))
                                        :fill-color color))))
    ;; (loop
    ;;   :with color-map = *mandelbrot-color-map*

    ;;   :with dx = (/ (- x-max x-min)
    ;;                 x-count)
    ;;   :for i :below x-count
    ;;   :for curx = (+ x-min (* dx i))
    ;;   :do
    ;;      (loop
    ;;        :with dy = (/ (- y-max y-min)
    ;;                      y-count)
    ;;        :for j :below y-count
    ;;        :for cury = (+ y-min (* dy j))
    ;;        :for pt = (complex curx cury)
           
    ;;        :do
    ;;           (loop
    ;;             :for mpt = pt :then goes-to
    ;;             :for i :below 16
    ;;             :while (< (abs mpt) 4.0)
    ;;             :for goes-to = (mandel-iterate mpt c exp)
    ;;               :then (mandel-iterate goes-to c exp)
    ;;             :for color :in color-map

    ;;             :do
    ;;                (svg:regular-polygon stream
    ;;                                     (v* 0.05 (v+ center
    ;;                                                  (complex-to-vector goes-to)
    ;;                                                  (vec2 curx cury)
    ;;                                                  ))
    ;;                                     (+ 3 i)
    ;;                                     (* (/ 1 (+ 30 i))
    ;;                                        (sqrt (abs mpt)))
    ;;                                     :angle-offset (+ spins (+ offset
    ;;                                                               (* (realpart goes-to)
    ;;                                                                  (1+ i)
    ;;                                                                  pi
    ;;                                                                  )))
    ;;                                     :stroke-color (vec4 0 0.8 (random 0.3) 1)
    ;;                                     :fill-color color))))
    ))
