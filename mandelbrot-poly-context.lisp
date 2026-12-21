;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(defclass mandelbrot-poly-context (mandelbrot-context)
  ((center :initarg :center :initform (vec2 0 0.0))
   (spins :initarg :spins :initform (1+ (random 2.0)))
   (offset :initarg :offset :initform (random (* pi 7))))
  (:documentation "SVG image based on Mandelbrot set, made with polygons."))

(defmethod linear-interpolate ((first-context mandelbrot-poly-context)
                               (second-context mandelbrot-poly-context)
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
                 :center (linear-interpolate (slot-value first-context 'center)
                                             (slot-value second-context 'center)
                                             t-val)
                 :spins (linear-interpolate (slot-value first-context 'spins)
                                            (slot-value second-context 'spins)
                                            t-val)
                 :offset (linear-interpolate (slot-value first-context 'offset)
                                             (slot-value second-context 'offset)
                                             t-val)

                 :color-map (slot-value first-context 'color-map)))
(defmethod print-object ((obj mandelbrot-poly-context) stream)
  (call-next-method)
  (show-slots stream obj center spins offset))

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
