;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(defclass polygon-context (image-context)
  ((c :initarg :c :initform (random-complex 3.8 3.80))
   (count :initarg :count :initform (+ 180 (random 180)))
   (sides :initarg :sides :initform (+ 3 (random 4)))
   (center :initarg :center :initform (vec2 0 0.0))
   (spins :initarg :spins :initform (1+ (random 2.0)))
   (offset :initarg :offset :initform (random (* pi 7)))
   (step :initarg :step :initform (1+ (random 5))))
  (:documentation "SVG images made of polygons"))

(defmethod linear-interpolate ((first-context polygon-context)
                               (second-context polygon-context)
                               t-val)
  (make-instance 'polygon-context
                 :height (slot-value first-context 'height)
                 :width (slot-value first-context 'width)
                 :view-width (slot-value first-context 'view-width)
                 :view-min (slot-value first-context 'view-min)
                 :stroke-width (slot-value first-context 'stroke-width)
                 :stroke-color (slot-value first-context 'stroke-color)
                 :count (linear-interpolate (slot-value first-context 'count)
                                            (slot-value second-context 'count)
                                            t-val)
                 :count (linear-interpolate (slot-value first-context 'count)
                                          (slot-value second-context 'count)
                                          t-val)
                 :sides (linear-interpolate (slot-value first-context 'sides)
                                          (slot-value second-context 'sides)
                                          t-val)
                 :spins (linear-interpolate (slot-value first-context 'spins)
                                          (slot-value second-context 'spins)
                                          t-val)
                 :offset (linear-interpolate (slot-value first-context 'offset)
                                          (slot-value second-context 'offset)
                                          t-val)
                 :step (linear-interpolate (slot-value first-context 'step)
                                          (slot-value second-context 'step)
                                          t-val)))

(defmethod print-object ((obj polygon-context) stream)
  (call-next-method)
  (show-slots stream obj c count sides center spins offset step))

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
