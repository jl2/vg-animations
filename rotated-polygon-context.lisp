;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(defclass rotated-polygon-context (image-context)
  ((count :initarg :count :initform (+ 180 (random 180)))
   (center :initarg :center :initform (vec2 0 0))
   (sides :initarg :sides :initform (+ 3 (random 7)))
   (spins :initarg :spins :initform (1+ (random 5.0)))
   (offset :initarg :offset :initform (random (/ pi 2)))
   (step :initarg :step :initform (1+ (random 5))))
  (:documentation "SVG image made of rotated polygons"))

(defmethod linear-interpolate ((first-context rotated-polygon-context)
                               (second-context rotated-polygon-context)
                               t-val)
  (make-instance 'rotated-polygon-context
                 :height (slot-value first-context 'height)
                 :width (slot-value first-context 'width)
                 :view-width (slot-value first-context 'view-width)
                 :view-min (slot-value first-context 'view-min)
                 :stroke-width (slot-value first-context 'stroke-width)
                 :stroke-color (slot-value first-context 'stroke-color)
                 :count (linear-interpolate (slot-value first-context 'count)
                                            (slot-value second-context 'count)
                                            t-val)
                 :center (linear-interpolate (slot-value first-context 'center)
                                          (slot-value second-context 'center)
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
(defmethod print-object ((obj rotated-polygon-context) stream)
  (call-next-method)
  (show-slots stream obj count center sides spins offset step))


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

