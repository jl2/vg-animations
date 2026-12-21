;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :vg-animations)

(defclass image-context ()
  ((width :initarg :width :initform 1200)
   (height :initarg :height :initform 1200)
   (title :initarg :title :initform "image")
   (stroke-color :initarg :stroke-color :initform (vec4 255 255 255 1.0))
   (stroke-width :initarg :stroke-width :initform 0.0015)
   (view-min :initarg :view-min :initform (vec2 -1.0 -1.0))
   (view-width :initarg :view-width :initform (vec2 2.0 2.0)))
  (:documentation "Image context info shared by most SVG images."))



(defgeneric render-svg (path-or-stream image-context)
  (:documentation "Render image-context to an SVG file (a pathname or a stream)"))

(defgeneric render (stream image-context)
  (:documentation  "Render image-context to an SVG stream."))

(defgeneric interpolate (first-context second-context t-val)
  (:documentation
   "Return a new value of the same type as first-context and second-context at value t-val.
    t-val should be between 0.0 and 1.0.
    At t-val == 0, interpolate should return first-context.
    At t-val == 1, should return second-context. "))


(defmethod print-object :before ((image-context image-context) stream)
  (format stream
          "(make-instance '~a:~a "
          (string-downcase (package-name (symbol-package #1=(type-of image-context))))
          (string-downcase (symbol-name #1#))))
(defmethod print-object ((obj image-context) stream)
  (show-slots stream obj width height title stroke-width view-min view-width))

(defmethod print-object :after ((image-context image-context) stream)
  (format stream ")"))

(defmethod render-svg ((out pathname) image-context)
  (with-output-to-file (outf out :if-exists :supersede)
    (render-svg outf image-context)))


(defmethod render-svg (stream (image-context image-context))
  (with-slots (width height stroke-width stroke-color title view-min view-width) image-context
    (svg:with-svg (stream width height
                   :default-stroke-width stroke-width
                   :default-stroke-color stroke-color

                   ;; :view-min view-min
                   ;; :view-width view-width
                   :title title)
      (log-and-comment stream
                       "~a~%"
                       image-context)
      (render stream image-context))))
