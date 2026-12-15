(defpackage #:almighty-bolt/render/atlas
  (:use #:cl)
  (:export #:shelf-packer
           #:make-shelf-packer
           #:shelf-packer-width
           #:shelf-packer-height
           #:reset-shelf-packer
           #:shelf-pack))

(in-package #:almighty-bolt/render/atlas)

;;; Row-based shelf packer shared by the Metal and Direct3D 11 glyph and image atlases.

(defstruct (shelf-packer (:constructor make-shelf-packer (width height)))
  (width 0 :type fixnum :read-only t)
  (height 0 :type fixnum :read-only t)
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (shelf-height 0 :type fixnum))

(defun reset-shelf-packer (packer)
  "Reset PACKER so all space in the atlas is free again."
  (declare (type shelf-packer packer))
  (setf (shelf-packer-x packer) 0
        (shelf-packer-y packer) 0
        (shelf-packer-shelf-height packer) 0)
  packer)

(defun shelf-pack (packer width height)
  "Reserve a WIDTH by HEIGHT rectangle in PACKER on the current shelf or a new one. Returns X and Y
as two fixnums, or NIL and NIL if the rectangle does not fit."
  (declare (type shelf-packer packer) (type fixnum width height))
  (let ((atlas-w (shelf-packer-width packer))
        (atlas-h (shelf-packer-height packer)))
    (when (> (+ (shelf-packer-x packer) width) atlas-w)
      (setf (shelf-packer-y packer) (+ (shelf-packer-y packer) (shelf-packer-shelf-height packer))
            (shelf-packer-x packer) 0
            (shelf-packer-shelf-height packer) 0))
    (when (or (> width atlas-w)
              (> (+ (shelf-packer-y packer) height) atlas-h))
      (return-from shelf-pack (values nil nil)))
    (let ((x (shelf-packer-x packer))
          (y (shelf-packer-y packer)))
      (incf (shelf-packer-x packer) width)
      (setf (shelf-packer-shelf-height packer) (max (shelf-packer-shelf-height packer) height))
      (values x y))))
