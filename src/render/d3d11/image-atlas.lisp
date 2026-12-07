(defpackage #:almighty-bolt/render/d3d11/image-atlas
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com)
                    (#:device #:almighty-bolt/render/d3d11/device)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:image #:almighty-bolt/image))
  (:export #:image-atlas
           #:make-image-atlas
           #:release-image-atlas
           #:image-atlas-view
           #:image-atlas-uv-view
           #:image-atlas-count
           #:image-atlas-full
           #:clear-image-atlas
           #:atlas-image-index))

(in-package #:almighty-bolt/render/d3d11/image-atlas)

;;; Images packed into one colour texture, as on macOS (src/render/metal/image-atlas.lisp, which says
;;; why): an image is copied in the first time it is drawn and found by its id after that, packed on
;;; shelves, and its box in the texture is written to a buffer the vertex shader reads by the image's
;;; index. A full atlas signals IMAGE-ATLAS-FULL (a GLYPHS-FULL), and the frame is built again on an
;;; emptied one; an image too large for an empty one signals IMAGE-TOO-LARGE.

(defconstant +usage-default+ 0)
(defconstant +bind-shader-resource+ #x8)

(define-condition image-atlas-full (app-instance:glyphs-full)
  ((what :initarg :what :reader image-atlas-full-what))
  (:report (lambda (condition stream)
             (format stream "The image atlas is full (~a)." (image-atlas-full-what condition)))))

(defstruct (image-atlas (:constructor %make-image-atlas))
  (device nil :read-only t)
  (texture nil :read-only t)
  (view nil :read-only t)
  (uv-buffer nil :read-only t)
  (uv-view nil :read-only t)
  (size 0 :type fixnum :read-only t)
  (capacity 0 :type fixnum :read-only t)
  (count 0 :type fixnum)
  (table (make-hash-table :test 'eql) :read-only t)
  (shelf-x 0 :type fixnum)
  (shelf-y 0 :type fixnum)
  (shelf-height 0 :type fixnum))

(defun make-image-atlas (device &key (size 2048) (capacity 1024))
  "An empty image atlas on DEVICE: a SIZE by SIZE colour texture and room for CAPACITY images."
  (let* ((texture (device:make-texture device size size +usage-default+ +bind-shader-resource+ 0
                                      :format device:+format-r8g8b8a8-unorm+))
         (uv-buffer (device:make-buffer device (* capacity 16) +usage-default+ +bind-shader-resource+)))
    ;; The texture is not cleared: only the boxes images were copied into are ever sampled.
    (%make-image-atlas :device device
                       :texture texture
                       :view (device:texture-view device texture)
                       :uv-buffer uv-buffer
                       :uv-view (device:buffer-view device uv-buffer device:+format-r32g32b32a32-float+ capacity)
                       :size size
                       :capacity capacity)))

(defun release-image-atlas (atlas)
  (mapc #'com:release (list (image-atlas-view atlas) (image-atlas-texture atlas)
                            (image-atlas-uv-view atlas) (image-atlas-uv-buffer atlas)))
  nil)

(defun clear-image-atlas (atlas)
  "Forget every image in ATLAS, so that it has all its room again."
  (clrhash (image-atlas-table atlas))
  (setf (image-atlas-count atlas) 0
        (image-atlas-shelf-x atlas) 0
        (image-atlas-shelf-y atlas) 0
        (image-atlas-shelf-height atlas) 0)
  atlas)

(defun allocate-space (atlas width height)
  "Find room for a WIDTH by HEIGHT image on the current shelf or a new one, and return its x and y."
  (let ((size (image-atlas-size atlas)))
    (when (> (+ (image-atlas-shelf-x atlas) width) size)
      (setf (image-atlas-shelf-y atlas) (+ (image-atlas-shelf-y atlas) (image-atlas-shelf-height atlas))
            (image-atlas-shelf-x atlas) 0
            (image-atlas-shelf-height atlas) 0))
    (when (> (+ (image-atlas-shelf-y atlas) height) size)
      (error 'image-atlas-full :what "no room for another image"))
    (let ((x (image-atlas-shelf-x atlas))
          (y (image-atlas-shelf-y atlas)))
      (incf (image-atlas-shelf-x atlas) width)
      (setf (image-atlas-shelf-height atlas) (max (image-atlas-shelf-height atlas) height))
      (values x y))))

(defun add-image (atlas image)
  "Copy IMAGE into the atlas and return its index."
  (let ((index (image-atlas-count atlas))
        (width (image:image-pixel-width image))
        (height (image:image-pixel-height image))
        (size (image-atlas-size atlas))
        (device (image-atlas-device atlas)))
    (when (or (> width size) (> height size))
      (error 'image:image-too-large :width width :height height :size size))
    (when (>= index (image-atlas-capacity atlas))
      (error 'image-atlas-full :what "no room for another image's place"))
    (multiple-value-bind (x y) (allocate-space atlas width height)
      (device:update-texture device (image-atlas-texture atlas) x y width height 4 (image:image-pixels image))
      ;; The texture coordinates of the image: left, top, right, bottom.
      (cffi:with-foreign-object (uvs :float 4)
        (let ((size (float size 1f0)))
          (setf (cffi:mem-aref uvs :float 0) (/ x size)
                (cffi:mem-aref uvs :float 1) (/ y size)
                (cffi:mem-aref uvs :float 2) (/ (+ x width) size)
                (cffi:mem-aref uvs :float 3) (/ (+ y height) size)))
        (device:update-buffer device (image-atlas-uv-buffer atlas) (* index 16) uvs 16)))
    (setf (image-atlas-count atlas) (1+ index))
    index))

(defun atlas-image-index (atlas image)
  "The index of IMAGE in ATLAS, copying it in first if it is not there yet. Allocates nothing for
an image already there. Call on the windows' thread, which the device's context is used from."
  (declare (type image-atlas atlas) (type image:image image))
  (let ((table (image-atlas-table atlas))
        (id (image:image-id image)))
    (or (gethash id table)
        (setf (gethash id table) (add-image atlas image)))))
