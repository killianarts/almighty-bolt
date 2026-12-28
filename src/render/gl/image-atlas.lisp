(defpackage #:almighty-bolt/render/gl/image-atlas
  (:use #:cl)
  (:local-nicknames (#:device #:almighty-bolt/render/gl/device)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:shelf #:almighty-bolt/render/atlas)
                    (#:image #:almighty-bolt/image))
  (:export #:image-atlas
           #:make-image-atlas
           #:release-image-atlas
           #:image-atlas-texture
           #:image-atlas-uv-texture
           #:image-atlas-size
           #:image-atlas-count
           #:image-atlas-full
           #:clear-image-atlas
           #:atlas-image-index))

(in-package #:almighty-bolt/render/gl/image-atlas)

;;; Images packed into one colour texture, as on macOS (src/render/metal/image-atlas.lisp, which says
;;; why): an image is copied in the first time it is drawn and found by its id after that, packed on
;;; shelves, and its box in the texture is written to a buffer the vertex shader reads by the image's
;;; index. A full atlas signals IMAGE-ATLAS-FULL (a GLYPHS-FULL), and the frame is built again on an
;;; emptied one; an image too large for an empty one signals IMAGE-TOO-LARGE.

(define-condition image-atlas-full (app-instance:glyphs-full)
  ((what :initarg :what :reader image-atlas-full-what))
  (:report (lambda (condition stream)
             (format stream "The image atlas is full (~a)." (image-atlas-full-what condition)))))

(defstruct (image-atlas (:constructor %make-image-atlas))
  (device nil :read-only t)
  (texture 0 :read-only t)
  (uv-texture 0 :read-only t)
  (size 0 :type fixnum :read-only t)
  (capacity 0 :type fixnum :read-only t)
  (count 0 :type fixnum)
  (table (make-hash-table :test 'eql) :read-only t)
  (packer nil :read-only t))

(defun make-image-atlas (device &key (size 2048) (capacity 1024))
  "An empty image atlas on DEVICE: a SIZE by SIZE colour texture and room for CAPACITY images."
  (device:with-device (device)
    ;; The texture is not cleared: only the boxes images were copied into are ever sampled.
    (let ((texture (device:make-texture size size device:+gl-rgba8+ device:+gl-rgba+ device:+gl-linear+)))
      (%make-image-atlas :device device
                         :texture texture
                         :uv-texture (device:make-table capacity)
                         :size size
                         :capacity capacity
                         :packer (shelf:make-shelf-packer size size)))))

(defun release-image-atlas (atlas)
  (device:with-device ((image-atlas-device atlas))
    (device:delete-texture (image-atlas-texture atlas))
    (device:delete-texture (image-atlas-uv-texture atlas)))
  nil)

(defun clear-image-atlas (atlas)
  "Forget every image in ATLAS, so that it has all its room again."
  (clrhash (image-atlas-table atlas))
  (setf (image-atlas-count atlas) 0)
  (shelf:reset-shelf-packer (image-atlas-packer atlas))
  atlas)

(defun allocate-space (atlas width height)
  "Find room for a WIDTH by HEIGHT image on the current shelf or a new one, and return its x and y."
  (multiple-value-bind (x y) (shelf:shelf-pack (image-atlas-packer atlas) width height)
    (unless x
      (error 'image-atlas-full :what "no room for another image"))
    (values x y)))

(defun add-image (atlas image)
  "Copy IMAGE into the atlas and return its index."
  (let ((index (image-atlas-count atlas))
        (width (image:image-pixel-width image))
        (height (image:image-pixel-height image))
        (size (image-atlas-size atlas)))
    (when (or (> width size) (> height size))
      (error 'image:image-too-large :width width :height height :size size))
    (when (>= index (image-atlas-capacity atlas))
      (error 'image-atlas-full :what "no room for another image's place"))
    (multiple-value-bind (x y) (allocate-space atlas width height)
      (device:with-device ((image-atlas-device atlas))
        (device:update-texture (image-atlas-texture atlas) x y width height device:+gl-rgba+
                               (image:image-pixels image))
        ;; The texture coordinates of the image: left, top, right, bottom.
        (cffi:with-foreign-object (uvs :float 4)
          (let ((size (float size 1f0)))
            (setf (cffi:mem-aref uvs :float 0) (/ x size)
                  (cffi:mem-aref uvs :float 1) (/ y size)
                  (cffi:mem-aref uvs :float 2) (/ (+ x width) size)
                  (cffi:mem-aref uvs :float 3) (/ (+ y height) size)))
          (device:update-table (image-atlas-uv-texture atlas) index uvs))))
    (setf (image-atlas-count atlas) (1+ index))
    index))

(defun atlas-image-index (atlas image)
  "The index of IMAGE in ATLAS, copying it in first if it is not there yet. Allocates nothing for
an image already there."
  (declare (type image-atlas atlas) (type image:image image))
  (let ((table (image-atlas-table atlas))
        (id (image:image-id image)))
    (or (gethash id table)
        (setf (gethash id table) (add-image atlas image)))))
