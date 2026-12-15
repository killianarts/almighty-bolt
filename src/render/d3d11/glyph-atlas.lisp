(defpackage #:almighty-bolt/render/d3d11/glyph-atlas
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com)
                    (#:device #:almighty-bolt/render/d3d11/device)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:shelf #:almighty-bolt/render/atlas)
                    (#:raster #:almighty-bolt/text/directwrite/glyph-raster))
  (:export #:glyph-atlas
           #:make-glyph-atlas
           #:release-glyph-atlas
           #:glyph-atlas-view
           #:glyph-atlas-uv-view
           #:glyph-atlas-scale
           #:glyph-atlas-count
           #:glyph-atlas-generation
           #:glyph-atlas-full
           #:clear-glyph-atlas
           #:atlas-glyph-index
           #:atlas-bearing-x
           #:atlas-bearing-y
           #:atlas-bearing-px
           #:atlas-bearing-py
           #:atlas-width
           #:atlas-height))

(in-package #:almighty-bolt/render/d3d11/glyph-atlas)

;;; Rasterized glyphs packed into one grey-scale texture, as on macOS
;;; (src/render/metal/glyph-atlas.lisp, which says how), with the same API, so that the draw code
;;; (src/render/draw-text.lisp) is one for both: a glyph is rasterized by DirectWrite the first time
;;; it is wanted, found by (run font, glyph) after that, packed on shelves, and its box in the texture
;;; written to a buffer the vertex shader reads by the glyph's index. A full atlas signals
;;; GLYPH-ATLAS-FULL (a GLYPHS-FULL), and the frame is built again on an emptied one.

(defconstant +usage-default+ 0)
(defconstant +bind-shader-resource+ #x8)

(define-condition glyph-atlas-full (app-instance:glyphs-full)
  ((what :initarg :what :reader glyph-atlas-full-what))
  (:report (lambda (condition stream)
             (format stream "The glyph atlas is full (~a)." (glyph-atlas-full-what condition)))))

(defstruct (glyph-atlas (:constructor %make-glyph-atlas))
  (device nil :read-only t)
  (texture nil :read-only t)
  (view nil :read-only t)
  (uv-buffer nil :read-only t)
  (uv-view nil :read-only t)
  (width 0 :type fixnum :read-only t)
  (height 0 :type fixnum :read-only t)
  (scale 2f0 :type single-float :read-only t)
  (capacity 0 :type fixnum :read-only t)
  (count 0 :type fixnum)
  (generation 1 :type fixnum)
  (table (make-hash-table :test 'eql) :read-only t)
  (bearing-xs nil :type (simple-array single-float (*)) :read-only t)
  (bearing-ys nil :type (simple-array single-float (*)) :read-only t)
  (bearing-pxs nil :type (simple-array fixnum (*)) :read-only t)
  (bearing-pys nil :type (simple-array fixnum (*)) :read-only t)
  (widths nil :type (simple-array single-float (*)) :read-only t)
  (heights nil :type (simple-array single-float (*)) :read-only t)
  (packer nil :read-only t))

(defun make-glyph-atlas (device &key (width 1024) (height 1024) (capacity 4096) (scale 2))
  "An empty atlas on DEVICE: a WIDTH by HEIGHT texture and room for CAPACITY glyphs,
rasterized at SCALE pixels a point."
  (let* ((texture (device:make-texture device width height +usage-default+ +bind-shader-resource+ 0
                                       :format device:+format-r8-unorm+))
         (uv-buffer (device:make-buffer device (* capacity 16) +usage-default+ +bind-shader-resource+))
         (atlas (%make-glyph-atlas
                 :device device
                 :texture texture
                 :view (device:texture-view device texture)
                 :uv-buffer uv-buffer
                 :uv-view (device:buffer-view device uv-buffer device:+format-r32g32b32a32-float+ capacity)
                 :width width
                 :height height
                 :scale (float scale 1f0)
                 :capacity capacity
                 :bearing-xs (make-array capacity :element-type 'single-float)
                 :bearing-ys (make-array capacity :element-type 'single-float)
                 :bearing-pxs (make-array capacity :element-type 'fixnum :initial-element 0)
                 :bearing-pys (make-array capacity :element-type 'fixnum :initial-element 0)
                 :widths (make-array capacity :element-type 'single-float)
                 :heights (make-array capacity :element-type 'single-float)
                 :packer (shelf:make-shelf-packer width height))))
    ;; A new texture's contents are not defined; start from empty.
    (clear-glyph-atlas atlas)))

(defun release-glyph-atlas (atlas)
  (mapc #'com:release (list (glyph-atlas-view atlas) (glyph-atlas-texture atlas)
                            (glyph-atlas-uv-view atlas) (glyph-atlas-uv-buffer atlas)))
  nil)

(defun clear-glyph-atlas (atlas)
  "Forget every glyph in ATLAS, and empty its texture, so that it has all its room again."
  (clrhash (glyph-atlas-table atlas))
  (setf (glyph-atlas-count atlas) 0
        (glyph-atlas-generation atlas) (1+ (glyph-atlas-generation atlas)))
  (shelf:reset-shelf-packer (glyph-atlas-packer atlas))
  (let ((width (glyph-atlas-width atlas)) (height (glyph-atlas-height atlas)))
    (device:update-texture (glyph-atlas-device atlas) (glyph-atlas-texture atlas) 0 0 width height 1
                           (make-array (* width height) :element-type '(unsigned-byte 8)
                                                        :initial-element 0)))
  atlas)

(defun allocate-space (atlas width height)
  "Find room for a WIDTH by HEIGHT bitmap on the current shelf or a new one, and
return its x and y."
  (multiple-value-bind (x y) (shelf:shelf-pack (glyph-atlas-packer atlas) width height)
    (unless x
      (error 'glyph-atlas-full :what "no room for another bitmap"))
    (values x y)))

(defun add-glyph (atlas run-font glyph)
  "Rasterize GLYPH of RUN-FONT into the atlas. Returns its index, or -1 if the glyph has no ink."
  (let ((bitmap (raster:rasterize-glyph run-font glyph (glyph-atlas-scale atlas))))
    (if (null bitmap)
        -1
        (let ((index (glyph-atlas-count atlas))
              (width (raster:glyph-bitmap-width bitmap))
              (height (raster:glyph-bitmap-height bitmap))
              (scale (glyph-atlas-scale atlas))
              (device (glyph-atlas-device atlas)))
          (when (>= index (glyph-atlas-capacity atlas))
            (error 'glyph-atlas-full :what "no room for another glyph"))
          (multiple-value-bind (x y) (allocate-space atlas width height)
            (device:update-texture device (glyph-atlas-texture atlas) x y width height 1
                                   (raster:glyph-bitmap-pixels bitmap))
            ;; The texture coordinates of the bitmap: left, top, right, bottom.
            (cffi:with-foreign-object (uvs :float 4)
              (let ((atlas-width (float (glyph-atlas-width atlas) 1f0))
                    (atlas-height (float (glyph-atlas-height atlas) 1f0)))
                (setf (cffi:mem-aref uvs :float 0) (/ x atlas-width)
                      (cffi:mem-aref uvs :float 1) (/ y atlas-height)
                      (cffi:mem-aref uvs :float 2) (/ (+ x width) atlas-width)
                      (cffi:mem-aref uvs :float 3) (/ (+ y height) atlas-height)))
              (device:update-buffer device (glyph-atlas-uv-buffer atlas) (* index 16) uvs 16))
            (setf (aref (glyph-atlas-bearing-xs atlas) index) (raster:glyph-bitmap-bearing-x bitmap)
                  (aref (glyph-atlas-bearing-ys atlas) index) (raster:glyph-bitmap-bearing-y bitmap)
                  (aref (glyph-atlas-bearing-pxs atlas) index) (round (* scale (raster:glyph-bitmap-bearing-x bitmap)))
                  (aref (glyph-atlas-bearing-pys atlas) index) (round (* scale (raster:glyph-bitmap-bearing-y bitmap)))
                  (aref (glyph-atlas-widths atlas) index) (/ width scale)
                  (aref (glyph-atlas-heights atlas) index) (/ height scale)))
          (setf (glyph-atlas-count atlas) (1+ index))
          index))))

(declaim (inline atlas-key))
(defun atlas-key (run-font glyph)
  (declare (type (unsigned-byte 46) run-font) (type (unsigned-byte 16) glyph))
  (logior (ash run-font 16) glyph))

(defun atlas-glyph-index (atlas run-font glyph)
  "The index of GLYPH of RUN-FONT in ATLAS, rasterizing it first if it is not there yet, or -1 if it
has no ink. Allocates nothing for a glyph already there. Call on the windows' thread, which the
device's context is used from."
  (declare (type glyph-atlas atlas))
  (let ((key (atlas-key run-font glyph))
        (table (glyph-atlas-table atlas)))
    (or (gethash key table)
        (setf (gethash key table) (add-glyph atlas run-font glyph)))))

;;; What the draw code needs to know about a glyph: where its bitmap goes relative
;;; to the glyph's origin, and how big it is, in points.

(declaim (inline atlas-bearing-x atlas-bearing-y atlas-bearing-px atlas-bearing-py atlas-width atlas-height))
(defun atlas-bearing-x (atlas index) (aref (glyph-atlas-bearing-xs atlas) index))
(defun atlas-bearing-y (atlas index) (aref (glyph-atlas-bearing-ys atlas) index))
(defun atlas-bearing-px (atlas index) (aref (glyph-atlas-bearing-pxs atlas) index))
(defun atlas-bearing-py (atlas index) (aref (glyph-atlas-bearing-pys atlas) index))
(defun atlas-width (atlas index) (aref (glyph-atlas-widths atlas) index))
(defun atlas-height (atlas index) (aref (glyph-atlas-heights atlas) index))
