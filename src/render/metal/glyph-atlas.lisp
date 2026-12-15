(defpackage #:almighty-bolt/render/metal/glyph-atlas
  (:use #:cl)
  (:local-nicknames (#:objc #:almighty-bolt/platform/macos/objc)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:shelf #:almighty-bolt/render/atlas)
                    (#:raster #:almighty-bolt/text/glyph-raster))
  (:export #:glyph-atlas
           #:make-glyph-atlas
           #:glyph-atlas-texture
           #:glyph-atlas-uv-buffer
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

(in-package #:almighty-bolt/render/metal/glyph-atlas)

;;; Rasterized glyphs packed into one grey-scale texture, so that drawing text is
;;; a textured quad per glyph. A glyph is rasterized the first time it is wanted
;;; and found by (font, glyph) after that; a lookup that finds its glyph
;;; allocates nothing. Glyphs are rasterized at a fixed number of pixels a point
;;; (the atlas's scale) and must be drawn at that scale, one texel to a pixel.
;;;
;;; The atlas does not evict glyphs one by one: when it is full, asking for another glyph signals
;;; GLYPH-ATLAS-FULL (a GLYPHS-FULL), and the frame is built again on an atlas emptied by
;;; CLEAR-GLYPH-ATLAS, after the commands that name the old glyphs are forgotten (SETTLE-FRAME).
;;; Glyphs are not positioned between pixels: the draw code snaps them to whole
;;; pixels.

(defconstant +pixel-format-r8-unorm+ 10)
(defconstant +usage-shader-read+ 1)
(defconstant +storage-shared+ 0)

(define-condition glyph-atlas-full (app-instance:glyphs-full)
  ((what :initarg :what :reader glyph-atlas-full-what))
  (:report (lambda (condition stream)
             (format stream "The glyph atlas is full (~a)." (glyph-atlas-full-what condition)))))

(defstruct (glyph-atlas (:constructor %make-glyph-atlas))
  (texture 0 :type (unsigned-byte 64) :read-only t)
  (uv-buffer 0 :type (unsigned-byte 64) :read-only t)
  (uv-contents 0 :type (unsigned-byte 64) :read-only t)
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
  (let* ((descriptor (objc:msg-send :id (objc:objc-class "MTLTextureDescriptor")
                                    "texture2DDescriptorWithPixelFormat:width:height:mipmapped:"
                                    (:ulong +pixel-format-r8-unorm+) (:ulong width) (:ulong height)
                                    (:bool nil)))
         (texture (progn
                    (objc:msg-send :void descriptor "setUsage:" (:ulong +usage-shader-read+))
                    (objc:msg-send :void descriptor "setStorageMode:" (:ulong +storage-shared+))
                    (objc:msg-send :id device "newTextureWithDescriptor:" (:id descriptor))))
         (uv-buffer (objc:msg-send :id device "newBufferWithLength:options:"
                                   (:ulong (* capacity 16)) (:ulong 0)))
         (atlas (%make-glyph-atlas
                 :texture texture
                 :uv-buffer uv-buffer
                 :uv-contents (objc:msg-send :id uv-buffer "contents")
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
    (upload atlas 0 0 width height
            (make-array (* width height) :element-type '(unsigned-byte 8) :initial-element 0))
    atlas))

(defun clear-glyph-atlas (atlas)
  "Forget every glyph in ATLAS, and empty its texture, so that it has all its room again. The GPU
must not be drawing from it."
  (clrhash (glyph-atlas-table atlas))
  (setf (glyph-atlas-count atlas) 0
        (glyph-atlas-generation atlas) (1+ (glyph-atlas-generation atlas)))
  (shelf:reset-shelf-packer (glyph-atlas-packer atlas))
  (let ((width (glyph-atlas-width atlas)) (height (glyph-atlas-height atlas)))
    (upload atlas 0 0 width height
            (make-array (* width height) :element-type '(unsigned-byte 8) :initial-element 0)))
  atlas)

(defun upload-sap (atlas x y width height bytes-per-row address)
  "Copy the WIDTH by HEIGHT bytes at ADDRESS (row stride BYTES-PER-ROW) into the texture with its
top left at X, Y."
  ;; An MTLRegion is six words (x y z, width height depth): larger than 16 bytes, so
  ;; it is passed by address.
  (sb-alien:with-alien ((region (array sb-alien:unsigned-long 6)))
    (setf (sb-alien:deref region 0) x
          (sb-alien:deref region 1) y
          (sb-alien:deref region 2) 0
          (sb-alien:deref region 3) width
          (sb-alien:deref region 4) height
          (sb-alien:deref region 5) 1)
    (objc:msg-send :void (glyph-atlas-texture atlas) "replaceRegion:mipmapLevel:withBytes:bytesPerRow:"
                   (:pointer (sb-sys:sap-int (sb-alien:alien-sap region)))
                   (:ulong 0)
                   (:pointer address)
                   (:ulong bytes-per-row))))

(defun upload (atlas x y width height pixels)
  "Copy the WIDTH by HEIGHT bytes PIXELS into the texture with its top left at X, Y."
  (sb-sys:with-pinned-objects (pixels)
    (upload-sap atlas x y width height width (sb-sys:sap-int (sb-sys:vector-sap pixels)))))

(defun allocate-space (atlas width height)
  "Find room for a WIDTH by HEIGHT bitmap on the current shelf or a new one, and
return its x and y."
  (multiple-value-bind (x y) (shelf:shelf-pack (glyph-atlas-packer atlas) width height)
    (unless x
      (error 'glyph-atlas-full :what "no room for another bitmap"))
    (values x y)))

(defun add-glyph (atlas font-address glyph)
  "Rasterize GLYPH of the font at FONT-ADDRESS into the atlas. Returns its index, or
-1 if the glyph has no ink."
  (let ((scale (glyph-atlas-scale atlas)))
    (flet ((install (address width height stride bearing-x bearing-y)
             (let ((index (glyph-atlas-count atlas)))
               (when (>= index (glyph-atlas-capacity atlas))
                 (error 'glyph-atlas-full :what "no room for another glyph"))
               (multiple-value-bind (x y) (allocate-space atlas width height)
                 (upload-sap atlas x y width height stride address)
                 (let ((sap (sb-sys:int-sap (glyph-atlas-uv-contents atlas)))
                       (offset (* index 16))
                       (atlas-width (float (glyph-atlas-width atlas) 1f0))
                       (atlas-height (float (glyph-atlas-height atlas) 1f0)))
                   ;; The texture coordinates of the bitmap: left, top, right, bottom.
                   (setf (sb-sys:sap-ref-single sap offset) (/ x atlas-width)
                         (sb-sys:sap-ref-single sap (+ offset 4)) (/ y atlas-height)
                         (sb-sys:sap-ref-single sap (+ offset 8)) (/ (+ x width) atlas-width)
                         (sb-sys:sap-ref-single sap (+ offset 12)) (/ (+ y height) atlas-height)))
                 (setf (aref (glyph-atlas-bearing-xs atlas) index) bearing-x
                       (aref (glyph-atlas-bearing-ys atlas) index) bearing-y
                       (aref (glyph-atlas-bearing-pxs atlas) index) (round (* scale bearing-x))
                       (aref (glyph-atlas-bearing-pys atlas) index) (round (* scale bearing-y))
                       (aref (glyph-atlas-widths atlas) index) (/ width scale)
                       (aref (glyph-atlas-heights atlas) index) (/ height scale)))
               (setf (glyph-atlas-count atlas) (1+ index))
               index)))
      (declare (dynamic-extent #'install))
      (or (raster:call-with-rasterized-glyph font-address glyph scale #'install)
          -1))))

(declaim (inline atlas-key))
(defun atlas-key (font-address glyph)
  (declare (type (unsigned-byte 46) font-address) (type (unsigned-byte 16) glyph))
  (logior (ash font-address 16) glyph))

(defun atlas-glyph-index (atlas font-address glyph)
  "The index of GLYPH of the font at FONT-ADDRESS in ATLAS, rasterizing it first if it
is not there yet, or -1 if it has no ink. Allocates nothing for a glyph already
there."
  (declare (type glyph-atlas atlas))
  (let ((key (atlas-key font-address glyph))
        (table (glyph-atlas-table atlas)))
    (or (gethash key table)
        (setf (gethash key table) (add-glyph atlas font-address glyph)))))

;;; What the draw code needs to know about a glyph: where its bitmap goes relative
;;; to the glyph's origin, and how big it is, in points.

(declaim (inline atlas-bearing-x atlas-bearing-y atlas-bearing-px atlas-bearing-py atlas-width atlas-height))
(defun atlas-bearing-x (atlas index) (aref (glyph-atlas-bearing-xs atlas) index))
(defun atlas-bearing-y (atlas index) (aref (glyph-atlas-bearing-ys atlas) index))
(defun atlas-bearing-px (atlas index) (aref (glyph-atlas-bearing-pxs atlas) index))
(defun atlas-bearing-py (atlas index) (aref (glyph-atlas-bearing-pys atlas) index))
(defun atlas-width (atlas index) (aref (glyph-atlas-widths atlas) index))
(defun atlas-height (atlas index) (aref (glyph-atlas-heights atlas) index))
