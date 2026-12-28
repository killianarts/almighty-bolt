(defpackage #:almighty-bolt/text/pango/glyph-raster
  (:use #:cl)
  (:local-nicknames (#:posix #:almighty-bolt/platform/linux/posix)
                    (#:common #:almighty-bolt/text/common)
                    (#:pango #:almighty-bolt/text/pango/pango))
  (:export #:glyph-bitmap
           #:glyph-bitmap-pixels
           #:glyph-bitmap-width
           #:glyph-bitmap-height
           #:glyph-bitmap-bearing-x
           #:glyph-bitmap-bearing-y
           #:rasterize-glyph))

(in-package #:almighty-bolt/text/pango/glyph-raster)

;;; Draw one glyph with FreeType into a grey-scale coverage bitmap (0 for no ink, 255 for full ink),
;;; at a given number of pixels a point: the same API as the Core Text one (src/text/glyph-raster.lisp,
;;; which says why the bitmap's edges are a whole number of pixels from the glyph's origin). FreeType
;;; renders the outline with its origin on a pixel corner, in a box whose edges are whole pixels from
;;; it, so that holds here as it comes. A font of colour bitmaps (an emoji font) has no outlines:
;;; the coverage is its picture's alpha, shrunk to the size.

(defstruct (glyph-bitmap (:constructor %make-glyph-bitmap))
  "A rasterized glyph. The pixels are WIDTH by HEIGHT bytes, row by row from the
top. BEARING-X is how far, in points, the bitmap's left edge lies to the right of
the glyph's origin, and BEARING-Y how far its top edge lies above the baseline;
at the scale the glyph was rasterized at, both are whole numbers of pixels."
  (pixels (make-array 0 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*)) :read-only t)
  (width 0 :type fixnum :read-only t)
  (height 0 :type fixnum :read-only t)
  (bearing-x 0f0 :type single-float :read-only t)
  (bearing-y 0f0 :type single-float :read-only t))

(defun padded (width height left top scale pixel)
  "The bitmap of a WIDTH by HEIGHT picture whose left edge is LEFT pixels right of the origin and
whose top is TOP pixels above the baseline, with the margin round it: PIXEL, a function of a column
and a row of the picture, gives its coverage."
  (let* ((margin common:+glyph-padding+)
         (wide (+ width (* 2 margin)))
         (high (+ height (* 2 margin)))
         (pixels (make-array (* wide high) :element-type '(unsigned-byte 8) :initial-element 0))
         (scale (float scale 1f0)))
    (dotimes (y height)
      (dotimes (x width)
        (setf (aref pixels (+ (* (+ y margin) wide) x margin)) (funcall pixel x y))))
    (%make-glyph-bitmap :pixels pixels
                        :width wide
                        :height high
                        :bearing-x (/ (- left margin) scale)
                        :bearing-y (/ (+ top margin) scale))))

(defun outline-bitmap (face glyph scale)
  "GLYPH of FACE, whose size is set, drawn from its outline."
  (when (zerop (pango:ft-load-glyph face glyph (logior pango:+load-no-hinting+ pango:+load-no-bitmap+)))
    (let ((slot (pango:face-glyph face)))
      (when (zerop (pango:ft-render-glyph slot 0))
        (let ((width (pango:slot-bitmap-width slot))
              (height (pango:slot-bitmap-rows slot))
              (pitch (pango:slot-bitmap-pitch slot))
              (buffer (pango:slot-bitmap-buffer slot)))
          (when (and (plusp width) (plusp height))
            (padded width height (pango:slot-bitmap-left slot) (pango:slot-bitmap-top slot) scale
                    (lambda (x y)
                      (cffi:mem-ref buffer :uint8 (+ (* y pitch) x))))))))))

(defun picture-bitmap (face glyph pixels-per-em scale)
  "GLYPH of FACE, a font of bitmaps with one of its sizes set, as the alpha of its picture, averaged
down (or repeated up) to PIXELS-PER-EM."
  (when (zerop (pango:ft-load-glyph face glyph pango:+load-color+))
    (let* ((slot (pango:face-glyph face))
           (width (pango:slot-bitmap-width slot))
           (height (pango:slot-bitmap-rows slot))
           (pitch (pango:slot-bitmap-pitch slot))
           (buffer (pango:slot-bitmap-buffer slot))
           (mode (pango:slot-bitmap-pixel-mode slot))
           (factor (/ pixels-per-em (max 1 (pango:face-pixels-per-em face)))))
      (when (and (plusp width) (plusp height)
                 (member mode (list pango:+pixel-mode-bgra+ pango:+pixel-mode-gray+)))
        (let ((wide (max 1 (round (* width factor))))
              (high (max 1 (round (* height factor)))))
          (flet ((coverage (x y)
                   (if (= mode pango:+pixel-mode-bgra+)
                       (cffi:mem-ref buffer :uint8 (+ (* y pitch) (* 4 x) 3))
                       (cffi:mem-ref buffer :uint8 (+ (* y pitch) x)))))
            (padded wide high
                    (round (* (pango:slot-bitmap-left slot) factor))
                    (round (* (pango:slot-bitmap-top slot) factor))
                    scale
                    (lambda (x y)
                      (let* ((x0 (floor (* x width) wide))
                             (x1 (max (1+ x0) (floor (* (1+ x) width) wide)))
                             (y0 (floor (* y height) high))
                             (y1 (max (1+ y0) (floor (* (1+ y) height) high)))
                             (sum 0))
                        (loop :for v :from y0 :below y1
                              :do (loop :for u :from x0 :below x1
                                        :do (incf sum (coverage u v))))
                        (round sum (* (- x1 x0) (- y1 y0))))))))))))

(defun rasterize-glyph (run-font glyph scale)
  "Draw GLYPH of RUN-FONT (a run font of the pango module, as a line names each glyph's font) at
SCALE pixels a point and return a GLYPH-BITMAP, or NIL if the glyph has no ink (a space)."
  ;; Held until the bitmap is copied out: the face and its glyph slot are shared by every size.
  (pango:with-text-lock
    (posix:with-traps-masked
      (let* ((pixels-per-em (* scale (pango:run-font-size (pango:run-font-record run-font))))
             (face (pango:run-font-ft-face run-font pixels-per-em)))
        (if (pango:face-scalable-p face)
            (outline-bitmap face glyph scale)
            (picture-bitmap face glyph pixels-per-em scale))))))
