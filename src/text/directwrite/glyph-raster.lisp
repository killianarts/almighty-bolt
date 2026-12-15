(defpackage #:almighty-bolt/text/directwrite/glyph-raster
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com)
                    (#:common #:almighty-bolt/text/common)
                    (#:dwrite #:almighty-bolt/text/directwrite/dwrite))
  (:export #:glyph-bitmap
           #:glyph-bitmap-pixels
           #:glyph-bitmap-width
           #:glyph-bitmap-height
           #:glyph-bitmap-bearing-x
           #:glyph-bitmap-bearing-y
           #:rasterize-glyph))

(in-package #:almighty-bolt/text/directwrite/glyph-raster)

;;; Draw one glyph with DirectWrite into a grey-scale coverage bitmap (0 for no ink, 255 for full
;;; ink), at a given number of pixels a point: the same API as the Core Text one
;;; (src/text/glyph-raster.lisp, which says why the bitmap's edges are a whole number of pixels from
;;; the glyph's origin). DirectWrite's glyph run analysis gives the coverage of the pixels round an
;;; origin on a pixel corner, in a box whose edges are whole pixels from it, so that holds here as it
;;; comes; the box is the ink's, and a margin is kept round it as on macOS.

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

(defun rasterize-glyph (run-font glyph scale)
  "Draw GLYPH of RUN-FONT (a run font of the dwrite module, as a line names each glyph's font) at
SCALE pixels a point and return a GLYPH-BITMAP, or NIL if the glyph has no ink (a space)."
  (dwrite:with-traps-masked
    (let ((analysis (dwrite:make-glyph-run-analysis run-font glyph scale)))
      (unwind-protect
           (multiple-value-bind (left top right bottom) (dwrite:analysis-bounds analysis)
             (when (or (>= left right) (>= top bottom))
               (return-from rasterize-glyph nil))
             (let* ((width (+ (- right left) (* 2 common:+glyph-padding+)))
                    (height (+ (- bottom top) (* 2 common:+glyph-padding+)))
                    (pixels (make-array (* width height) :element-type '(unsigned-byte 8)
                                                         :initial-element 0))
                    (scale (float scale 1f0)))
               (dwrite:analysis-alpha analysis left top right bottom pixels width common:+glyph-padding+ common:+glyph-padding+)
               (%make-glyph-bitmap :pixels pixels
                                   :width width
                                   :height height
                                   :bearing-x (/ (- left common:+glyph-padding+) scale)
                                   ;; TOP is down from the origin; the bearing is up from it.
                                   :bearing-y (/ (- common:+glyph-padding+ top) scale))))
        (com:release analysis)))))
