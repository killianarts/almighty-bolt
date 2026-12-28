(defpackage #:almighty-bolt/render/draw-text
  (:use #:cl)
  (:local-nicknames #+darwin (#:line #:almighty-bolt/text/line)
                    #+darwin (#:atlas #:almighty-bolt/render/metal/glyph-atlas)
                    #+win32 (#:line #:almighty-bolt/text/directwrite/line)
                    #+win32 (#:atlas #:almighty-bolt/render/d3d11/glyph-atlas)
                    #+linux (#:line #:almighty-bolt/text/pango/line)
                    #+linux (#:atlas #:almighty-bolt/render/gl/glyph-atlas)
                    (#:dl #:almighty-bolt/display-list))
  (:export #:push-line))

(in-package #:almighty-bolt/render/draw-text)

;;; Turn a shaped line into glyph commands: one file for every platform, whose text engines' lines
;;; (Core Text's, DirectWrite's and Pango's) and renderers' glyph atlases (Metal's, Direct3D's and
;;; OpenGL's) have the same API.

(defun ensure-line-atlas-indices (atlas line)
  "Return the cached array of glyph indices in ATLAS for LINE, populating it if ATLAS or its
generation changed."
  (declare (type atlas:glyph-atlas atlas) (type line:text-line line))
  (let ((gen (atlas:glyph-atlas-generation atlas)))
    (if (and (eq (line:text-line-atlas line) atlas)
             (= (line:text-line-atlas-generation line) gen)
             (line:text-line-atlas-indices line))
        (line:text-line-atlas-indices line)
        (let* ((count (line:text-line-glyph-count line))
               (indices (or (line:text-line-atlas-indices line)
                            (make-array count :element-type 'fixnum :initial-element -1)))
               (glyphs (line:text-line-glyphs line))
               (fonts (line:text-line-glyph-fonts line)))
          (dotimes (i count)
            (setf (aref indices i) (atlas:atlas-glyph-index atlas (aref fonts i) (aref glyphs i))))
          (setf (line:text-line-atlas line) atlas
                (line:text-line-atlas-generation line) gen
                (line:text-line-atlas-indices line) indices)
          indices))))

(defun push-line (display-list atlas line x baseline color &optional turn)
  "Append a glyph command for each glyph of LINE, which starts at X and whose
baseline is BASELINE (points, y down), in COLOR. Glyphs are snapped to whole
pixels so that the atlas bitmaps are sampled one texel to a pixel: the pen position and the
baseline are rounded, once, and then each glyph's bitmap is placed by its own whole-pixel
offsets from them, so that no glyph is rounded a different way from its neighbours. A glyph
not yet in the atlas is rasterized now. Returns the number of commands added (a space has none).

TURN :UP turns the line a quarter to the left about the point X, BASELINE, where it starts, so that
it reads upwards from there, the tops of its letters to the left; :DOWN turns it a quarter to the
right, reading downwards with their tops to the right. Each glyph is the same bitmap as upright, so a
turned line is the upright one's pixels turned."
  (declare (type dl:display-list display-list)
           (type atlas:glyph-atlas atlas)
           (type line:text-line line)
           (type single-float x baseline)
           (type (unsigned-byte 32) color)
           (optimize speed))
  (let* ((count (line:text-line-glyph-count line))
         (indices (ensure-line-atlas-indices atlas line))
         (scale (atlas:glyph-atlas-scale atlas))
         (inverse (/ 1f0 scale))
         (xs (line:text-line-xs line))
         (ys (line:text-line-ys line))
         (added 0))
    (declare (type fixnum count added)
             (type (simple-array fixnum (*)) indices)
             (type (simple-array single-float (*)) xs ys)
             (type single-float scale inverse))
    (if (null turn)
        (dotimes (i count)
          (let ((index (aref indices i)))
            (declare (type fixnum index))
            (when (>= index 0)
              (let* ((width (atlas:atlas-width atlas index))
                     (height (atlas:atlas-height atlas index))
                     (bearing-x (atlas:atlas-bearing-px atlas index))
                     (bearing-y (atlas:atlas-bearing-py atlas index))
                     (pen (the fixnum (round (the (single-float -1f7 1f7) (* scale (+ x (aref xs i)))))))
                     (base (the fixnum (round (the (single-float -1f7 1f7) (* scale (- baseline (aref ys i))))))))
                (declare (type single-float width height)
                         (type fixnum bearing-x bearing-y pen base))
                (dl:push-glyph display-list
                               (* inverse (float (+ pen bearing-x) 1f0))
                               (* inverse (float (- base bearing-y) 1f0))
                               width height (float index 1f0) color)
                (incf added)))))
        (let ((start-x (the fixnum (round (the (single-float -1f7 1f7) (* scale x)))))
              (start-y (the fixnum (round (the (single-float -1f7 1f7) (* scale baseline))))))
          (declare (type fixnum start-x start-y))
          (dotimes (i count)
            (let ((index (aref indices i)))
              (declare (type fixnum index))
              (when (>= index 0)
                (let* ((width (atlas:atlas-width atlas index))
                       (height (atlas:atlas-height atlas index))
                       (bearing-x (atlas:atlas-bearing-px atlas index))
                       (bearing-y (atlas:atlas-bearing-py atlas index))
                       (along (+ (the fixnum (round (the (single-float -1f7 1f7) (* scale (aref xs i)))))
                                 bearing-x))
                       (across (- (+ (the fixnum (round (the (single-float -1f7 1f7) (* scale (aref ys i)))))
                                     bearing-y)))
                       (long (the fixnum (round (the (single-float -1f7 1f7) (* scale width)))))
                       (short (the fixnum (round (the (single-float -1f7 1f7) (* scale height))))))
                  (ecase turn
                    (:up (dl:push-glyph display-list (* inverse (float (+ start-x across) 1f0))
                                        (* inverse (float (- start-y along long) 1f0))
                                        height width (float index 1f0) color :up))
                    (:down (dl:push-glyph display-list (* inverse (float (- start-x across short) 1f0))
                                          (* inverse (float (+ start-y along) 1f0))
                                          height width (float index 1f0) color :down)))
                  (incf added)))))))
    added))
