(defpackage #:almighty-bolt/t/render/draw-text
  (:use #:cl #:lisp-unit2)
  (:local-nicknames #+darwin (#:objc #:almighty-bolt/platform/macos/objc)
                    #+darwin (#:device #:almighty-bolt/render/metal/device)
                    #+darwin (#:target #:almighty-bolt/render/metal/target)
                    #+darwin (#:renderer #:almighty-bolt/render/metal/renderer)
                    #+darwin (#:atlas #:almighty-bolt/render/metal/glyph-atlas)
                    #+darwin (#:font #:almighty-bolt/text/font)
                    #+darwin (#:line #:almighty-bolt/text/line)
                    #+darwin (#:cf #:almighty-bolt/text/core-foundation)
                    #+win32 (#:com #:almighty-bolt/platform/windows/com)
                    #+win32 (#:device #:almighty-bolt/render/d3d11/device)
                    #+win32 (#:renderer #:almighty-bolt/render/d3d11/renderer)
                    #+win32 (#:atlas #:almighty-bolt/render/d3d11/glyph-atlas)
                    #+win32 (#:font #:almighty-bolt/text/directwrite/font)
                    #+win32 (#:line #:almighty-bolt/text/directwrite/line)
                    #+win32 (#:dwrite #:almighty-bolt/text/directwrite/dwrite)
                    #+linux (#:posix #:almighty-bolt/platform/linux/posix)
                    #+linux (#:device #:almighty-bolt/render/gl/device)
                    #+linux (#:renderer #:almighty-bolt/render/gl/renderer)
                    #+linux (#:atlas #:almighty-bolt/render/gl/glyph-atlas)
                    #+linux (#:font #:almighty-bolt/text/pango/font)
                    #+linux (#:line #:almighty-bolt/text/pango/line)
                    #+linux (#:pango #:almighty-bolt/text/pango/pango)
                    (#:draw #:almighty-bolt/render/draw-text)
                    (#:dl #:almighty-bolt/display-list)))

(in-package #:almighty-bolt/t/render/draw-text)

;;; Text drawn through the whole path: the text engine shapes it (Core Text, DirectWrite or Pango),
;;; the glyphs are rasterized into the atlas, the display list holds one command per glyph, and the
;;; renderer draws them (Metal, Direct3D 11's WARP, or OpenGL's llvmpipe). The same tests for all. The checks are
;;; against where the text was measured to be, and against where the system draws a glyph, not
;;; against exact pixels, which differ between versions of the systems.

(defconstant +scale+ 2)

;;; --- what differs between the platforms: making a renderer and a font, drawing into a target that
;;; is read back, and how the system itself draws a glyph ---

#+darwin
(progn
  (defmacro with-text-scene ((device renderer font-var) &body body)
    `(objc:with-masked-float-traps
       (objc:with-autorelease-pool
         (let* ((,device (device:default-device))
                (,renderer (renderer:make-renderer ,device target:+pixel-format-bgra8-unorm+
                                                   :capacity 1024 :scale +scale+))
                (,font-var (font:make-font "Helvetica" 24)))
           (declare (ignorable ,device ,renderer ,font-var))
           ,@body))))

  (defun make-target (device width height)
    (target:make-offscreen-target device width height :clear-color '(0d0 0d0 0d0 1d0)))

  (defun draw (renderer display-list target width height)
    (renderer:render-display-list renderer display-list (target:offscreen-target-descriptor target)
                                  0 width height +scale+))

  (defun target-pixels (device target)
    (declare (ignore device))
    (target:read-pixels target))

  (defun release-target (target)
    (declare (ignore target))
    nil)

  (defmacro in-a-frame (&body body)
    `(objc:with-autorelease-pool ,@body))

  (defun system-coverage (font-address glyph x baseline width height)
    "What Core Graphics itself draws for GLYPH of the font at FONT-ADDRESS, with its origin at X and
BASELINE (points, y down), in a WIDTH by HEIGHT points bitmap at +SCALE+ pixels a point: a byte of
coverage for each pixel, row by row from the top. The atlas is held to this."
    (let* ((pixel-width (* width +scale+))
           (pixel-height (* height +scale+))
           (pixels (make-array (* pixel-width pixel-height)
                               :element-type '(unsigned-byte 8) :initial-element 0)))
      (sb-alien:with-alien ((glyph-id (sb-alien:unsigned 16))
                            (origin (array sb-alien:double 2)))
        (setf glyph-id glyph
              (sb-alien:deref origin 0) (float x 1d0)
              (sb-alien:deref origin 1) (float (- height baseline) 1d0))
        (sb-sys:with-pinned-objects (pixels)
          (let ((context (cf:ccall "CGBitmapContextCreate" :ulong
                                   (:pointer (sb-sys:sap-int (sb-sys:vector-sap pixels)))
                                   (:ulong pixel-width) (:ulong pixel-height)
                                   (:ulong 8) (:ulong pixel-width)
                                   (:ulong 0) (:uint 7))))       ; alpha only
            (cf:ccall "CGContextScaleCTM" :void (:ulong context) (:double (float +scale+ 1d0))
                      (:double (float +scale+ 1d0)))
            (cf:ccall "CGContextSetShouldAntialias" :void (:ulong context) (:bool t))
            (cf:ccall "CGContextSetAllowsFontSmoothing" :void (:ulong context) (:bool nil))
            (cf:ccall "CGContextSetShouldSmoothFonts" :void (:ulong context) (:bool nil))
            (cf:ccall "CTFontDrawGlyphs" :void
                      (:ulong font-address)
                      (:pointer (sb-sys:sap-int (sb-alien:alien-sap (sb-alien:addr glyph-id))))
                      (:pointer (sb-sys:sap-int (sb-alien:alien-sap origin)))
                      (:ulong 1)
                      (:ulong context))
            (cf:ccall "CGContextRelease" :void (:ulong context)))))
      pixels)))

#+win32
(progn
  (defvar *device* nil "The WARP device the tests draw with, with the debug layer if it is installed.")

  (defmacro with-text-scene ((device renderer font-var) &body body)
    ;; Every call the renderer makes is checked by the debug layer, which must find nothing.
    `(let* ((,device (or *device* (setf *device* (device:make-device :driver :warp :debug t))))
            (,renderer (renderer:make-renderer ,device :capacity 1024 :scale +scale+))
            (,font-var (font:make-font "Arial" 24)))
       (unwind-protect (let ((,device ,device) (,renderer ,renderer) (,font-var ,font-var))
                         (declare (ignorable ,device ,renderer ,font-var))
                         ,@body)
         (renderer:release-renderer ,renderer)
         (assert-eql 0 (device:report-debug-messages ,device)))))

  (defun make-target (device width height)
    (device:make-offscreen-target device width height))

  (defun draw (renderer display-list target width height)
    (renderer:render-display-list renderer display-list (device:offscreen-target-view target)
                                  (* width +scale+) (* height +scale+) width height +scale+
                                  :clear-color '(0 0 0 1)))

  (defun target-pixels (device target)
    (device:read-pixels device target))

  (defun release-target (target)
    (device:release-offscreen-target target))

  (defmacro in-a-frame (&body body)
    `(progn ,@body))

  (defun system-coverage (run-font glyph x baseline width height)
    "What DirectWrite itself draws for GLYPH of RUN-FONT, with its origin at X and BASELINE (points,
y down, both whole pixels at +SCALE+), in a WIDTH by HEIGHT points bitmap at +SCALE+ pixels a point:
a byte of coverage for each pixel, row by row from the top. The atlas is held to this."
    (let* ((pixel-width (* width +scale+))
           (pixels (make-array (* pixel-width height +scale+) :element-type '(unsigned-byte 8)
                                                              :initial-element 0))
           (analysis (dwrite:make-glyph-run-analysis run-font glyph +scale+)))
      (unwind-protect
           (multiple-value-bind (left top right bottom) (dwrite:analysis-bounds analysis)
             (dwrite:analysis-alpha analysis left top right bottom pixels pixel-width
                                    (+ left (* x +scale+)) (+ top (* baseline +scale+))))
        (com:release analysis))
      pixels)))

#+linux
(progn
  (defvar *device* nil "The llvmpipe device the tests draw with, a debug context.")

  (defmacro with-text-scene ((device renderer font-var) &body body)
    ;; The debug context must find nothing wrong with what the renderer does.
    `(let* ((,device (or *device* (setf *device* (device:make-device :driver :software :debug t))))
            (,renderer (renderer:make-renderer ,device :capacity 1024 :scale +scale+))
            (,font-var (font:make-font "Liberation Sans" 24)))
       (unwind-protect (let ((,device ,device) (,renderer ,renderer) (,font-var ,font-var))
                         (declare (ignorable ,device ,renderer ,font-var))
                         ,@body)
         (renderer:release-renderer ,renderer)
         (assert-eql 0 (device:report-debug-messages ,device)))))

  (defun make-target (device width height)
    (device:make-offscreen-target device width height))

  (defun draw (renderer display-list target width height)
    (renderer:render-display-list renderer display-list (device:offscreen-target-framebuffer target)
                                  (* width +scale+) (* height +scale+) width height +scale+
                                  :clear-color '(0 0 0 1)))

  (defun target-pixels (device target)
    (device:read-pixels device target))

  (defun release-target (target)
    (device:release-offscreen-target target))

  (defmacro in-a-frame (&body body)
    `(progn ,@body))

  (defun system-coverage (run-font glyph x baseline width height)
    "What FreeType itself draws for GLYPH of RUN-FONT, with its origin at X and BASELINE (points,
y down, both whole pixels at +SCALE+), in a WIDTH by HEIGHT points bitmap at +SCALE+ pixels a point:
a byte of coverage for each pixel, row by row from the top. The atlas is held to this."
    (let* ((pixel-width (* width +scale+))
           (pixels (make-array (* pixel-width height +scale+) :element-type '(unsigned-byte 8)
                                                              :initial-element 0)))
      (posix:with-traps-masked
        (let ((face (pango:run-font-ft-face
                     run-font (* +scale+ (pango:run-font-size (pango:run-font-record run-font))))))
          (assert (zerop (pango:ft-load-glyph face glyph (logior pango:+load-no-hinting+
                                                                pango:+load-no-bitmap+))))
          (let ((slot (pango:face-glyph face)))
            (assert (zerop (pango:ft-render-glyph slot 0)))
            (let ((left (+ (round (* x +scale+)) (pango:slot-bitmap-left slot)))
                  (top (- (round (* baseline +scale+)) (pango:slot-bitmap-top slot))))
              (dotimes (row (pango:slot-bitmap-rows slot))
                (dotimes (column (pango:slot-bitmap-width slot))
                  (setf (aref pixels (+ (* (+ top row) pixel-width) left column))
                        (cffi:mem-ref (pango:slot-bitmap-buffer slot) :uint8
                                      (+ (* row (pango:slot-bitmap-pitch slot)) column)))))))))
      pixels)))

(defun render-text (device renderer display-list width height)
  "Draw DISPLAY-LIST at the scale the atlas was made for, on black, and return the pixels."
  (let ((target (make-target device (* width +scale+) (* height +scale+))))
    (unwind-protect
         (progn (draw renderer display-list target width height)
                (renderer:wait-for-last-frame renderer)
                (target-pixels device target))
      (release-target target))))

(defun lit-box (pixels width height)
  "The box (left top right bottom, in pixels) that holds every pixel that is not
black, or NIL if there is none."
  (let ((left width) (top height) (right -1) (bottom -1))
    (dotimes (y height)
      (dotimes (x width)
        (let ((i (* 4 (+ (* y width) x))))
          (when (or (plusp (aref pixels i)) (plusp (aref pixels (+ i 1))) (plusp (aref pixels (+ i 2))))
            (setf left (min left x) right (max right x)
                  top (min top y) bottom (max bottom y))))))
    (and (>= right 0) (list left top right bottom))))

(defun lit-count (pixels)
  (loop :for i :from 0 :below (length pixels) :by 4
        :count (or (plusp (aref pixels i)) (plusp (aref pixels (+ i 1))) (plusp (aref pixels (+ i 2))))))

;;; --- where the text lands ---

(define-test text-lands-where-it-was-measured ()
  (with-text-scene (device renderer font)
    (let* ((list (dl:make-display-list :capacity 64))
           (line (line:get-line font "Hello"))
           (width (line:text-line-width line))
           (x 20f0)
           (baseline 50f0))
      (assert-eql 5 (draw:push-line list (renderer:renderer-atlas renderer) line x baseline
                                    (dl:pack-color 255 255 255)))
      (destructuring-bind (left top right bottom)
          (lit-box (render-text device renderer list 160 80) (* 160 +scale+) (* 80 +scale+))
        (let ((margin 3))               ; pixels: bearings and antialiasing
          (assert-true (>= left (- (* x +scale+) margin)) left)
          (assert-true (<= right (+ (* (+ x width) +scale+) margin)) right)
          (assert-true (>= top (- (* (- baseline (line:text-line-ascent line)) +scale+) margin)) top)
          (assert-true (<= bottom (+ (* (+ baseline (line:text-line-descent line)) +scale+) margin))
                       bottom)
          ;; And it is not a speck: it fills most of the measured width.
          (assert-true (> (- right left) (* 0.8 width +scale+)) (- right left)))))))

;;; --- the baseline ---

(define-test every-glyph-is-drawn-where-the-system-draws-it ()
  ;; A glyph cut to the box of its own ink and set on a whole pixel is up to half a pixel off,
  ;; a different fraction for each glyph, so that some letters of a line stand a little higher
  ;; or lower than the rest. Drawn one at a time with the pen and the baseline on whole pixels,
  ;; each has to come out as the system (Core Graphics, or DirectWrite) draws it there. White on
  ;; black, so the red of a pixel
  ;; is the coverage.
  (with-text-scene (device renderer font)
    (let ((atlas (renderer:renderer-atlas renderer))
          (width 60) (height 60))
      (loop :for char :across "oeHxpgyjQ,;acsfl&@"
            :do (let* ((list (dl:make-display-list :capacity 8))
                       (line (line:get-line font (string char))))
                  (draw:push-line list atlas line 20f0 40f0 (dl:pack-color 255 255 255))
                  (let* ((pixels (render-text device renderer list width height))
                         (truth (system-coverage (aref (line:text-line-glyph-fonts line) 0)
                                                 (aref (line:text-line-glyphs line) 0)
                                                 20 40 width height))
                         (worst (loop :for i :below (length truth)
                                      :maximize (abs (- (aref pixels (+ (* 4 i) 2))
                                                        (aref truth i))))))
                    (assert-true (<= worst 8) char worst)))))))

(define-test a-baseline-between-two-pixel-rows-moves-the-whole-line-together ()
  ;; A line whose baseline is not on a pixel row is set on one row or the next, all of it: every
  ;; glyph is rounded the same way, even when the baseline is exactly half way between the rows,
  ;; where rounding each glyph's own sum would send some of them each way.
  (with-text-scene (device renderer font)
    (let ((atlas (renderer:renderer-atlas renderer))
          (line (line:get-line font "Hxopgy,jQ")))
      (flet ((drawn (baseline)
               (let ((list (dl:make-display-list :capacity 32)))
                 (draw:push-line list atlas line 20f0 (float baseline 1f0)
                                 (dl:pack-color 255 255 255))
                 (render-text device renderer list 160 60))))
        (dolist (baseline '(40.25 40.75 40.1 40.3 40.6 40.9))
          (let ((here (drawn baseline))
                (above (drawn (/ (floor (* baseline +scale+)) (float +scale+))))
                (below (drawn (/ (ceiling (* baseline +scale+)) (float +scale+)))))
            (assert-true (or (equalp here above) (equalp here below)) baseline)))))))

(define-test text-is-drawn-in-its-colour-with-full-coverage-in-the-stems ()
  (with-text-scene (device renderer font)
    (let ((list (dl:make-display-list :capacity 64)))
      (draw:push-line list (renderer:renderer-atlas renderer) (line:get-line font "HI") 10f0 40f0
                      (dl:pack-color 255 128 0))
      (let* ((pixels (render-text device renderer list 80 60))
             (full (loop :for i :from 0 :below (length pixels) :by 4
                         :thereis (and (= 255 (aref pixels (+ i 2)))     ; red
                                       (= 128 (aref pixels (+ i 1)))     ; green
                                       (= 0 (aref pixels i))))))         ; blue
        (assert-true full)))))

;;; --- text turned a quarter ---

(defun lit-crop (pixels width height)
  "The red of every pixel in the lit box of PIXELS (WIDTH by HEIGHT pixels), as a 2D array of rows,
and the lit box."
  (destructuring-bind (left top right bottom) (lit-box pixels width height)
    (let ((crop (make-array (list (1+ (- bottom top)) (1+ (- right left))))))
      (dotimes (row (array-dimension crop 0))
        (dotimes (column (array-dimension crop 1))
          (setf (aref crop row column)
                (aref pixels (+ 2 (* 4 (+ (* (+ top row) width) left column)))))))
      (values crop (list left top right bottom)))))

(defun turned-crop (crop turn)
  "CROP turned a quarter: to the left if TURN is :up, to the right if it is :down."
  (destructuring-bind (rows columns) (array-dimensions crop)
    (let ((turned (make-array (list columns rows))))
      (dotimes (row columns turned)
        (dotimes (column rows)
          (setf (aref turned row column)
                (ecase turn
                  (:up (aref crop column (- columns 1 row)))
                  (:down (aref crop (- rows 1 column) row)))))))))

(define-test turned-text-is-the-upright-texts-pixels-turned ()
  ;; Each glyph of a turned line is the bitmap of the upright one, read turned in the shader: on whole
  ;; pixels, what is drawn is exactly the upright line's pixels turned a quarter, and it starts at the
  ;; point it was given, reading up (the letters' tops to the left) or down (to the right).
  (with-text-scene (device renderer font)
    (let* ((atlas (renderer:renderer-atlas renderer))
           (line (line:get-line font "Hgy,"))
           (size 160)
           (pixels (* size +scale+)))
      (flet ((drawn (x baseline turn)
               (let ((list (dl:make-display-list :capacity 16)))
                 (draw:push-line list atlas line x baseline (dl:pack-color 255 255 255) turn)
                 (lit-crop (render-text device renderer list size size) pixels pixels))))
        (let ((upright (drawn 20f0 50f0 nil))
              (ascent (line:text-line-ascent line))
              (descent (line:text-line-descent line))
              (long (line:text-line-width line))
              (margin 3))
          (dolist (turn '(:up :down))
            (multiple-value-bind (crop box) (drawn 80f0 80f0 turn)
              (assert-equalp (turned-crop upright turn) crop turn)
              (destructuring-bind (left top right bottom) box
                (multiple-value-bind (above below) (if (eq turn :up)
                                                       (values ascent descent)
                                                       (values descent ascent))
                  (assert-true (>= left (- (* (- 80 above) +scale+) margin)) turn left)
                  (assert-true (<= right (+ (* (+ 80 below) +scale+) margin)) turn right))
                (if (eq turn :up)
                    (assert-true (and (<= bottom (+ (* 80 +scale+) margin))
                                      (>= top (- (* (- 80 long) +scale+) margin)))
                                 turn top bottom)
                    (assert-true (and (>= top (- (* 80 +scale+) margin))
                                      (<= bottom (+ (* (+ 80 long) +scale+) margin)))
                                 turn top bottom))))))))))

(define-test text-in-another-script-draws-with-a-font-that-has-it ()
  (with-text-scene (device renderer font)
    (let ((list (dl:make-display-list :capacity 64)))
      (assert-eql 5 (draw:push-line list (renderer:renderer-atlas renderer)
                                    (line:get-line font "こんにちは") 10f0 40f0
                                    (dl:pack-color 255 255 255)))
      (assert-true (> (lit-count (render-text device renderer list 160 60)) 200)))))

;;; --- the atlas ---

(define-test a-space-adds-no-command ()
  (with-text-scene (device renderer font)
    (let ((list (dl:make-display-list :capacity 64)))
      (assert-eql 2 (draw:push-line list (renderer:renderer-atlas renderer)
                                    (line:get-line font "a b") 0f0 20f0 #xFFFFFFFF))
      (assert-eql 2 (dl:display-list-count list)))))

(define-test glyphs-are-rasterized-once ()
  (with-text-scene (device renderer font)
    (let ((list (dl:make-display-list :capacity 64))
          (atlas (renderer:renderer-atlas renderer))
          (line (line:get-line font "Hello")))
      (draw:push-line list atlas line 0f0 20f0 #xFFFFFFFF)
      (let ((count (atlas:glyph-atlas-count atlas)))
        ;; H e l l o: the two l are one glyph.
        (assert-eql 4 count)
        (draw:push-line list atlas line 0f0 50f0 #xFFFFFFFF)
        (assert-eql count (atlas:glyph-atlas-count atlas))))))

(define-test the-same-glyph-has-the-same-index ()
  (with-text-scene (device renderer font)
    (let ((list (dl:make-display-list :capacity 64)))
      (draw:push-line list (renderer:renderer-atlas renderer) (line:get-line font "ll") 0f0 20f0
                      #xFFFFFFFF)
      (assert-eql (dl:display-list-parameter list 0) (dl:display-list-parameter list 1))
      (assert-eql dl:+command-glyph+ (dl:display-list-kind list 0)))))

(define-test a-full-atlas-is-an-error ()
  (with-text-scene (device renderer font)
    (let ((tiny (atlas:make-glyph-atlas device :width 24 :height 24 :capacity 64 :scale +scale+))
          (line (line:get-line font "WMBQ@")))
      (assert-error 'atlas:glyph-atlas-full
                    (dotimes (i (line:text-line-glyph-count line))
                      (atlas:atlas-glyph-index tiny
                                               (aref (line:text-line-glyph-fonts line) i)
                                               (aref (line:text-line-glyphs line) i)))))))

(define-test an-atlas-with-no-room-for-more-glyphs-says-so ()
  (with-text-scene (device renderer font)
    (let ((tiny (atlas:make-glyph-atlas device :width 1024 :height 1024 :capacity 2 :scale +scale+))
          (line (line:get-line font "abc")))
      (assert-error 'atlas:glyph-atlas-full
                    (dotimes (i 3)
                      (atlas:atlas-glyph-index tiny
                                               (aref (line:text-line-glyph-fonts line) i)
                                               (aref (line:text-line-glyphs line) i)))))))

;;; --- allocation ---
;;;
;;; The frame loop is a function compiled with this file, not a test body (see the
;;; note in the renderer tests).

(defun draw-text-frames (renderer display-list target lines count)
  (let ((atlas (renderer:renderer-atlas renderer)))
    (dotimes (frame count)
      (in-a-frame
        (dl:clear-display-list display-list)
        (let ((y 24f0))
          (declare (single-float y))
          (dolist (line lines)
            (draw:push-line display-list atlas line 10f0 y #xFFFFFFFF)
            (incf y 22f0)))
        (draw renderer display-list target 400 200)))
    (renderer:wait-for-last-frame renderer)))

(define-test drawing-text-already-seen-allocates-nothing ()
  (with-text-scene (device renderer font)
    (let* ((target (make-target device (* 400 +scale+) (* 200 +scale+)))
           (display-list (dl:make-display-list :capacity 512))
           (lines (list (line:get-line font "The quick brown fox")
                        (line:get-line font "jumps over the lazy dog")
                        (line:get-line font "0123456789 !@#$%"))))
      (unwind-protect
           (progn
             ;; Warm up: the first frame rasterizes every glyph.
             (draw-text-frames renderer display-list target lines 5)
             (let ((glyphs (atlas:glyph-atlas-count (renderer:renderer-atlas renderer)))
                   (before (sb-ext:get-bytes-consed)))
               (draw-text-frames renderer display-list target lines 1500)
               (let ((delta (- (sb-ext:get-bytes-consed) before)))
                 (assert-eql glyphs (atlas:glyph-atlas-count (renderer:renderer-atlas renderer)))
                 ;; 1500 frames of about 60 glyphs: 90,000 glyph commands. Even two bytes
                 ;; each would be 180 KB, and a region is about 64 KB, so allow 150 KB.
                 (assert-true (< delta 150000) delta))))
        (release-target target)))))
