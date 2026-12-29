(defpackage #:almighty-bolt/t/render/renderer
  (:use #:cl #:lisp-unit2)
  (:local-nicknames #+darwin (#:objc #:almighty-bolt/platform/macos/objc)
                    #+darwin (#:device #:almighty-bolt/render/metal/device)
                    #+darwin (#:target #:almighty-bolt/render/metal/target)
                    #+darwin (#:renderer #:almighty-bolt/render/metal/renderer)
                    #+darwin (#:image-atlas #:almighty-bolt/render/metal/image-atlas)
                    #+darwin (#:image-file #:almighty-bolt/render/image-file)
                    #+win32 (#:device #:almighty-bolt/render/d3d11/device)
                    #+win32 (#:renderer #:almighty-bolt/render/d3d11/renderer)
                    #+win32 (#:image-atlas #:almighty-bolt/render/d3d11/image-atlas)
                    #+win32 (#:image-file #:almighty-bolt/platform/windows/wic)
                    #+linux (#:device #:almighty-bolt/render/gl/device)
                    #+linux (#:renderer #:almighty-bolt/render/gl/renderer)
                    #+linux (#:image-atlas #:almighty-bolt/render/gl/image-atlas)
                    #+linux (#:image-file #:almighty-bolt/platform/linux/image-file)
                    (#:dl #:almighty-bolt/display-list)
                    (#:image #:almighty-bolt/image)
                    (#:png #:almighty-bolt/machine/png)))

(in-package #:almighty-bolt/t/render/renderer)

;;; These draw with the GPU into an off-screen texture and read the pixels back, so they need a
;;; GPU but no window: Metal's on macOS, Direct3D 11's WARP on Windows, and OpenGL's llvmpipe on
;;; Linux (both renderers in software, which every such system has and which draw the same pixels on
;;; every machine). The same tests run on all, so the renderers draw the same pixels. Most check
;;; exact pixels worked out by hand; one compares with a golden image.

(defparameter *clear* '(0.1d0 0.1d0 0.15d0 1d0)
  "The background: 26, 26, 38 as bytes.")

;;; --- what differs between the renderers: making one, and drawing into a target that is read back ---

#+darwin
(progn
  (defmacro with-renderer ((device renderer &key (capacity 1024)) &body body)
    `(objc:with-masked-float-traps
       (objc:with-autorelease-pool
         (let* ((,device (device:default-device))
                (,renderer (renderer:make-renderer ,device target:+pixel-format-bgra8-unorm+
                                                   :capacity ,capacity)))
           ,@body))))

  (defun make-target (device width height)
    (target:make-offscreen-target device width height :clear-color *clear*))

  (defun draw (renderer display-list target width height scale)
    (renderer:render-display-list renderer display-list (target:offscreen-target-descriptor target)
                                  0 width height scale))

  (defun target-pixels (device target)
    (declare (ignore device))
    (target:read-pixels target))

  (defun release-target (target)
    (declare (ignore target))
    nil))

#+win32
(progn
  (defvar *device* nil "The WARP device the tests draw with, with the debug layer if it is installed.")

  (defmacro with-renderer ((device renderer &key (capacity 1024)) &body body)
    ;; Every call the renderer makes is checked by the debug layer, which must find nothing.
    `(let* ((,device (or *device* (setf *device* (device:make-device :driver :warp :debug t))))
            (,renderer (renderer:make-renderer ,device :capacity ,capacity)))
       ;; Bound again inside, so that a test's body can start with declarations.
       (unwind-protect (let ((,device ,device) (,renderer ,renderer)) ,@body)
         (renderer:release-renderer ,renderer)
         (assert-eql 0 (device:report-debug-messages ,device)))))

  (defun make-target (device width height)
    (device:make-offscreen-target device width height))

  (defun draw (renderer display-list target width height scale)
    (renderer:render-display-list renderer display-list (device:offscreen-target-view target)
                                  (round (* width scale)) (round (* height scale)) width height scale
                                  :clear-color *clear*))

  (defun target-pixels (device target)
    (device:read-pixels device target))

  (defun release-target (target)
    (device:release-offscreen-target target)))

#+linux
(progn
  (defvar *device* nil "The llvmpipe device the tests draw with, a debug context.")

  (defmacro with-renderer ((device renderer &key (capacity 1024)) &body body)
    ;; The debug context must find nothing wrong with what the renderer does.
    `(let* ((,device (or *device* (setf *device* (device:make-device :driver :software :debug t))))
            (,renderer (renderer:make-renderer ,device :capacity ,capacity)))
       (unwind-protect (let ((,device ,device) (,renderer ,renderer)) ,@body)
         (renderer:release-renderer ,renderer)
         (assert-eql 0 (device:report-debug-messages ,device)))))

  (defun make-target (device width height)
    (device:make-offscreen-target device width height))

  (defun draw (renderer display-list target width height scale)
    (renderer:render-display-list renderer display-list (device:offscreen-target-framebuffer target)
                                  (round (* width scale)) (round (* height scale)) width height scale
                                  :clear-color *clear*))

  (defun target-pixels (device target)
    (device:read-pixels device target))

  (defun release-target (target)
    (device:release-offscreen-target target)))

(defun render-scene (device renderer display-list width height scale)
  "Draw DISPLAY-LIST at SCALE pixels per point into a fresh target and return its pixels."
  (let ((target (make-target device (* width scale) (* height scale))))
    (unwind-protect
         (progn (draw renderer display-list target width height scale)
                (renderer:wait-for-last-frame renderer)
                (target-pixels device target))
      (release-target target))))

(defun pixel (pixels width x y)
  "The (red green blue alpha) of the pixel at X, Y."
  (let ((i (* 4 (+ (* y width) x))))
    (list (aref pixels (+ i 2)) (aref pixels (+ i 1)) (aref pixels i) (aref pixels (+ i 3)))))

(defparameter +background+ '(26 26 38 255))
(defparameter +red+ '(255 0 0 255))
(defparameter +blue+ '(0 0 255 255))

(defun near (expected actual &optional (tolerance 2))
  (every (lambda (e a) (<= (abs (- e a)) tolerance)) expected actual))

;;; --- exact pixels ---

(define-test an-empty-display-list-draws-only-the-background ()
  (with-renderer (device renderer)
    (let ((pixels (render-scene device renderer (dl:make-display-list :capacity 4) 16 8 1)))
      (assert-equal +background+ (pixel pixels 16 0 0))
      (assert-equal +background+ (pixel pixels 16 15 7)))))

(define-test a-rectangle-edge-lands-on-the-pixel-boundary ()
  ;; A rectangle at 10, 10 of 40 by 30 points. At one pixel a point its left
  ;; pixel is 10 and its right is 49; at two pixels a point they are 20 and 99.
  ;; This checks both the geometry and the scale.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rect list 10 10 40 30 (dl:pack-color 255 0 0))
      (let ((pixels (render-scene device renderer list 128 96 1)))
        (assert-equal +background+ (pixel pixels 128 9 20))
        (assert-equal +red+ (pixel pixels 128 10 20))
        (assert-equal +red+ (pixel pixels 128 49 20))
        (assert-equal +background+ (pixel pixels 128 50 20))
        (assert-equal +background+ (pixel pixels 128 20 9))
        (assert-equal +red+ (pixel pixels 128 20 10))
        (assert-equal +red+ (pixel pixels 128 20 39))
        (assert-equal +background+ (pixel pixels 128 20 40)))
      (let ((pixels (render-scene device renderer list 128 96 2)))
        (assert-equal +background+ (pixel pixels 256 19 40))
        (assert-equal +red+ (pixel pixels 256 20 40))
        (assert-equal +red+ (pixel pixels 256 99 40))
        (assert-equal +background+ (pixel pixels 256 100 40))
        (assert-equal +red+ (pixel pixels 256 40 79))
        (assert-equal +background+ (pixel pixels 256 40 80))))))

(define-test a-rounded-corner-is-cut-away ()
  ;; 50 by 40 points at 60, 10 with a radius of 12: the very corner is not
  ;; covered, the middle of each straight edge and the centre are.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rounded-rect list 60 10 50 40 12 (dl:pack-color 0 0 255))
      (let ((pixels (render-scene device renderer list 128 96 1)))
        (assert-equal +background+ (pixel pixels 128 60 10))
        (assert-equal +background+ (pixel pixels 128 109 10))
        (assert-equal +background+ (pixel pixels 128 60 49))
        (assert-equal +background+ (pixel pixels 128 109 49))
        (assert-equal +blue+ (pixel pixels 128 85 10))
        (assert-equal +blue+ (pixel pixels 128 60 30))
        (assert-equal +blue+ (pixel pixels 128 85 30))))))

(define-test a-stroke-is-the-edge-of-a-rounded-rectangle-inside-it ()
  ;; 50 by 40 points at 60, 10, a stroke 2 points wide: the two rows and columns at each edge are
  ;; covered, what is inside them is not, and nothing outside.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rounded-stroke list 60 10 50 40 6 2 (dl:pack-color 255 0 0))
      (let ((pixels (render-scene device renderer list 128 96 1)))
        (assert-equal +red+ (pixel pixels 128 85 10))
        (assert-equal +red+ (pixel pixels 128 85 11))
        (assert-equal +red+ (pixel pixels 128 60 30))
        (assert-equal +red+ (pixel pixels 128 109 30))
        (assert-equal +red+ (pixel pixels 128 85 49))
        (assert-equal +background+ (pixel pixels 128 85 13))
        (assert-equal +background+ (pixel pixels 128 85 30))
        (assert-equal +background+ (pixel pixels 128 85 8))
        (assert-eql 2f0 (dl:stroke-width-of (dl:display-list-kind list 0)))))))

(define-test a-radius-larger-than-the-shape-is-limited-to-the-shape ()
  ;; A 20 by 20 square with a radius of 100 becomes a circle, not nothing.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rounded-rect list 10 10 20 20 100 (dl:pack-color 255 0 0))
      (let ((pixels (render-scene device renderer list 64 48 1)))
        (assert-equal +red+ (pixel pixels 64 20 20))
        (assert-equal +background+ (pixel pixels 64 10 10))))))

;;; --- shadows ---

(defun normal-below (z)
  "The share of a standard normal distribution below Z (Abramowitz and Stegun 7.1.26, to 1.5e-7)."
  (let* ((x (/ (abs z) (sqrt 2d0)))
         (k (/ 1 (+ 1 (* 0.3275911d0 x))))
         (erf (- 1 (* k (+ 0.254829592d0
                           (* k (+ -0.284496736d0
                                   (* k (+ 1.421413741d0
                                           (* k (+ -1.453152027d0 (* k 1.061405429d0))))))))
                      (exp (- (* x x)))))))
    (if (minusp z) (* 0.5d0 (- 1 erf)) (* 0.5d0 (+ 1 erf)))))

(defun coverage (pixel)
  "How much of a white shadow covers PIXEL, over the background, from its red."
  (/ (- (first pixel) 26) (- 255 26d0)))

(define-test a-shadow-is-its-rectangle-blurred-as-a-design-tool-blurs-it ()
  ;; A white shadow of the square 40, 40 of 120, blurred by 16: a Gaussian whose standard deviation is
  ;; half the blur, 8. Across the middle of a side, far from the corners, the coverage a point d
  ;; outside the edge is the normal distribution's share below -d/8: a half at the edge, and about
  ;; 0.16 a deviation out. It reaches no further than a blur and a half, and every side is alike.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-shadow list 40 40 120 120 0 16 (dl:pack-color 255 255 255))
      (let ((pixels (render-scene device renderer list 200 200 1)))
        (flet ((at (x y) (coverage (pixel pixels 200 x y))))
          (loop :for column :from 24 :to 56
                ;; The middle of the pixel, from the left edge, outward.
                :for d = (- 40 (+ column 0.5d0))
                :do (assert-true (< (abs (- (at column 100) (normal-below (/ (- d) 8)))) 0.02)
                                 column (at column 100) (normal-below (/ (- d) 8))))
          (assert-true (< (abs (- 0.5 (/ (+ (at 39 100) (at 40 100)) 2))) 0.01))
          ;; The other sides, the same at the same distance.
          (loop :for k :from 0 :to 20
                :do (let ((left (at (- 40 k) 100)))
                      (assert-true (< (abs (- left (at (+ 159 k) 100))) 0.01) k)
                      (assert-true (< (abs (- left (at 100 (- 40 k)))) 0.01) k)
                      (assert-true (< (abs (- left (at 100 (+ 159 k)))) 0.01) k)))
          ;; Past a blur and a half (24) and a pixel, nothing at all.
          (assert-equal +background+ (pixel pixels 200 14 100))
          (assert-equal +background+ (pixel pixels 200 100 185)))))))

(define-test a-shadow-has-its-rectangles-round-corners-and-unblurred-is-the-rectangle ()
  (with-renderer (device renderer)
    ;; With corners of 40, little reaches the corner of the square.
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-shadow list 40 40 120 120 40 4 (dl:pack-color 255 255 255))
      (let ((pixels (render-scene device renderer list 200 200 1)))
        (assert-true (< (coverage (pixel pixels 200 44 44)) 0.05) (pixel pixels 200 44 44))
        (assert-true (> (coverage (pixel pixels 200 100 44)) 0.95) (pixel pixels 200 100 44))))
    ;; Blurred by nothing it is the rounded rectangle itself; by less than a pixel, the same but
    ;; for a level of an edge's antialiasing, its quad being a little larger.
    (dolist (blur '(0 0.4))
      (let ((shadow (dl:make-display-list :capacity 4))
            (shape (dl:make-display-list :capacity 4)))
        (dl:push-shadow shadow 20 20 60 40 12 blur (dl:pack-color 255 0 0))
        (dl:push-rounded-rect shape 20 20 60 40 12 (dl:pack-color 255 0 0))
        (let ((a (render-scene device renderer shape 100 80 1))
              (b (render-scene device renderer shadow 100 80 1)))
          (if (zerop blur)
              (assert-equalp a b)
              (assert-true (every (lambda (x y) (<= (abs (- x y)) 2)) a b))))))))

;;; --- dashed strokes ---

(define-test a-dashed-stroke-is-on-for-its-dash-and-off-for-its-gap-clockwise-round-the-edge ()
  ;; The square 40, 40 of 120, a stroke 2 wide dashed 10 on and 10 off from the left end of its top
  ;; side, clockwise. Without corners each side is 120, so every side starts on a dash.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rounded-stroke list 40 40 120 120 0 2 (dl:pack-color 255 0 0) 10 10)
      (assert-equal '(10f0 10f0) (multiple-value-list
                                  (dl:stroke-dash-of (dl:display-list-extra list 0))))
      (let ((pixels (render-scene device renderer list 200 200 1)))
        (flet ((on (x y) (equal +red+ (pixel pixels 200 x y)))
               (off (x y) (equal +background+ (pixel pixels 200 x y))))
          ;; Along the top, left to right; down the right; along the bottom, right to left; up the
          ;; left. A dash ends sharply on its pixel's edge.
          (assert-true (and (on 45 40) (on 49 41) (off 50 40) (off 55 40) (on 65 40)))
          (assert-true (and (on 159 45) (off 159 55) (on 158 65)))
          (assert-true (and (on 154 159) (off 144 159) (on 134 158)))
          (assert-true (and (on 40 154) (off 40 144) (on 41 134)))
          ;; Inside the stroke, nothing.
          (assert-true (off 45 43))))))
  ;; With corners of 20 each side is 80 and each corner a quarter circle, 31.4: the dashes carry on
  ;; round them, so where a later side is on is where the arcs' lengths put it.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rounded-stroke list 40 40 120 120 20 2 (dl:pack-color 255 0 0) 10 10)
      (let ((pixels (render-scene device renderer list 200 200 1)))
        (flet ((on (x y) (equal +red+ (pixel pixels 200 x y)))
               (off (x y) (equal +background+ (pixel pixels 200 x y))))
          (assert-true (and (on 159 74) (off 159 84)))
          (assert-true (and (on 100 159) (on 95 159) (off 90 159) (off 85 159)))
          (assert-true (and (off 40 100) (on 40 105) (off 40 96) (on 40 108)))))))
  ;; A gap of its own, 10.75 after a dash of 10: the second dash starts at 20.75, a quarter of the
  ;; way into the pixel whose middle is at 20.5, which is a quarter covered.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rounded-stroke list 40 40 120 120 0 2 (dl:pack-color 255 0 0) 10 10.75)
      (let ((pixels (render-scene device renderer list 200 200 1)))
        (assert-equal +red+ (pixel pixels 200 45 40))
        (assert-equal +background+ (pixel pixels 200 55 40))
        (assert-equal +background+ (pixel pixels 200 59 40))
        (assert-true (near (list (round (+ 26 (* 0.25 229))) 0 0) (butlast (pixel pixels 200 60 40)) 30)
                     (pixel pixels 200 60 40))
        (assert-equal +red+ (pixel pixels 200 66 40))))))

;;; --- blending and antialiasing ---

(define-test an-edge-in-the-middle-of-a-pixel-is-half-covered ()
  ;; The rectangle starts half way through pixel 10, so that pixel is half red
  ;; over the background: 0.5 * 255 + 0.5 * 26 = 140 red, 13 green, 19 blue.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rect list 10.5 10 40 30 (dl:pack-color 255 0 0))
      (let ((pixels (render-scene device renderer list 128 96 1)))
        (assert-true (near '(140 13 19 255) (pixel pixels 128 10 20)) (pixel pixels 128 10 20))
        (assert-equal +red+ (pixel pixels 128 11 20))
        (assert-equal +background+ (pixel pixels 128 9 20))))))

(define-test translucent-colours-blend-with-what-is-under-them ()
  ;; Green at half alpha over the background, and over solid blue.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rect list 0 0 32 16 (dl:pack-color 0 0 255))
      (dl:push-rect list 16 0 32 16 (dl:pack-color 0 255 0 128))
      (let ((pixels (render-scene device renderer list 64 16 1)))
        (assert-true (near '(0 128 127 255) (pixel pixels 64 20 8)) (pixel pixels 64 20 8))
        (assert-true (near '(13 141 19 255) (pixel pixels 64 40 8)) (pixel pixels 64 40 8))))))

(define-test later-commands-draw-over-earlier-ones ()
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rect list 0 0 16 16 (dl:pack-color 255 0 0))
      (dl:push-rect list 8 0 16 16 (dl:pack-color 0 0 255))
      (let ((pixels (render-scene device renderer list 32 16 1)))
        (assert-equal +red+ (pixel pixels 32 4 8))
        (assert-equal +blue+ (pixel pixels 32 12 8))
        (assert-equal +blue+ (pixel pixels 32 20 8))))))

;;; --- the renderer ---

(define-test commands-beyond-the-renderers-capacity-are-an-error ()
  (with-renderer (device renderer :capacity 2)
    (let ((list (dl:make-display-list :capacity 4)))
      (dotimes (i 3) (dl:push-rect list 0 0 4 4 (dl:pack-color 255 0 0)))
      (assert-error 'error (render-scene device renderer list 16 16 1)))))

(define-test the-renderer-times-itself ()
  (with-renderer (device renderer)
    (assert-true (plusp (renderer:renderer-shader-compile-ns renderer)))
    (assert-true (plusp (renderer:renderer-pipeline-ns renderer)))
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rect list 0 0 4 4 (dl:pack-color 255 0 0))
      (render-scene device renderer list 16 16 1)
      ;; Only Metal's renderer measures the GPU's time yet.
      #+darwin (assert-true (plusp (renderer:last-frame-gpu-ns renderer))))))

;;; --- images ---

(defun test-texel (x y)
  "The colour, unmultiplied, of the texel at X, Y of the four by four test image: no two alike, red
and blue never equal, so that a picture turned, flipped or with its channels swapped differs; the
texel at 1, 2 is half transparent."
  (list (+ 10 (* 60 x)) (+ 20 (* 60 y)) (- 240 (* 50 x) (* 15 y)) (if (and (= x 1) (= y 2)) 128 255)))

(defun test-image ()
  (let ((pixels (make-array 64 :element-type '(unsigned-byte 8))))
    (dotimes (y 4 (image:make-image 4 4 pixels :scale 2))
      (dotimes (x 4)
        (replace pixels (test-texel x y) :start1 (* 4 (+ x (* 4 y))))))))

(defun over-background (color alpha)
  "COLOR (three channels, unmultiplied) at ALPHA (0 to 255) over the background."
  (mapcar (lambda (c b) (round (+ (* c alpha) (* b (- 255 alpha))) 255))
          (append color (list 255)) +background+))

(defun drawn-image (renderer list image x y w h &optional tint)
  (dl:push-image list x y w h (image-atlas:atlas-image-index (renderer:renderer-images renderer) image)
                 (or tint (dl:pack-color 255 255 255)) (and tint t)))

(define-test an-image-at-its-own-size-is-its-pixels-one-for-one ()
  ;; The four by four image at two pixels a point is two points square. Drawn at 1, 1 on a target of
  ;; two pixels a point, each pixel is a texel's centre, so the filter gives each texel exactly:
  ;; the picture the right way round, its channels in place, and the half transparent texel
  ;; premultiplied once, not twice. Round it, the background is untouched.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4))
          (image (test-image)))
      (drawn-image renderer list image 1 1 2 2)
      (let ((pixels (render-scene device renderer list 4 4 2)))
        (dotimes (y 4)
          (dotimes (x 4)
            (destructuring-bind (r g b a) (test-texel x y)
              (assert-true (near (over-background (list r g b) a) (pixel pixels 8 (+ 2 x) (+ 2 y)) 1)
                           x y (pixel pixels 8 (+ 2 x) (+ 2 y))))))
        (dolist (place '((1 2) (6 2) (2 1) (2 6) (1 1) (6 6)))
          (assert-equal +background+ (pixel pixels 8 (first place) (second place)) place))))))

(define-test an-image-drawn-larger-is-filtered-without-the-image-beside-it ()
  ;; A white image first, so that the test image lies beside it in the atlas, then the test image
  ;; drawn at four times its own size, two pixels to a texel at one pixel a point. A pixel at the
  ;; image's edge is a quarter texel from the texel's centre, towards the edge: kept inside the
  ;; image's box, it is that texel. Inside, between two texels' centres, the filter mixes them.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4))
          (white (image:make-image 4 4 (make-array 64 :element-type '(unsigned-byte 8)
                                                      :initial-element 255)))
          (image (test-image)))
      (drawn-image renderer list white 0 0 1 1)
      (drawn-image renderer list image 0 0 8 8)
      (let ((pixels (render-scene device renderer list 8 8 1)))
        (assert-equal (append (butlast (test-texel 0 0)) '(255)) (pixel pixels 8 0 0))
        (assert-equal (append (butlast (test-texel 3 0)) '(255)) (pixel pixels 8 7 0))
        (assert-equal (append (butlast (test-texel 0 3)) '(255)) (pixel pixels 8 0 7))
        (assert-equal (append (butlast (test-texel 3 3)) '(255)) (pixel pixels 8 7 7))
        ;; Pixel 1 is three quarters of texel 0 and a quarter of texel 1, across.
        (assert-true (near (list (round (+ (* 3/4 10) (* 1/4 70))) 20 (round (+ (* 3/4 240) (* 1/4 190))) 255)
                           (pixel pixels 8 1 0) 1)
                     (pixel pixels 8 1 0))))))

(define-test a-tinted-image-is-its-alpha-in-the-tint ()
  ;; Tinted, as an icon is, the image's own colours are gone: each texel is the tint, as opaque as
  ;; the texel.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (drawn-image renderer list (test-image) 1 1 2 2 (dl:pack-color 0 0 255))
      (let ((pixels (render-scene device renderer list 4 4 2)))
        (assert-equal +blue+ (pixel pixels 8 2 2))
        (assert-equal +blue+ (pixel pixels 8 5 5))
        (assert-true (near (over-background '(0 0 255) 128) (pixel pixels 8 3 4) 1)
                     (pixel pixels 8 3 4))))))

(define-test an-images-colour-is-the-same-as-a-rectangles ()
  ;; An image's pixel and a rectangle given the same colour read back the same: the image is not
  ;; put through a colour space the rest is not.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4))
          (image (image:make-image 1 1 (coerce '(200 120 40 255) '(vector (unsigned-byte 8))))))
      (drawn-image renderer list image 0 0 2 2)
      (dl:push-rect list 2 0 2 2 (dl:pack-color 200 120 40))
      (let ((pixels (render-scene device renderer list 4 2 1)))
        (assert-equal '(200 120 40 255) (pixel pixels 4 0 0))
        (assert-equal (pixel pixels 4 3 1) (pixel pixels 4 0 0))))))

(define-test a-png-file-reads-as-its-pixels-on-every-platform ()
  ;; t/fixtures/images/test-image@2x.png is the test image, written once by the PNG writer of macOS
  ;; (zlib's): read by Core Graphics or by WIC it is the same image, premultiplied, within the
  ;; rounding of the half transparent texel, so the reading does not lean on the writing.
  (let ((read (image-file:load-image (asdf:system-relative-pathname
                                      "almighty-bolt" "t/fixtures/images/test-image@2x.png"))))
    (assert-equal '(4 4 2f0) (list (image:image-pixel-width read) (image:image-pixel-height read)
                                   (image:image-scale read)))
    (assert-true (every (lambda (a b) (<= (abs (- a b)) 1))
                        (image:image-pixels (test-image)) (image:image-pixels read))
                 (image:image-pixels read))))

(define-test an-image-file-reads-as-its-pixels-and-its-name-gives-its-scale ()
  ;; The test image written as a PNG (blue, green, red and alpha, as the writer takes them) and
  ;; read back is the same image: the same size and, premultiplied, the same pixels, within the
  ;; rounding of the half transparent one. Named @2x, it is two pixels a point; named plainly, one,
  ;; unless it is told otherwise.
  (let ((bgra (make-array 64 :element-type '(unsigned-byte 8)))
        (directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "almighty-bolt-images-~d/" (get-universal-time))
                                     (uiop:temporary-directory)))))
    (dotimes (y 4)
      (dotimes (x 4)
        (destructuring-bind (r g b a) (test-texel x y)
          (replace bgra (list b g r a) :start1 (* 4 (+ x (* 4 y)))))))
    (unwind-protect
         (let ((plain (merge-pathnames "probe.png" directory))
               (double (merge-pathnames "probe@2x.png" directory))
               (made (test-image)))
           (ensure-directories-exist directory)
           (png:write-png plain 4 4 bgra)
           (png:write-png double 4 4 bgra)
           (let ((read (image-file:load-image double)))
             (assert-equal 4 (image:image-pixel-width read))
             (assert-equal 4 (image:image-pixel-height read))
             (assert-equal 2f0 (image:image-scale read))
             (assert-true (every (lambda (a b) (<= (abs (- a b)) 1))
                                 (image:image-pixels made) (image:image-pixels read))
                          (image:image-pixels read)))
           (assert-equal 1f0 (image:image-scale (image-file:load-image plain)))
           (assert-equal 3f0 (image:image-scale (image-file:load-image plain :scale 3))))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(define-test a-file-that-is-not-an-image-says-so ()
  (let ((source (asdf:system-relative-pathname "almighty-bolt" "almighty-bolt.asd")))
    (assert-error 'error (image-file:load-image source))
    (assert-error 'error (image-file:load-image (merge-pathnames "no-such-image.png" source)))
    (handler-case (image-file:load-image source)
      (error (e) (assert-true (search "is not an image" (princ-to-string e)))))))

(define-test an-atlas-too-small-for-an-image-says-so ()
  (with-renderer (device renderer)
    (declare (ignore renderer))
    (let ((small (image-atlas:make-image-atlas device :size 3)))
      (assert-error 'image:image-too-large (image-atlas:atlas-image-index small (test-image))))))

;;; --- a golden image ---
;;;
;;; The picture in t/golden/shapes.ppm was made by REGENERATE-GOLDEN and looked
;;; at. Another GPU may antialias a pixel a little differently, so the comparison
;;; allows a small difference in each channel.

(defun golden-path ()
  (asdf:system-relative-pathname "almighty-bolt/tests" "t/golden/shapes.ppm"))

(defun shapes-scene ()
  "A red rectangle, a blue rounded one, and a translucent green pill over both."
  (let ((list (dl:make-display-list :capacity 8)))
    (dl:push-rect list 10 10 40 30 (dl:pack-color 255 0 0))
    (dl:push-rounded-rect list 60 10 50 40 12 (dl:pack-color 0 0 255))
    (dl:push-rounded-rect list 30 40 60 40 20 (dl:pack-color 0 255 0 128))
    list))

(defun write-ppm (path width height pixels)
  "Write BGRA PIXELS as a binary PPM (red, green, blue, no alpha)."
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                         (format nil "P6~%~d ~d~%255~%" width height))
                    out)
    (dotimes (i (* width height))
      (write-byte (aref pixels (+ (* 4 i) 2)) out)
      (write-byte (aref pixels (+ (* 4 i) 1)) out)
      (write-byte (aref pixels (* 4 i)) out))))

(defun read-ppm (path)
  "The width, height and red-green-blue bytes of a binary PPM."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let* ((data (make-array (file-length in) :element-type '(unsigned-byte 8)))
           (text (progn (read-sequence data in)
                        (map 'string #'code-char (subseq data 0 (min 32 (length data)))))))
      ;; The header is "P6", the size and 255, each on its own line.
      (let* ((first-newline (position #\Newline text))
             (second-newline (position #\Newline text :start (1+ first-newline)))
             (third-newline (position #\Newline text :start (1+ second-newline)))
             (size (subseq text (1+ first-newline) second-newline))
             (space (position #\Space size)))
        (values (parse-integer size :end space)
                (parse-integer size :start (1+ space))
                (subseq data (1+ third-newline)))))))

(defun regenerate-golden ()
  "Draw the shapes scene and store it as the golden image. Look at it first."
  (with-renderer (device renderer)
    (write-ppm (golden-path) 128 96 (render-scene device renderer (shapes-scene) 128 96 1))))

(define-test the-shapes-scene-matches-the-golden-image ()
  (assert-true (probe-file (golden-path))
               "The golden image is missing. Run REGENERATE-GOLDEN in this package.")
  (when (probe-file (golden-path))
    (with-renderer (device renderer)
      (multiple-value-bind (width height expected) (read-ppm (golden-path))
        (let ((pixels (render-scene device renderer (shapes-scene) width height 1))
              (worst 0))
          (dotimes (i (* width height))
            (loop :for channel :from 0 :below 3
                  :do (setf worst (max worst
                                       (abs (- (aref expected (+ (* 3 i) channel))
                                               ;; The pixels are blue, green, red; the
                                               ;; picture is red, green, blue.
                                               (aref pixels (+ (* 4 i) (- 2 channel)))))))))
          (assert-true (<= worst 3) worst))))))

;;; --- allocation ---
;;;
;;; The frame loop is a function compiled with this file, not a test body:
;;; lisp-unit2 evaluates test bodies under a debug-heavy policy that allocates
;;; where compiled code does not.

(defun draw-frames (renderer display-list target count)
  (dotimes (frame count)
    (#+darwin objc:with-autorelease-pool #-darwin progn
      (dl:clear-display-list display-list)
      (dotimes (i 200)
        (dl:push-rounded-rect display-list
                              (float (* 2 (mod i 50)) 1f0) (float (* 3 (floor i 50)) 1f0)
                              8f0 8f0 3f0 #xFF8000FF))
      (draw renderer display-list target 128 96 1)))
  (renderer:wait-for-last-frame renderer))

(define-test building-and-drawing-frames-allocates-nothing ()
  (with-renderer (device renderer :capacity 256)
    (let ((target (make-target device 128 96))
          (list (dl:make-display-list :capacity 256)))
      (unwind-protect
           (progn
             ;; Warm up, so that one-time work does not count.
             (draw-frames renderer list target 10)
             (let ((before (sb-ext:get-bytes-consed)))
               (draw-frames renderer list target 2000)
               (let ((delta (- (sb-ext:get-bytes-consed) before)))
                 ;; 2,000 frames of 200 commands (400,000 commands). Allocating 80 bytes a
                 ;; frame would be 160 KB, and a region is about 64 KB, so allow 150 KB.
                 (assert-true (< delta 150000) delta))))
        (release-target target)))))

;;; --- clipping ---

(define-test a-clip-keeps-what-is-drawn-inside-it-and-stretches-after-it-are-drawn-in-order ()
  ;; A red rectangle across the top is drawn first; then, clipped to a box, a blue one
  ;; that is larger than the box; then, after the clip, a green one.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 16)))
      (dl:push-rect list 0 0 100 10 (dl:pack-color 255 0 0))
      (dl:push-clip list 20 20 30 30)
      (dl:push-rect list 0 15 100 60 (dl:pack-color 0 0 255))
      (dl:push-unclip list)
      (dl:push-rect list 60 60 20 20 (dl:pack-color 0 255 0))
      (let ((pixels (render-scene device renderer list 100 100 1)))
        (assert-equal +red+ (pixel pixels 100 5 5))
        ;; The blue is only inside the box.
        (assert-equal +blue+ (pixel pixels 100 25 25))
        (assert-equal +blue+ (pixel pixels 100 49 49))
        (assert-equal +background+ (pixel pixels 100 19 25))
        (assert-equal +background+ (pixel pixels 100 25 19))
        (assert-equal +background+ (pixel pixels 100 50 25))
        (assert-equal +background+ (pixel pixels 100 25 50))
        (assert-equal +background+ (pixel pixels 100 90 30))
        ;; After the clip, drawing is unclipped again, and in the right place.
        (assert-equal '(0 255 0 255) (pixel pixels 100 70 70))))))

(define-test clips-inside-clips-are-the-overlap-and-an-end-restores-the-outer-one ()
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 16)))
      (dl:push-clip list 10 10 40 40)
      (dl:push-clip list 30 30 40 40)
      (dl:push-rect list 0 0 100 100 (dl:pack-color 255 0 0))
      (dl:push-unclip list)
      (dl:push-rect list 0 0 100 100 (dl:pack-color 0 0 255))
      (dl:push-unclip list)
      (let ((pixels (render-scene device renderer list 100 100 1)))
        ;; Red where the two boxes overlap (30 to 49), then blue over the first box
        ;; (10 to 49) which hides it, and nothing outside the first box.
        (assert-equal +blue+ (pixel pixels 100 35 35))
        (assert-equal +blue+ (pixel pixels 100 15 15))
        (assert-equal +background+ (pixel pixels 100 55 55))
        (assert-equal +background+ (pixel pixels 100 5 5))))))

(define-test a-clip-is-in-points-and-scales-with-the-display ()
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 8)))
      (dl:push-clip list 10 10 20 20)
      (dl:push-rect list 0 0 100 100 (dl:pack-color 255 0 0))
      (dl:push-unclip list)
      (let ((pixels (render-scene device renderer list 50 50 2)))
        (assert-equal +background+ (pixel pixels 100 19 30))
        (assert-equal +red+ (pixel pixels 100 20 30))
        (assert-equal +red+ (pixel pixels 100 59 30))
        (assert-equal +background+ (pixel pixels 100 60 30))))))

(define-test a-clip-outside-the-target-or-of-no-area-draws-nothing ()
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 16)))
      (dl:push-clip list 200 200 50 50)
      (dl:push-rect list 0 0 100 100 (dl:pack-color 255 0 0))
      (dl:push-unclip list)
      (dl:push-clip list 10 10 0 0)
      (dl:push-rect list 0 0 100 100 (dl:pack-color 255 0 0))
      (dl:push-unclip list)
      (dl:push-rect list 90 90 5 5 (dl:pack-color 0 0 255))
      (let ((pixels (render-scene device renderer list 100 100 1)))
        (assert-equal +background+ (pixel pixels 100 50 50))
        (assert-equal +blue+ (pixel pixels 100 92 92))))))

(define-test an-unmatched-end-of-clip-is-ignored ()
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 8)))
      (dl:push-unclip list)
      (dl:push-rect list 10 10 20 20 (dl:pack-color 255 0 0))
      (let ((pixels (render-scene device renderer list 50 50 1)))
        (assert-equal +red+ (pixel pixels 50 15 15))))))

;;; --- gradients, pinstripes and diagonal gel waves ---

(define-test a-rounded-gradient-interpolates-from-top-to-bottom-and-clips-its-corners ()
  ;; Pure blue at top, pure red at bottom, 60x40 at (20, 10) with radius 10.
  ;; The secondary colour is quantized to 6 bits per channel (step ~4).
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-rounded-gradient list 20 10 60 40 10 (dl:pack-color 0 0 255) (dl:pack-color 255 0 0))
      (let ((pixels (render-scene device renderer list 100 60 1)))
        (assert-equal +background+ (pixel pixels 100 20 10))
        (assert-equal +background+ (pixel pixels 100 79 49))
        (assert-true (near '(3 0 252 255) (pixel pixels 100 50 10) 4) (pixel pixels 100 50 10))
        (assert-true (near '(252 0 3 255) (pixel pixels 100 50 49) 4) (pixel pixels 100 50 49))
        (assert-true (near '(128 0 128 255) (pixel pixels 100 50 30) 6) (pixel pixels 100 50 30)))
      ;; At 2x scale the gradient spans rows 20..99.
      (let ((pixels (render-scene device renderer list 100 60 2)))
        (assert-equal +background+ (pixel pixels 200 40 20))
        (assert-true (near '(2 0 253 255) (pixel pixels 200 100 20) 5) (pixel pixels 200 100 20))
        (assert-true (near '(253 0 2 255) (pixel pixels 200 100 99) 5) (pixel pixels 200 100 99))))))

(define-test a-pinstripe-alternates-horizontal-bands-and-clips-its-corners ()
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-pinstripe list 10 10 40 20 6 (dl:pack-color 255 255 255) (dl:pack-color 0 0 0))
      ;; At 1x scale: 1px alternating white/black horizontal rows.
      (let ((pixels (render-scene device renderer list 64 48 1)))
        (assert-equal +background+ (pixel pixels 64 10 10))
        (assert-true (near '(0 0 0 255) (pixel pixels 64 30 10) 4) (pixel pixels 64 30 10))
        (assert-true (near '(255 255 255 255) (pixel pixels 64 30 11) 4) (pixel pixels 64 30 11))
        (assert-true (near '(0 0 0 255) (pixel pixels 64 30 12) 4) (pixel pixels 64 30 12))
        (assert-true (near '(255 255 255 255) (pixel pixels 64 30 13) 4) (pixel pixels 64 30 13)))
      ;; At 2x scale: 2px bands per 1pt stripe.
      (let ((pixels (render-scene device renderer list 64 48 2)))
        (assert-true (near '(0 0 0 255) (pixel pixels 128 60 20) 4) (pixel pixels 128 60 20))
        (assert-true (near '(0 0 0 255) (pixel pixels 128 60 21) 4) (pixel pixels 128 60 21))
        (assert-true (near '(255 255 255 255) (pixel pixels 128 60 22) 4) (pixel pixels 128 60 22))
        (assert-true (near '(255 255 255 255) (pixel pixels 128 60 23) 4) (pixel pixels 128 60 23))))))

(define-test a-diagonal-stripe-waves-smoothly-between-two-colors ()
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-diagonal-stripe list 10 10 80 20 8 (dl:pack-color 0 0 255) (dl:pack-color 255 255 0))
      (let ((pixels (render-scene device renderer list 100 40 1)))
        (assert-equal +background+ (pixel pixels 100 10 10))
        (let ((reds (loop :for x :from 18 :below 82 :collect (first (pixel pixels 100 x 20)))))
          (assert-true (> (reduce #'max reds) 220) reds)
          (assert-true (< (reduce #'min reds) 35) reds))))))

(define-test a-checkerboard-alternates-pixels-in-both-axes-and-clips-its-corners ()
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-checkerboard list 10 10 40 20 6 (dl:pack-color 255 255 255) (dl:pack-color 0 0 0))
      ;; At 1x scale: 1px alternating white/black squares in both X and Y.
      (let ((pixels (render-scene device renderer list 64 48 1)))
        (assert-equal +background+ (pixel pixels 64 10 10))
        (assert-true (near '(255 255 255 255) (pixel pixels 64 20 10) 4) (pixel pixels 64 20 10))
        (assert-true (near '(0 0 0 255) (pixel pixels 64 21 10) 4) (pixel pixels 64 21 10))
        (assert-true (near '(0 0 0 255) (pixel pixels 64 20 11) 4) (pixel pixels 64 20 11))
        (assert-true (near '(255 255 255 255) (pixel pixels 64 21 11) 4) (pixel pixels 64 21 11)))
      ;; At 2x scale: 2x2 physical pixel cells per 1pt square.
      (let ((pixels (render-scene device renderer list 64 48 2)))
        (assert-true (near '(255 255 255 255) (pixel pixels 128 40 20) 4) (pixel pixels 128 40 20))
        (assert-true (near '(255 255 255 255) (pixel pixels 128 41 20) 4) (pixel pixels 128 41 20))
        (assert-true (near '(255 255 255 255) (pixel pixels 128 40 21) 4) (pixel pixels 128 40 21))
        (assert-true (near '(0 0 0 255) (pixel pixels 128 42 20) 4) (pixel pixels 128 42 20))
        (assert-true (near '(0 0 0 255) (pixel pixels 128 40 22) 4) (pixel pixels 128 40 22))))))

(define-test push-pattern-renders-dots-and-crosshatch-and-clips-corners ()
  ;; :dots draws secondary color only where px % 4 == 0 && py % 4 == 0.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-pattern list :dots 10 10 40 20 6 (dl:pack-color 255 255 255) (dl:pack-color 0 0 0))
      (let ((pixels (render-scene device renderer list 64 48 1)))
        (assert-equal +background+ (pixel pixels 64 10 10))
        (assert-true (near '(0 0 0 255) (pixel pixels 64 18 10) 4) (pixel pixels 64 18 10))
        (assert-true (near '(255 255 255 255) (pixel pixels 64 19 10) 4) (pixel pixels 64 19 10))
        (assert-true (near '(255 255 255 255) (pixel pixels 64 18 11) 4) (pixel pixels 64 18 11))
        (assert-true (near '(0 0 0 255) (pixel pixels 64 18 14) 4) (pixel pixels 64 18 14)))))
  ;; :crosshatch draws secondary color where px % 8 == 0 || py % 8 == 0.
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 4)))
      (dl:push-pattern list :crosshatch 10 10 40 24 6 (dl:pack-color 255 255 255) (dl:pack-color 0 0 0))
      (let ((pixels (render-scene device renderer list 64 48 1)))
        (assert-equal +background+ (pixel pixels 64 10 10))
        (assert-true (near '(0 0 0 255) (pixel pixels 64 18 11) 4) (pixel pixels 64 18 11))
        (assert-true (near '(0 0 0 255) (pixel pixels 64 19 18) 4) (pixel pixels 64 19 18))
        (assert-true (near '(255 255 255 255) (pixel pixels 64 19 11) 4) (pixel pixels 64 19 11))
        (assert-true (near '(255 255 255 255) (pixel pixels 64 21 15) 4) (pixel pixels 64 21 15))))))

;;; --- a driver that keeps no debug messages ---

#+linux
(defparameter *asks-for-a-debug-device*
  "(let ((device (almighty-bolt/render/gl/device:make-device :driver :software :debug t)))
     (almighty-bolt/render/gl/device:with-device (device)
       (let ((quiet (almighty-bolt/render/gl/device:report-debug-messages device)))
         (almighty-bolt/render/gl/device:gl-enable 0)
         (format t \"~&told ~s~%\"
                 (list (almighty-bolt/render/gl/device:device-debug-p device) quiet
                       (almighty-bolt/render/gl/device:report-debug-messages device))))))"
  "What another Lisp is given to evaluate: it says whether the device keeps messages, how many it has
at first and how many after a call that is wrong.")

#+linux
(defun without-debug-output (form)
  "What another Lisp with the library loaded prints when it evaluates FORM, a string, with Mesa told
to be a driver of OpenGL 3.3 that lacks GL_KHR_debug. Mesa reads that once a process."
  (uiop:run-program
   (list "env" "MESA_GL_VERSION_OVERRIDE=3.3" "MESA_EXTENSION_OVERRIDE=-GL_KHR_debug"
         (namestring sb-ext:*runtime-pathname*) "--core" (namestring sb-ext:*core-pathname*)
         "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit"
         "--eval" "(require :asdf)"
         "--eval" (format nil "(asdf:initialize-source-registry '(:source-registry (:tree ~s) ~
                               :ignore-inherited-configuration))"
                          (namestring (asdf:system-source-directory "almighty-bolt")))
         "--eval" "(asdf:load-system \"almighty-bolt\")"
         "--eval" form)
   :output :string :error-output :output :ignore-error-status t))

#+linux
(define-test a-debug-device-is-made-where-the-driver-keeps-no-debug-messages ()
  (with-renderer (device renderer)
    (declare (ignorable renderer))
    (assert-true (device:device-debug-p device)))
  ;; No messages kept, and a wrong call is still told of, once, by its error flag.
  (let ((output (without-debug-output *asks-for-a-debug-device*)))
    (assert-true (search "told (NIL 0 1)" output) output)))

(define-test a-backdrop-blur-is-what-is-under-it-blurred-with-a-tint-over-it ()
  (with-renderer (device renderer)
    (let ((list (dl:make-display-list :capacity 16)))
      ;; Black with a white right half, and a frosted pane across the join.
      (dl:push-rect list 0 0 80 60 (dl:pack-color 0 0 0))
      (dl:push-rect list 40 0 40 60 (dl:pack-color 255 255 255))
      (dl:push-backdrop-blur list 20 10 40 30 0 12)
      ;; Twice, so that the second frame reuses what the first made for the blur.
      (dotimes (frame 2)
        (let ((pixels (render-scene device renderer list 80 60 1)))
          (flet ((red (x y) (first (pixel pixels 80 x y))))
            ;; The join is gray under the pane, and darker to its left than to its right.
            (assert-true (< 80 (red 40 25) 175) (red 40 25))
            (assert-true (< (red 34 25) (red 46 25)))
            ;; Outside the pane nothing changes: the join is sharp above and below it.
            (assert-equal 0 (red 39 5))
            (assert-equal 255 (red 40 50)))))
      (dl:clear-display-list list)
      (dl:push-rect list 0 0 80 60 (dl:pack-color 255 255 255))
      (dl:push-backdrop-blur list 20 10 40 30 10 12 (dl:pack-color 255 0 0 128))
      (let ((pixels (render-scene device renderer list 80 60 1)))
        ;; The tint over the blur, and the corners cut round.
        (assert-true (near '(255 127 127 255) (pixel pixels 80 40 25)) (pixel pixels 80 40 25))
        (assert-equal '(255 255 255 255) (pixel pixels 80 20 10))))))
