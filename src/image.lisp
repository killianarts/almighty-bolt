(defpackage #:almighty-bolt/image
  (:use #:cl)
  (:local-nicknames (#:compat #:almighty-bolt/compat))
  (:export #:image
           #:image-p
           #:make-image
           #:make-premultiplied-image
           #:scale-from-name
           #:image-id
           #:image-pixel-width
           #:image-pixel-height
           #:image-scale
           #:image-width
           #:image-height
           #:image-pixels
           #:image-too-large
           #:image-too-large-width
           #:image-too-large-height
           #:image-too-large-size
           #:nine-slice
           #:nine-slice-p
           #:make-nine-slice
           #:nine-slice-source
           #:nine-slice-left
           #:nine-slice-right
           #:nine-slice-top
           #:nine-slice-bottom
           #:nine-slice-slices))

(in-package #:almighty-bolt/image)

;;; An image is its pixels, kept in the Lisp image until the renderer first draws it and copies
;;; them to the GPU, where they stay. Each image made has an id of its own, by which a renderer
;;; finds it again, so an image is made once (at top level, or kept with SESSION-LET) and drawn as
;;; often as wanted: one made every frame would be copied to the GPU every frame.
;;;
;;; The pixels are red, green, blue and alpha, a byte each, row by row from the top, with red,
;;; green and blue already multiplied by alpha, as the GPU blends them. MAKE-IMAGE takes them
;;; unmultiplied, as image files and colour pickers have them.

(defvar *next-id* (list 0)
  "The id the next image gets, in a cons so that it can be taken atomically.")

(defstruct (image (:constructor %make-image (id pixel-width pixel-height scale pixels))
                  (:copier nil))
  (id 0 :type fixnum :read-only t)
  (pixel-width 1 :type (integer 1) :read-only t)
  (pixel-height 1 :type (integer 1) :read-only t)
  (scale 1f0 :type single-float :read-only t)
  (pixels nil :type (simple-array (unsigned-byte 8) (*)) :read-only t))

(defmethod print-object ((image image) stream)
  (print-unreadable-object (image stream :type t)
    (format stream "~d by ~d pixels at ~a a point" (image-pixel-width image)
            (image-pixel-height image) (image-scale image))))

(defun scale-from-name (file)
  "The pixels a point that FILE's name says: 2 for one whose name ends in @2x (as in
\"icon@2x.png\"), 3 for @3x, and otherwise 1."
  (let ((name (pathname-name file)))
    (cond ((and name (>= (length name) 3) (string-equal "@2x" name :start2 (- (length name) 3))) 2)
          ((and name (>= (length name) 3) (string-equal "@3x" name :start2 (- (length name) 3))) 3)
          (t 1))))

(defun make-image (width height pixels &key (scale 1))
  "An image WIDTH by HEIGHT pixels, from PIXELS: a vector of WIDTH times HEIGHT times four bytes,
red, green, blue and alpha for each pixel, row by row from the top, with red, green and blue not
multiplied by alpha. SCALE is how many pixels it has to a point: an image made for a screen of two
pixels a point (an \"@2x\" image) has 2, and is drawn half as many points across as it has pixels."
  (check-type width (integer 1))
  (check-type height (integer 1))
  (check-type scale (real (0)))
  (let ((count (* 4 width height)))
    (unless (and (typep pixels 'vector) (= (length pixels) count))
      (error "An image ~d by ~d pixels has ~d bytes (four a pixel), not ~a." width height count
             (if (typep pixels 'vector) (length pixels) pixels)))
    (let ((premultiplied (make-array count :element-type '(unsigned-byte 8))))
      (loop :for i :from 0 :below count :by 4
            :for alpha = (aref pixels (+ i 3))
            :do (dotimes (channel 3)
                  (setf (aref premultiplied (+ i channel))
                        (round (* (aref pixels (+ i channel)) alpha) 255)))
                (setf (aref premultiplied (+ i 3)) alpha))
      (make-premultiplied-image width height premultiplied scale))))

(defun make-premultiplied-image (width height pixels scale)
  "An image from PIXELS whose red, green and blue are already multiplied by alpha, which it keeps."
  (%make-image (compat:atomic-incf (car *next-id*)) width height (float scale 1f0) pixels))

(defun image-width (image)
  "How wide IMAGE is drawn at its own size, in points."
  (/ (image-pixel-width image) (image-scale image)))

(defun image-height (image)
  "How tall IMAGE is drawn at its own size, in points."
  (/ (image-pixel-height image) (image-scale image)))

(define-condition image-too-large (error)
  ((width :initarg :width :reader image-too-large-width)
   (height :initarg :height :reader image-too-large-height)
   (size :initarg :size :reader image-too-large-size))
  (:report (lambda (condition stream)
             (format stream "An image of ~d by ~d pixels cannot be drawn: the image atlas is ~d ~
                             pixels a side."
                     (image-too-large-width condition) (image-too-large-height condition)
                     (image-too-large-size condition))))
  (:documentation "An image is larger than the renderer can hold: WIDTH by HEIGHT pixels, where the
renderer's image atlas is SIZE pixels a side."))

(defstruct (nine-slice (:constructor %make-nine-slice (source left right top bottom slices))
                       (:copier nil))
  (source nil :type image :read-only t)
  (left 0f0 :type single-float :read-only t)
  (right 0f0 :type single-float :read-only t)
  (top 0f0 :type single-float :read-only t)
  (bottom 0f0 :type single-float :read-only t)
  ;; Row-major 3x3 array of pre-cropped premultiplied sub-images (or NIL for empty bands):
  ;; [TL T TR / L C R / BL B BR].
  (slices nil :type (simple-vector 9) :read-only t))

(defun crop-premultiplied-image (image px py pw ph)
  "Return a new premultiplied IMAGE cropped from IMAGE at pixel rect PX, PY, PW by PH, or NIL if
PW or PH is not positive."
  (when (and (plusp pw) (plusp ph))
    (let* ((src (image-pixels image))
           (src-stride (* 4 (image-pixel-width image)))
           (dst-stride (* 4 pw))
           (dst (make-array (* dst-stride ph) :element-type '(unsigned-byte 8))))
      (dotimes (row ph)
        (let ((src-start (+ (* (+ py row) src-stride) (* 4 px)))
              (dst-start (* row dst-stride)))
          (replace dst src :start1 dst-start :end1 (+ dst-start dst-stride)
                           :start2 src-start :end2 (+ src-start dst-stride))))
      (make-premultiplied-image pw ph dst (image-scale image)))))

(defun make-nine-slice (image &key (left 0) (right left) (top left) (bottom top))
  "Pre-slice IMAGE into up to 9 sub-images with fixed corner insets LEFT, RIGHT, TOP, and BOTTOM
(in logical points) for crisp, bleed-free scalable UI chrome drawn with PUSH-NINE-SLICE."
  (check-type image image)
  (check-type left (real 0))
  (check-type right (real 0))
  (check-type top (real 0))
  (check-type bottom (real 0))
  (let ((w (image-width image))
        (h (image-height image)))
    (unless (<= (+ left right) w)
      (error "Nine-slice horizontal insets (~a + ~a) exceed image width (~a)." left right w))
    (unless (<= (+ top bottom) h)
      (error "Nine-slice vertical insets (~a + ~a) exceed image height (~a)." top bottom h))
    (let* ((scale (image-scale image))
           (pw (image-pixel-width image))
           (ph (image-pixel-height image))
           (pl (min pw (max 0 (round (* left scale)))))
           (pr (min (- pw pl) (max 0 (round (* right scale)))))
           (pt (min ph (max 0 (round (* top scale)))))
           (pb (min (- ph pt) (max 0 (round (* bottom scale)))))
           (pcw (- pw pl pr))
           (pch (- ph pt pb))
           (xs (vector 0 pl (+ pl pcw)))
           (ws (vector pl pcw pr))
           (ys (vector 0 pt (+ pt pch)))
           (hs (vector pt pch pb))
           (slices (make-array 9 :initial-element nil)))
      (dotimes (row 3)
        (dotimes (col 3)
          (setf (svref slices (+ (* row 3) col))
                (crop-premultiplied-image image
                                          (svref xs col) (svref ys row)
                                          (svref ws col) (svref hs row)))))
      (%make-nine-slice image
                        (float left 1f0) (float right 1f0)
                        (float top 1f0) (float bottom 1f0)
                        slices))))
