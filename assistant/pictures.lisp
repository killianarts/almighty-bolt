(defpackage #:almighty-bolt-bundle-assistant/pictures
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:icons #:almighty-bolt/bundle/icons))
  (:export #:make-pictures
           #:pictures
           #:pictures-desktop
           #:pictures-ios
           #:pictures-android))

(in-package #:almighty-bolt-bundle-assistant/pictures)

;;; The icon as each system will show it, made from the picture with the bundler's own scaling and
;;; margins, and cut to the shape that the system cuts it to.

(defstruct (pictures (:constructor %make-pictures (desktop ios android)) (:copier nil))
  (desktop nil :read-only t)
  (ios nil :read-only t)
  (android nil :read-only t))

(defun coverage (x y size radius)
  "How much of the pixel at X, Y is inside a SIZE square with corners of RADIUS."
  (let ((dx (max 0 (- radius (+ x 0.5) 0) (- (+ x 0.5) (- size radius))))
        (dy (max 0 (- radius (+ y 0.5) 0) (- (+ y 0.5) (- size radius)))))
    (if (or (zerop dx) (zerop dy))
        1
        (max 0 (min 1 (- (+ radius 0.5) (sqrt (+ (* dx dx) (* dy dy)))))))))

(defun image (pixels size radius)
  "An image of the premultiplied PIXELS, SIZE square, cut to corners of RADIUS, at half as many
points."
  (let ((straight (make-array (length pixels) :element-type '(unsigned-byte 8))))
    (dotimes (y size)
      (dotimes (x size)
        (let* ((i (* 4 (+ x (* y size))))
               (alpha (aref pixels (+ i 3))))
          (dotimes (channel 3)
            (setf (aref straight (+ i channel))
                  (if (zerop alpha)
                      0
                      (min 255 (round (* 255 (aref pixels (+ i channel))) alpha)))))
          (setf (aref straight (+ i 3))
                (round (* alpha (if (plusp radius) (coverage x y size radius) 1)))))))
    (bolt:make-image size size straight :scale 2)))

(defun android (master background size)
  "The adaptive icon as a launcher that cuts circles shows it: of the 108 it is drawn on, the middle
72 show."
  (let* ((opaque (icons:opaque-p master))
         (whole (round (* size 108) 72))
         (all (icons:render master whole :content (round (* whole (if opaque 72 66)) 108)
                                         :trim (not opaque) :background background))
         (middle (make-array (* 4 size size) :element-type '(unsigned-byte 8)))
         (margin (floor (- whole size) 2)))
    (dotimes (y size)
      (replace middle all :start1 (* 4 y size)
                          :start2 (* 4 (+ margin (* (+ y margin) whole)))
                          :end2 (* 4 (+ margin size (* (+ y margin) whole)))))
    (image middle size (floor size 2))))

(defun make-pictures (icon background &key (size 192))
  "The pictures of the icon in the file ICON over BACKGROUND, \"#rrggbb\" or NIL for white."
  (let* ((master (icons:load-master icon))
         (color (icons:parse-background (or background "#ffffff"))))
    (%make-pictures
     (image (icons:render master size) size 0)
     (image (icons:render master size :trim t :background color) size (* 0.2237 size))
     (android master color size))))
