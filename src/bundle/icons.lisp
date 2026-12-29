(defpackage #:almighty-bolt/bundle/icons
  (:use #:cl)
  (:local-nicknames (#:files #:almighty-bolt/bundle/files)
                    (#:host #:almighty-bolt/host)
                    (#:image #:almighty-bolt/image)
                    (#:png #:almighty-bolt/machine/png))
  (:export #:master
           #:master-width
           #:master-height
           #:load-master
           #:render
           #:png
           #:write-png
           #:opaque-p
           #:write-ico
           #:parse-background))

(in-package #:almighty-bolt/bundle/icons)

;;; The icons each system wants, made from one picture. It is read with the library's own image
;;; loader (so this runs wherever the library has a platform) and scaled by averaging the pixels
;;; each new one covers, with the color multiplied by alpha, so that edges do not darken.

(defstruct (master (:constructor make-master (width height pixels)) (:copier nil))
  (width 1 :read-only t)
  (height 1 :read-only t)
  ;; Red, green, blue and alpha, premultiplied, as IMAGE:MAKE-IMAGE keeps them.
  (pixels nil :type (simple-array (unsigned-byte 8) (*)) :read-only t))

(defun load-master (path)
  (let* ((image (host:load-image path :scale 1))
         (width (image:image-pixel-width image))
         (height (image:image-pixel-height image)))
    (unless (= width height)
      (files:fail "The icon ~a is ~d by ~d pixels; it has to be square." path width height))
    (when (< width 1024)
      (files:say "warning: the icon is ~d pixels square; the largest ones made from it are 1024."
                 width))
    (make-master width height (image:image-pixels image))))

(defun opaque-bounds (master)
  "The square that holds all of MASTER that is not clear, as its left, top and side, in pixels."
  (let* ((width (master-width master))
         (height (master-height master))
         (pixels (master-pixels master))
         (left width) (right -1) (top height) (bottom -1))
    (dotimes (y height)
      (dotimes (x width)
        (when (> (aref pixels (+ 3 (* 4 (+ x (* y width))))) 8)
          (setf left (min left x) right (max right x)
                top (min top y) bottom (max bottom y)))))
    (if (minusp right)
        (values 0 0 width)
        (let ((side (max (1+ (- right left)) (1+ (- bottom top)))))
          (values (floor (- (+ left right 1) side) 2) (floor (- (+ top bottom 1) side) 2) side)))))

(defun sample (master left top side size pixels offset-x offset-y out-size)
  "Draw the square of MASTER at LEFT, TOP and SIDE as SIZE by SIZE pixels into PIXELS, which is
OUT-SIZE square, at OFFSET-X, OFFSET-Y."
  (let ((source (master-pixels master))
        (width (master-width master))
        (height (master-height master))
        (step (/ (float side 1d0) size)))
    (dotimes (y size)
      (let* ((y0 (+ top (* y step)))
             (y1 (+ y0 step)))
        (dotimes (x size)
          (let* ((x0 (+ left (* x step)))
                 (x1 (+ x0 step))
                 (red 0d0) (green 0d0) (blue 0d0) (alpha 0d0))
            (loop :for sy :from (floor y0) :below (ceiling y1)
                  :for cover-y := (- (min y1 (1+ sy)) (max y0 sy))
                  :do (loop :for sx :from (floor x0) :below (ceiling x1)
                            :for cover := (* cover-y (- (min x1 (1+ sx)) (max x0 sx)))
                            :when (and (< -1 sx width) (< -1 sy height) (plusp cover))
                              :do (let ((i (* 4 (+ sx (* sy width)))))
                                    (incf red (* cover (aref source i)))
                                    (incf green (* cover (aref source (+ i 1))))
                                    (incf blue (* cover (aref source (+ i 2))))
                                    (incf alpha (* cover (aref source (+ i 3)))))))
            (let ((o (* 4 (+ offset-x x (* (+ offset-y y) out-size))))
                  (area (* step step)))
              (setf (aref pixels o) (min 255 (round red area))
                    (aref pixels (+ o 1)) (min 255 (round green area))
                    (aref pixels (+ o 2)) (min 255 (round blue area))
                    (aref pixels (+ o 3)) (min 255 (round alpha area))))))))))

(defun render (master size &key (content size) trim background)
  "SIZE by SIZE premultiplied RGBA pixels of MASTER, drawn CONTENT pixels wide in the middle. With
TRIM its clear margin is left off first, so that what is drawn fills CONTENT (for a system that
rounds or masks icons itself). BACKGROUND, a list of red, green and blue, is put behind it."
  (let ((pixels (make-array (* 4 size size) :element-type '(unsigned-byte 8) :initial-element 0))
        (offset (floor (- size content) 2)))
    (multiple-value-bind (left top side)
        (if trim
            (opaque-bounds master)
            (values 0 0 (master-width master)))
      (sample master left top side content pixels offset offset size))
    (when background
      (destructuring-bind (red green blue) background
        (loop :for i :below (length pixels) :by 4
              :for clear := (- 255 (aref pixels (+ i 3)))
              :do (incf (aref pixels i) (round (* red clear) 255))
                  (incf (aref pixels (+ i 1)) (round (* green clear) 255))
                  (incf (aref pixels (+ i 2)) (round (* blue clear) 255))
                  (setf (aref pixels (+ i 3)) 255))))
    pixels))

(defun png (size pixels &key (alpha t))
  "A PNG of the SIZE by SIZE premultiplied RGBA PIXELS. Without ALPHA they are to be opaque, and the
file has no alpha channel (the App Store takes no icon with one)."
  (let ((bgra (make-array (length pixels) :element-type '(unsigned-byte 8))))
    (loop :for i :below (length pixels) :by 4
          :for alpha := (aref pixels (+ i 3))
          :do (flet ((straight (value)
                       (if (zerop alpha) 0 (min 255 (round (* value 255) alpha)))))
                (setf (aref bgra i) (straight (aref pixels (+ i 2)))
                      (aref bgra (+ i 1)) (straight (aref pixels (+ i 1)))
                      (aref bgra (+ i 2)) (straight (aref pixels i))
                      (aref bgra (+ i 3)) alpha)))
    (png:png-octets size size bgra :alpha alpha)))

(defun write-png (master path size &key (content size) trim background (alpha t))
  (files:write-octets path (png size (render master size :content content :trim trim
                                                        :background background)
                                :alpha alpha)))

(defun opaque-p (master)
  "True if no pixel of MASTER lets anything through: a design that fills its square."
  (let ((pixels (master-pixels master)))
    (loop :for i :from 3 :below (length pixels) :by 4
          :always (= (aref pixels i) 255))))

(defun little-endian (value bytes)
  (loop :for i :below bytes :collect (ldb (byte 8 (* 8 i)) value)))

(defun write-ico (master path &optional (sizes '(16 20 24 32 40 48 64 128 256)))
  "A Windows .ico of MASTER at SIZES, each entry a PNG (as Windows Vista and later read)."
  (let* ((images (loop :for size :in sizes :collect (png size (render master size))))
         (offset (+ 6 (* 16 (length sizes))))
         (header (append (little-endian 0 2) (little-endian 1 2) (little-endian (length sizes) 2)))
         (entries (loop :for size :in sizes
                        :for data :in images
                        :append (append (list (mod size 256) (mod size 256) 0 0)
                                        (little-endian 1 2) (little-endian 32 2)
                                        (little-endian (length data) 4)
                                        (little-endian offset 4))
                        :do (incf offset (length data)))))
    (files:write-octets path (apply #'concatenate '(vector (unsigned-byte 8))
                                    (coerce header 'vector) (coerce entries 'vector) images))))

(defun parse-background (string)
  "The red, green and blue of STRING, \"#rrggbb\"."
  (unless (and (stringp string) (= (length string) 7) (char= (char string 0) #\#)
               (every (lambda (char) (digit-char-p char 16)) (subseq string 1)))
    (files:fail ":icon-background is written \"#rrggbb\", not ~s." string))
  (loop :for start :in '(1 3 5)
        :collect (parse-integer string :start start :end (+ start 2) :radix 16)))
