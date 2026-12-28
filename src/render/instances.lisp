(defpackage #:almighty-bolt/render/instances
  (:use #:cl)
  (:local-nicknames (#:dl #:almighty-bolt/display-list)
                    (#:compat #:almighty-bolt/compat))
  (:export #:+instance-bytes+
           #:runs
           #:make-runs
           #:runs-count
           #:runs-clipped
           #:runs-clear-color-p
           #:runs-clear-color
           #:run-first
           #:run-length
           #:run-scissor
           #:run-backdrop-p
           #:copy-commands))

(in-package #:almighty-bolt/render/instances)

;;; What every renderer does with a display list before its GPU sees it: the drawing commands are
;;; written, one after another, as the instances of one instanced draw, and the clips between them
;;; become stretches of instances that share a scissor rectangle. Each renderer (Metal's, Direct3D's)
;;; gives this the memory its GPU reads, and draws each stretch with its scissor.
;;;
;;; An instance is 32 bytes, as the renderers' shaders read it: four floats for the rectangle (x, y,
;;; width, height, in points from the top left), a float parameter, then the colour and the kind as
;;; unsigned 32-bit words, and the extra, a float.

(defconstant +instance-bytes+ 32 "The size of one instance.")

(defconstant +max-runs+ 4096
  "The most stretches of commands with one clip that a frame may have.")
(defconstant +max-clip-depth+ 32
  "The most clips that may be on at once.")

(defstruct (runs (:constructor make-runs ()))
  "The stretches of instances that share a clip, from the last display list copied."
  ;; The index of each stretch's first instance, how many it has, and its scissor rectangle in
  ;; pixels (x, y, width, height).
  (firsts (make-array +max-runs+ :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (*)) :read-only t)
  (lengths (make-array +max-runs+ :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (*)) :read-only t)
  (scissors (make-array (* 4 +max-runs+) :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (*)) :read-only t)
  ;; 1 for a stretch whose first instance reads what is drawn under it (a backdrop blur), so
  ;; the renderer must copy the frame before drawing the stretch.
  (backdrops (make-array +max-runs+ :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (*)) :read-only t)
  (count 0 :type fixnum)
  ;; Whether the display list had an active clip split in it: without one, it is one draw.
  (clipped nil :type boolean)
  ;; When LIFT-BACKGROUND is requested and command 0 is an opaque full-viewport rect, its colour is
  ;; lifted here so the renderer can clear directly to it and skip shading a full-screen quad.
  (clear-color-p nil :type boolean)
  (clear-color 0 :type (unsigned-byte 32))
  ;; The clips that are on, outermost first, as pixel rectangles (x0 y0 x1 y1).
  (clip-stack (make-array (* 4 +max-clip-depth+) :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (*)) :read-only t))

(declaim (inline run-first run-length))
(defun run-first (runs index)
  "The first instance of the stretch INDEX."
  (aref (runs-firsts runs) index))

(defun run-length (runs index)
  "How many instances the stretch INDEX has."
  (aref (runs-lengths runs) index))

(defun run-scissor (runs index)
  "The scissor rectangle of the stretch INDEX, in pixels, as four values: x, y, width and height."
  (let ((scissors (runs-scissors runs))
        (base (* 4 index)))
    (values (aref scissors base) (aref scissors (+ base 1))
            (aref scissors (+ base 2)) (aref scissors (+ base 3)))))

(declaim (inline run-backdrop-p))
(defun run-backdrop-p (runs index)
  "True if the frame drawn so far must be copied before the stretch INDEX is drawn."
  (plusp (aref (runs-backdrops runs) index)))

(defun copy-commands (runs display-list sap capacity width height scale &key lift-background)
  "Write the drawing commands of DISPLAY-LIST as instances into the memory at SAP, which has room
for CAPACITY of them, and note in RUNS the stretches that share a clip. WIDTH and HEIGHT are the
size of the drawing area in points and SCALE the pixels a point. Returns how many instances there
are."
  (declare (type runs runs) (type dl:display-list display-list)
           (type compat:foreign-pointer sap)
           (type fixnum capacity)
           (type single-float width height scale)
           (optimize (speed 3) (safety 0)))
  (let* ((count (dl:display-list-count display-list))
         (kinds (dl:display-list-kinds display-list))
         (xs (dl:display-list-xs display-list))
         (ys (dl:display-list-ys display-list))
         (ws (dl:display-list-widths display-list))
         (hs (dl:display-list-heights display-list))
         (params (dl:display-list-parameters display-list))
         (colors (dl:display-list-colors display-list))
         (extras (dl:display-list-extras display-list))
         (firsts (runs-firsts runs))
         (lengths (runs-lengths runs))
         (scissors (runs-scissors runs))
         (stack (runs-clip-stack runs))
         (backdrops (runs-backdrops runs))
         (backdrop 0)
         (instances 0)
         (count-of-runs 0)
         (depth 0)
         (run-first 0)
         (clipped nil)
         (start-index 0)
         (clear-p nil)
         (clear-col 0)
         ;; The clip that is on now, in pixels: from x0, y0 up to x1, y1.
         (view-x1 (the fixnum (round (the (single-float -1f7 1f7) (* width scale)))))
         (view-y1 (the fixnum (round (the (single-float -1f7 1f7) (* height scale)))))
         (x0 0) (y0 0)
         (x1 view-x1) (y1 view-y1)
         ;; Active scissor of the run currently being accumulated.
         (run-x0 0) (run-y0 0) (run-x1 view-x1) (run-y1 view-y1)
         (inv-scale (/ 1f0 scale))
         ;; Active clip in points for fast culling.
         (clip-l 0f0) (clip-t 0f0) (clip-r width) (clip-b height))
    (declare (type fixnum count instances count-of-runs depth run-first start-index
                   view-x1 view-y1 x0 y0 x1 y1 run-x0 run-y0 run-x1 run-y1)
             (type (unsigned-byte 32) clear-col)
             (type single-float inv-scale clip-l clip-t clip-r clip-b)
             (type (simple-array (unsigned-byte 8) (*)) kinds)
             (type (simple-array single-float (*)) xs ys ws hs params extras)
             (type (simple-array (unsigned-byte 32) (*)) colors)
             (type (simple-array fixnum (*)) firsts lengths scissors stack)
             (type (simple-array (unsigned-byte 8) (*)) backdrops)
             (type bit backdrop))
    (when (> count capacity)
      (error "The display list has ~d commands but the renderer holds ~d." count capacity))
    (when (and lift-background (plusp count)
               (= (aref kinds 0) dl:+command-rect+)
               (= (logand (aref colors 0) #xFF) #xFF)
               (<= (aref xs 0) 0f0) (<= (aref ys 0) 0f0)
               (>= (+ (aref xs 0) (aref ws 0)) width)
               (>= (+ (aref ys 0) (aref hs 0)) height))
      (setf clear-p t
            clear-col (aref colors 0)
            start-index 1))
    (flet ((end-run ()
             (when (> instances run-first)
               (when (>= count-of-runs +max-runs+)
                 (error "A frame has more than ~d stretches with one clip." +max-runs+))
               (let ((base (the fixnum (* 4 count-of-runs))))
                 (setf (aref firsts count-of-runs) run-first
                       (aref lengths count-of-runs) (- instances run-first)
                       (aref scissors base) run-x0
                       (aref scissors (+ base 1)) run-y0
                       (aref scissors (+ base 2)) (max 0 (- run-x1 run-x0))
                       (aref scissors (+ base 3)) (max 0 (- run-y1 run-y0))
                       (aref backdrops count-of-runs) backdrop
                       backdrop 0))
               (incf count-of-runs))
             (setf run-first instances
                   run-x0 x0 run-y0 y0 run-x1 x1 run-y1 y1))
           (update-clip-points ()
             (setf clip-l (* (float x0 1f0) inv-scale)
                   clip-t (* (float y0 1f0) inv-scale)
                   clip-r (* (float x1 1f0) inv-scale)
                   clip-b (* (float y1 1f0) inv-scale))))
      (declare (inline end-run update-clip-points))
      (loop :for i :of-type fixnum :from start-index :below count
            :do (let ((kind (aref kinds i)))
                  (declare (type (unsigned-byte 8) kind))
                  (cond
                    ((= kind dl:+command-clip+)
                     (when (>= depth +max-clip-depth+)
                       (error "More than ~d clips are on at once." +max-clip-depth+))
                     (let ((sbase (the fixnum (* 4 depth))))
                       (setf (aref stack sbase) x0
                             (aref stack (+ sbase 1)) y0
                             (aref stack (+ sbase 2)) x1
                             (aref stack (+ sbase 3)) y1))
                     (incf depth)
                     (let* ((cx (aref xs i)) (cy (aref ys i))
                            (cw (aref ws i)) (ch (aref hs i))
                            (left (the fixnum (floor (the (single-float -1f7 1f7) (* scale cx)))))
                            (top (the fixnum (floor (the (single-float -1f7 1f7) (* scale cy)))))
                            (right (the fixnum (ceiling (the (single-float -1f7 1f7) (* scale (+ cx cw))))))
                            (bottom (the fixnum (ceiling (the (single-float -1f7 1f7) (* scale (+ cy ch))))))
                            (nx0 (max x0 left)) (ny0 (max y0 top))
                            (nx1 (min x1 right)) (ny1 (min y1 bottom)))
                       (declare (type fixnum left top right bottom nx0 ny0 nx1 ny1))
                       (when (or (/= nx0 x0) (/= ny0 y0) (/= nx1 x1) (/= ny1 y1))
                         (setf x0 nx0 y0 ny0 x1 nx1 y1 ny1)
                         (update-clip-points))))
                    ((= kind dl:+command-unclip+)
                     (when (plusp depth)
                       (decf depth)
                       (let* ((sbase (the fixnum (* 4 depth)))
                              (nx0 (aref stack sbase))
                              (ny0 (aref stack (+ sbase 1)))
                              (nx1 (aref stack (+ sbase 2)))
                              (ny1 (aref stack (+ sbase 3))))
                         (when (or (/= nx0 x0) (/= ny0 y0) (/= nx1 x1) (/= ny1 y1))
                           (setf x0 nx0 y0 ny0 x1 nx1 y1 ny1)
                           (update-clip-points)))))
                    (t
                     (when (and (> x1 x0) (> y1 y0))
                       (let* ((ix (aref xs i)) (iy (aref ys i))
                              (iw (aref ws i)) (ih (aref hs i))
                              (ex (aref extras i))
                              (margin (if (= kind dl:+command-shadow+) (+ (* 1.5f0 ex) 2f0) 2f0)))
                         (declare (type single-float ix iy iw ih ex margin))
                         (unless (or (> (- ix margin) clip-r)
                                     (< (+ ix iw margin) clip-l)
                                     (> (- iy margin) clip-b)
                                     (< (+ iy ih margin) clip-t))
                           (when (or (/= x0 run-x0) (/= y0 run-y0) (/= x1 run-x1) (/= y1 run-y1))
                             (end-run)
                             (setf clipped t))
                           ;; It starts a stretch of its own, to be copied for first.
                           (when (= kind dl:+command-backdrop+)
                             (end-run)
                             (setf backdrop 1
                                   clipped t))
                           (let ((offset (the fixnum (* instances +instance-bytes+))))
                             (declare (type fixnum offset))
                             (compat:write-single sap offset ix)
                             (compat:write-single sap (+ offset 4) iy)
                             (compat:write-single sap (+ offset 8) iw)
                             (compat:write-single sap (+ offset 12) ih)
                             (compat:write-single sap (+ offset 16) (aref params i))
                             (compat:write-u32 sap (+ offset 20) (aref colors i))
                             (compat:write-u32 sap (+ offset 24) kind)
                             (compat:write-single sap (+ offset 28) ex))
                           (incf instances))))))))
      (end-run))
    (setf (runs-count runs) count-of-runs
          (runs-clipped runs) (or clipped (and (= count-of-runs 1)
                                               (or (/= (aref scissors 0) 0)
                                                   (/= (aref scissors 1) 0)
                                                   (/= (aref scissors 2) view-x1)
                                                   (/= (aref scissors 3) view-y1))))
          (runs-clear-color-p runs) clear-p
          (runs-clear-color runs) clear-col)
    instances))
