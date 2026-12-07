(defpackage #:almighty-bolt/render/instances
  (:use #:cl)
  (:local-nicknames (#:dl #:almighty-bolt/display-list))
  (:export #:+instance-bytes+
           #:runs
           #:make-runs
           #:runs-count
           #:runs-clipped
           #:run-first
           #:run-length
           #:run-scissor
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
  (count 0 :type fixnum)
  ;; Whether the display list had a clip in it: without one, it is one draw of every instance.
  (clipped nil :type boolean)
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

(defun copy-commands (runs display-list sap capacity width height scale)
  "Write the drawing commands of DISPLAY-LIST as instances into the memory at SAP, which has room
for CAPACITY of them, and note in RUNS the stretches that share a clip. WIDTH and HEIGHT are the
size of the drawing area in points and SCALE the pixels a point. Returns how many instances there
are."
  (declare (type runs runs) (type dl:display-list display-list) (type fixnum capacity)
           (type single-float width height scale)
           (optimize (speed 1) (safety 1)))
  (let* ((count (dl:display-list-count display-list))
         (firsts (runs-firsts runs))
         (lengths (runs-lengths runs))
         (scissors (runs-scissors runs))
         (stack (runs-clip-stack runs))
         (instances 0)
         (count-of-runs 0)
         (depth 0)
         (run-first 0)
         (clipped nil)
         ;; The clip that is on now, in pixels: from x0, y0 up to x1, y1.
         (x0 0) (y0 0)
         (x1 (round (* width scale))) (y1 (round (* height scale))))
    (declare (type fixnum instances count-of-runs depth run-first x0 y0 x1 y1))
    (when (> count capacity)
      (error "The display list has ~d commands but the renderer holds ~d." count capacity))
    (flet ((end-run ()
             ;; Note the instances since the last stretch ended as a stretch with the
             ;; clip that is on.
             (when (> instances run-first)
               (when (>= count-of-runs +max-runs+)
                 (error "A frame has more than ~d stretches with one clip." +max-runs+))
               (setf (aref firsts count-of-runs) run-first
                     (aref lengths count-of-runs) (- instances run-first)
                     (aref scissors (* 4 count-of-runs)) x0
                     (aref scissors (+ (* 4 count-of-runs) 1)) y0
                     (aref scissors (+ (* 4 count-of-runs) 2)) (max 0 (- x1 x0))
                     (aref scissors (+ (* 4 count-of-runs) 3)) (max 0 (- y1 y0)))
               (incf count-of-runs))
             (setf run-first instances)))
      (dotimes (i count)
        (let ((kind (dl:display-list-kind display-list i)))
          (cond
            ((= kind dl:+command-clip+)
             (end-run)
             (setf clipped t)
             (when (>= depth +max-clip-depth+)
               (error "More than ~d clips are on at once." +max-clip-depth+))
             (setf (aref stack (* 4 depth)) x0
                   (aref stack (+ (* 4 depth) 1)) y0
                   (aref stack (+ (* 4 depth) 2)) x1
                   (aref stack (+ (* 4 depth) 3)) y1)
             (incf depth)
             (let ((left (floor (* scale (dl:display-list-x display-list i))))
                   (top (floor (* scale (dl:display-list-y display-list i))))
                   (right (ceiling (* scale (+ (dl:display-list-x display-list i)
                                               (dl:display-list-width display-list i)))))
                   (bottom (ceiling (* scale (+ (dl:display-list-y display-list i)
                                                (dl:display-list-height display-list i))))))
               (setf x0 (max x0 left) y0 (max y0 top)
                     x1 (min x1 right) y1 (min y1 bottom))))
            ((= kind dl:+command-unclip+)
             (end-run)
             (when (plusp depth)
               (decf depth)
               (setf x0 (aref stack (* 4 depth))
                     y0 (aref stack (+ (* 4 depth) 1))
                     x1 (aref stack (+ (* 4 depth) 2))
                     y1 (aref stack (+ (* 4 depth) 3)))))
            (t
             (let ((offset (* instances +instance-bytes+)))
               (setf (sb-sys:sap-ref-single sap offset) (dl:display-list-x display-list i)
                     (sb-sys:sap-ref-single sap (+ offset 4)) (dl:display-list-y display-list i)
                     (sb-sys:sap-ref-single sap (+ offset 8)) (dl:display-list-width display-list i)
                     (sb-sys:sap-ref-single sap (+ offset 12)) (dl:display-list-height display-list i)
                     (sb-sys:sap-ref-single sap (+ offset 16)) (dl:display-list-parameter display-list i)
                     (sb-sys:sap-ref-32 sap (+ offset 20)) (dl:display-list-color display-list i)
                     (sb-sys:sap-ref-32 sap (+ offset 24)) kind
                     (sb-sys:sap-ref-single sap (+ offset 28)) (dl:display-list-extra display-list i)))
             (incf instances)))))
      (end-run))
    (setf (runs-count runs) count-of-runs
          (runs-clipped runs) clipped)
    instances))
