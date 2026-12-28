(defpackage #:almighty-bolt/ui/physics
  (:use #:cl)
  (:export #:rubber-band
           #:rubber-pull
           #:spring
           #:motion
           #:fling-motion
           #:spline-motion
           #:over-motion
           #:stretch-motion
           #:motion-at
           #:+least-fling-speed+))

(in-package #:almighty-bolt/ui/physics)

;;; How what is scrolled by a finger goes on moving. Every motion is a function of the time since it
;;; began, so that it goes the same way whatever the frames are, and asking twice in a frame gives
;;; one answer.
;;;
;;; As on an iPhone (:IOS), a fling slows by the same share every millisecond, what is pulled past an
;;; end follows less and less far, and a spring brings it back. As on Android, a fling goes a distance
;;; that its speed decides, along a curve (OverScroller's), and stops at the end it comes to; what is
;;; pulled past it is not moved but stretched (STRETCH, a share of the window's height), and the
;;; stretch eases back.

(defconstant +least-fling-speed+ 50f0
  "The speed, in points a second, under which a finger that lifts leaves what it scrolled where it is.")

;;; --- past an end ---

(defun rubber-band (pull height)
  "How far past its end a window HEIGHT points tall shows, for a finger that has pulled PULL points
past it."
  (if (or (zerop pull) (<= height 0))
      0f0
      (let ((far (abs pull)))
        (float (* (signum pull) height (- 1d0 (/ 1d0 (+ 1d0 (/ (* 0.55d0 far) height)))))
               1f0))))

(defun rubber-pull (over height)
  "RUBBER-BAND backwards: how far a finger has pulled for OVER points to show."
  (if (or (zerop over) (<= height 0))
      0f0
      (let ((share (min 0.99d0 (/ (abs over) height))))
        (float (* (signum over) (/ height 0.55d0) (/ share (- 1d0 share))) 1f0))))

;;; --- a spring ---

(defun spring (from velocity omega damping time)
  "Where a damped spring let go at FROM with VELOCITY is after TIME seconds, and how fast, as two
values: it comes to rest at 0. OMEGA is its speed in radians a second, and DAMPING how much it is
held back: 1 comes to rest without passing it, less swings past."
  (let ((from (float from 1d0))
        (velocity (float velocity 1d0))
        (omega (float omega 1d0))
        (damping (float damping 1d0))
        (time (max 0d0 (float time 1d0))))
    (if (>= damping 1d0)
        (let ((c (+ velocity (* omega from)))
              (fade (exp (- (* omega time)))))
          (values (* (+ from (* c time)) fade)
                  (* (- velocity (* omega c time)) fade)))
        (let* ((swing (* omega (sqrt (- 1d0 (* damping damping)))))
               (decay (* damping omega))
               (b (/ (+ velocity (* decay from)) swing))
               (fade (exp (- (* decay time))))
               (cos (cos (* swing time)))
               (sin (sin (* swing time))))
          (values (* fade (+ (* from cos) (* b sin)))
                  (* fade (- (* velocity cos)
                             (* (+ (* swing from) (* decay b)) sin))))))))

;;; --- motions ---

(defstruct (motion (:constructor make-motion (kind start from velocity &optional (duration 0d0)
                                                                             (distance 0d0))))
  ;; :FLING and :SPLINE move the offset; :OVER brings back what shows past an end, and :STRETCH
  ;; eases a stretch.
  (kind :fling :type (member :fling :spline :over :stretch) :read-only t)
  ;; When it began, in nanoseconds.
  (start 0 :type integer :read-only t)
  (from 0d0 :type double-float :read-only t)
  (velocity 0d0 :type double-float :read-only t)
  ;; A spline's: how long it takes in seconds and how far it goes in points.
  (duration 0d0 :type double-float :read-only t)
  (distance 0d0 :type double-float :read-only t))

;; A fling keeps 0.998 of its speed each millisecond: it loses this share of it a second.
(defconstant +fling-decay+ (* -1000d0 (log 0.998d0)))

(defun fling-motion (now offset velocity)
  "An iPhone's fling from OFFSET at VELOCITY points a second, begun at NOW."
  (make-motion :fling now (float offset 1d0) (float velocity 1d0)))

(defconstant +inflexion+ 0.35d0)
;; OverScroller's friction times what it calls the physical coefficient, at 160 points an inch.
(defconstant +spline-friction+ (* 0.015d0 9.80665d0 39.37d0 160d0 0.84d0))
(defconstant +spline-rate+ (/ (log 0.78d0) (log 0.9d0)))

(defun spline-motion (now offset velocity)
  "Android's fling from OFFSET at VELOCITY points a second, begun at NOW."
  (let* ((speed (abs (float velocity 1d0)))
         (l (log (/ (* +inflexion+ speed) +spline-friction+)))
         (duration (exp (/ l (- +spline-rate+ 1d0))))
         (distance (* (signum velocity) +spline-friction+ (exp (* (/ +spline-rate+ (- +spline-rate+ 1d0)) l)))))
    (make-motion :spline now (float offset 1d0) (float velocity 1d0) duration (float distance 1d0))))

(defun spline-position (share)
  "How much of its distance a spline fling has gone when SHARE of its time has passed (OverScroller's
curve)."
  (let* ((share (max 0d0 (min 1d0 share)))
         (p1 (* 0.5d0 +inflexion+))
         (p2 (- 1d0 (* 1d0 (- 1d0 +inflexion+))))
         (low 0d0)
         (high 1d0)
         (x 0.5d0))
    (dotimes (i 40)
      (setf x (/ (+ low high) 2d0))
      (let ((time (+ (* 3d0 x (- 1d0 x) (+ (* (- 1d0 x) p1) (* x p2))) (* x x x))))
        (if (> time share)
            (setf high x)
            (setf low x))))
    (+ (* 3d0 x (- 1d0 x) (+ (* (- 1d0 x) 0.5d0) x)) (* x x x))))

(defun over-motion (now over velocity)
  "A spring that brings back OVER points that show past an end, going at VELOCITY, begun at NOW."
  (make-motion :over now (float over 1d0) (float velocity 1d0)))

(defun stretch-motion (now stretch velocity)
  "A stretch of STRETCH, changing by VELOCITY a second, that eases away, begun at NOW."
  (make-motion :stretch now (float stretch 1d0) (float velocity 1d0)))

(defun motion-at (motion now most height)
  "Where MOTION has got to at NOW, for a window HEIGHT points tall on what can be scrolled to MOST,
as four values: the offset, or NIL if it does not move it; the points that show past an end; the
stretch; and the motion there is from here, or NIL when it has come to rest."
  (let ((time (max 0d0 (/ (- now (motion-start motion)) 1d9)))
        (from (motion-from motion))
        (velocity (motion-velocity motion))
        (most (float most 1d0))
        (height (max 1d0 (float height 1d0))))
    (flet ((end-of (offset) (if (< offset 0d0) 0d0 most))
           (after (seconds) (+ (motion-start motion) (round (* seconds 1d9)))))
      (ecase (motion-kind motion)
        (:fling
         (let* ((fade (exp (- (* +fling-decay+ time))))
                (offset (+ from (/ (* velocity (- 1d0 fade)) +fling-decay+)))
                (speed (* velocity fade)))
           (cond ((<= 0d0 offset most)
                  (values offset 0f0 0f0 (and (>= (abs speed) 10d0) motion)))
                 (t
                  ;; It came to an end: what speed it had left there goes into the spring.
                  (let* ((end (end-of offset))
                         (left (- 1d0 (/ (* (- end from) +fling-decay+) velocity)))
                         (when-there (if (< 0d0 left 1d0) (/ (- (log left)) +fling-decay+) 0d0))
                         (spring (over-motion (after when-there) 0d0
                                              (* velocity (exp (- (* +fling-decay+ when-there)))))))
                    (multiple-value-bind (ignored over stretch next) (motion-at spring now most height)
                      (declare (ignore ignored))
                      (values end over stretch next)))))))
        (:spline
         (let* ((duration (motion-duration motion))
                (distance (motion-distance motion))
                (share (if (plusp duration) (min 1d0 (/ time duration)) 1d0))
                (offset (+ from (* distance (spline-position share)))))
           (cond ((<= 0d0 offset most)
                  (values offset 0f0 0f0 (and (< share 1d0) motion)))
                 (t
                  (let* ((end (end-of offset))
                         (there (if (zerop distance) 0d0 (/ (- end from) distance)))
                         (low 0d0)
                         (high 1d0))
                    (dotimes (i 40)
                      (let ((middle (/ (+ low high) 2d0)))
                        (if (< (spline-position middle) there)
                            (setf low middle)
                            (setf high middle))))
                    (let* ((speed (* distance (/ (- (spline-position (+ low 0.001d0))
                                                    (spline-position (- low 0.001d0)))
                                                 (* 0.002d0 duration))))
                           (absorb (stretch-motion (after (* low duration)) 0d0 (/ speed height))))
                      (multiple-value-bind (ignored over stretch next) (motion-at absorb now most height)
                        (declare (ignore ignored))
                        (values end over stretch next))))))))
        (:over
         (multiple-value-bind (over speed) (spring from velocity 12d0 1d0 time)
           (if (and (< (abs over) 0.5d0) (< (abs speed) 10d0))
               (values nil 0f0 0f0 nil)
               (values nil (float over 1f0) 0f0 motion))))
        (:stretch
         (multiple-value-bind (stretch speed) (spring from velocity 14d0 1d0 time)
           (if (and (< (abs stretch) 0.002d0) (< (abs speed) 0.02d0))
               (values nil 0f0 0f0 nil)
               (values nil 0f0 (float (max -1d0 (min 1d0 stretch)) 1f0) motion))))))))
