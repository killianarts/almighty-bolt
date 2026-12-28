(defpackage #:almighty-bolt/ui/animate
  (:use #:cl)
  (:local-nicknames (#:hash #:almighty-bolt/ui/hash)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:physics #:almighty-bolt/ui/physics)
                    (#:core #:almighty-bolt/internals))
  (:export #:spring
           #:tween
           #:ease))

(in-package #:almighty-bolt/ui/animate)

;;; Numbers that go to where they are told over time: a sheet that slides up, a bar that fills. The
;;; app says each frame where the number named ID is going, and is told where it has got to; while it
;;; is on its way, frames are asked for. A number seen for the first time is where it is going, unless
;;; :FROM says where it starts. For a person who asked for less motion, it is there at once.

(defstruct (animation (:constructor make-animation (target from start)))
  (target 0d0 :type double-float)
  ;; Where it set out from, how fast it was going then, and when.
  (from 0d0 :type double-float)
  (velocity 0d0 :type double-float)
  (start 0 :type integer))

(defun animation-of (ui id target from now)
  "The animation called ID, made going from FROM to TARGET if there is none."
  (ui:state-of ui (hash:mix (hash:hash-of :animation) (hash:hash-of id))
               (lambda () (make-animation target (if from (float from 1d0) target) now))))

(defun arrive (animation value)
  "ANIMATION is at rest at VALUE."
  (setf (animation-from animation) value
        (animation-velocity animation) 0d0
        (animation-target animation) value)
  (float value 1f0))

(defun on-the-way (ui value)
  (let ((context (ui:ui-context ui)))
    (when context
      (core:request-frame context)))
  (float value 1f0))

(defun at-once-p (ui)
  (let ((context (ui:ui-context ui)))
    (and context (core:context-reduced-motion-p context))))

(defun spring (id target &key from (response 0.35) (damping 1.0))
  "Where the number called ID has got to on its way to TARGET, moved as a spring moves it: RESPONSE is
about how many seconds it takes, and DAMPING 1 comes to rest without passing the target, less swings
past it. A target that changes on the way is made for from where the number is, at the speed it has.
FROM is where it starts the first time."
  (let* ((ui ui:*ui*)
         (now (core:now-ns))
         (target (float target 1d0))
         (animation (animation-of ui id target from now))
         (omega (/ (* 2 pi) (max 0.01d0 (float response 1d0)))))
    (if (at-once-p ui)
        (arrive animation target)
        (multiple-value-bind (away speed)
            (physics:spring (- (animation-from animation) (animation-target animation))
                            (animation-velocity animation) omega damping
                            (/ (- now (animation-start animation)) 1d9))
          (let ((value (+ (animation-target animation) away)))
            (unless (= target (animation-target animation))
              (setf (animation-target animation) target
                    (animation-from animation) value
                    (animation-velocity animation) speed
                    (animation-start animation) now
                    away (- value target)))
            (if (and (< (abs away) 0.005d0) (< (abs speed) 0.05d0))
                (arrive animation target)
                (on-the-way ui value)))))))

(defun ease (easing share)
  (ecase easing
    (:linear share)
    (:ease-in (* share share share))
    (:ease-out (- 1d0 (expt (- 1d0 share) 3)))
    (:ease-in-out (if (< share 0.5d0)
                      (* 4 share share share)
                      (- 1d0 (/ (expt (- 2d0 (* 2 share)) 3) 2))))))

(defun tween (id target &key from (duration 0.25) (easing :ease-out))
  "Where the number called ID has got to on its way to TARGET, which it reaches in DURATION seconds,
along the curve EASING: :linear, :ease-in, :ease-out or :ease-in-out. A target that changes on the way
is made for from where the number is. FROM is where it starts the first time."
  (let* ((ui ui:*ui*)
         (now (core:now-ns))
         (target (float target 1d0))
         (animation (animation-of ui id target from now)))
    (if (at-once-p ui)
        (arrive animation target)
        (flet ((value ()
                 (let ((share (if (plusp duration)
                                  (max 0d0 (min 1d0 (/ (- now (animation-start animation))
                                                       (* duration 1d9))))
                                  1d0)))
                   (values (+ (animation-from animation)
                              (* (- (animation-target animation) (animation-from animation))
                                 (ease easing share)))
                           share))))
          (unless (= target (animation-target animation))
            (let ((here (value)))
              (setf (animation-from animation) here
                    (animation-target animation) target
                    (animation-start animation) now)))
          (multiple-value-bind (value share) (value)
            (if (or (>= share 1d0) (= (animation-from animation) target))
                (arrive animation target)
                (on-the-way ui value)))))))
