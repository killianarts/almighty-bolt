(defpackage #:almighty-bolt/text/common
  (:use #:cl)
  (:export #:+weights+
           #:weight-number
           #:+glyph-padding+))

(in-package #:almighty-bolt/text/common)

;;; Shared font weight tables and glyph rasterization padding across text backends
;;; (Core Text on macOS and DirectWrite on Windows).

(defparameter +weights+
  '((:thin 100) (:extra-light 200) (:light 300) (:regular 400) (:medium 500) (:semibold 600)
    (:bold 700) (:extra-bold 800) (:black 900))
  "The weights by name, as CSS numbers them.")

(defun weight-number (weight)
  "WEIGHT as a number from 1 to 1000: a number, or one of the names of +WEIGHTS+ (NIL is
regular)."
  (cond ((null weight) 400)
        ((and (integerp weight) (<= 1 weight 1000)) weight)
        ((second (assoc weight +weights+)))
        (t (error "~s is not a weight: a number from 1 to 1000 (400 is regular, 700 bold), or one ~
                   of ~{~(~s~)~^, ~}." weight (mapcar #'first +weights+)))))

(defconstant +glyph-padding+ 2
  "Empty pixels kept round a rasterized glyph so antialiased ink edges are never clipped.")
