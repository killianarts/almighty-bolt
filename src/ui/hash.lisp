(defpackage #:almighty-bolt/ui/hash
  (:use #:cl)
  (:local-nicknames (#:compat #:almighty-bolt/compat))
  (:export #:mix
           #:hash-of
           #:+seed+))

(in-package #:almighty-bolt/ui/hash)

;;; The hashes the immediate app compares to tell whether what it described this frame is
;;; what it described last frame: each box has one for what decides its size and one for what
;;; decides how it looks, folded together with those of its children. A hash is a fixnum
;;; (COMPAT:HASH) made with arithmetic that does not allocate.

(defconstant +seed+ (ldb (byte compat:+hash-bits+ 0) #x2545F4914F6CDD1D))

(declaim (inline mix))
(defun mix (hash value)
  "HASH, a hash, with VALUE (any fixnum) folded into it."
  (declare (type compat:hash hash) (type fixnum value)
           (optimize speed (safety 0)))
  #+sbcl
  (let ((h (ldb (byte 64 0) (logxor hash (ldb (byte 64 0) value)))))
    (declare (type (unsigned-byte 64) h))
    (setf h (ldb (byte 64 0) (* h 1099511628211)))
    (ldb (byte compat:+hash-bits+ 0) (logxor h (ash h -29))))
  ;; The same in C: ECL has no arithmetic modulo 2^64 of its own, and would make bignums, several
  ;; for every value of every box in every frame.
  #+ecl
  (ffi:c-inline (hash value) (:fixnum :fixnum) :fixnum
                "{ unsigned long long h = ((unsigned long long)(#0) ^ (unsigned long long)(#1)) * 1099511628211ULL;
                   @(return) = (cl_fixnum)((h ^ (h >> 29)) & MOST_POSITIVE_FIXNUM); }"
                :one-liner nil :side-effects nil))

(declaim (inline hash-of))
(defun hash-of (object)
  "A fixnum for OBJECT: numbers and characters by value, strings by their characters, T and
NIL as themselves, and anything else by SXHASH. Inline, so that a call on a slot of a known
type is the hash of that type and no dispatch."
  (typecase object
    (null 0)
    ((eql t) 1)
    (fixnum object)
    (single-float (compat:float-bits object))
    (t (sxhash object))))
