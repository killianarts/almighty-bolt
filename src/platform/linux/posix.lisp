(defpackage #:almighty-bolt/platform/linux/posix
  (:use #:cl)
  (:export #:with-traps-masked))

(in-package #:almighty-bolt/platform/linux/posix)

;;; What Linux's parts of the library share.

(defmacro with-traps-masked (&body body)
  "Run BODY with the floating-point traps masked, as C libraries expect of their caller: Mesa,
FreeType, Pango and the image loaders compute infinities and invalid values on purpose, which SBCL
on x86-64 would otherwise take for errors."
  `(sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
     ,@body))
