(defpackage #:almighty-bolt/clock
  (:use #:cl)
  (:export #:nanoseconds
           #:now-ns
           #:*time-source*
           #:real-time-source
           #:with-time-source
           #:virtual-clock
           #:make-virtual-clock
           #:virtual-clock-ns
           #:virtual-clock-source
           #:advance-virtual-clock))

(in-package #:almighty-bolt/clock)

;;; All time in the library goes through NOW-NS, so replay can substitute a
;;; virtual clock by rebinding *TIME-SOURCE*. Nothing else in the library calls
;;; the system clock.

(deftype nanoseconds ()
  "Nanoseconds since an arbitrary start. Fits a fixnum for about 146 years."
  '(unsigned-byte 62))

#+darwin
(defconstant +clock-uptime-raw+ 8
  "CLOCK_UPTIME_RAW from <time.h> on macOS: monotonic, unaffected by clock
adjustments, paused while the machine sleeps. It shares its base with
mach_absolute_time, which NSEvent timestamps also use.")

#+win32
(defvar *ticks-per-second* 0
  "QueryPerformanceFrequency: how many ticks of the performance counter make a second. It is fixed
when Windows starts, and read the first time the clock is.")

#+win32
(defun performance-counter ()
  "QueryPerformanceCounter: Windows's monotonic clock, in ticks of *TICKS-PER-SECOND*."
  (cffi:with-foreign-object (ticks :int64)
    (cffi:foreign-funcall "QueryPerformanceCounter" :pointer ticks :int)
    (cffi:mem-ref ticks :int64)))

#+linux
(defconstant +clock-monotonic+ 1
  "CLOCK_MONOTONIC from <time.h> on Linux: monotonic, paused while the machine sleeps.")

;; ECL reads its clock with C written in place, so that what runs on a phone needs no CFFI.
#+ecl (ffi:clines "#include <time.h>")

(defun real-time-source ()
  "Nanoseconds on the operating system's monotonic clock."
  #+(and ecl (not win32))
  (the nanoseconds
       (ffi:c-inline () () :uint64-t
                     "struct timespec t;
                      clock_gettime(CLOCK_MONOTONIC, &t);
                      @(return) = (uint64_t)t.tv_sec * 1000000000ull + (uint64_t)t.tv_nsec;"
                     :side-effects t))
  #+(and sbcl darwin)
  (the nanoseconds
       (cffi:foreign-funcall "clock_gettime_nsec_np"
                             :int +clock-uptime-raw+
                             :unsigned-long-long))
  #+win32
  (let ((per-second *ticks-per-second*))
    (when (zerop per-second)
      (setf per-second (cffi:with-foreign-object (frequency :int64)
                         (cffi:foreign-funcall "QueryPerformanceFrequency" :pointer frequency :int)
                         (cffi:mem-ref frequency :int64))
            *ticks-per-second* per-second))
    ;; Whole seconds and the ticks left over apart, so that no product is a bignum and nothing
    ;; is allocated: the ticks left over are fewer than a second's.
    (multiple-value-bind (seconds ticks) (floor (performance-counter) per-second)
      (the nanoseconds (+ (* seconds 1000000000) (floor (* ticks 1000000000) per-second)))))
  #+(and sbcl linux)
  (cffi:with-foreign-object (time :int64 2)  ; struct timespec: seconds, then nanoseconds
    (cffi:foreign-funcall "clock_gettime" :int +clock-monotonic+ :pointer time :int)
    (the nanoseconds
         (+ (* (the (unsigned-byte 32) (cffi:mem-aref time :int64 0)) 1000000000)
            (the (unsigned-byte 30) (cffi:mem-aref time :int64 1)))))
  ;; Elsewhere, until the platform's own clock is read here: SBCL's, in microseconds.
  #-(or ecl darwin win32 linux)
  (the nanoseconds (* (get-internal-real-time)
                      (floor 1000000000 internal-time-units-per-second))))

(defvar *time-source* 'real-time-source
  "A function of no arguments (or a symbol naming one) that returns the current
time in nanoseconds. Rebind it with WITH-TIME-SOURCE; never call the system
clock directly.")

(declaim (inline now-ns))
(defun now-ns ()
  "The current time in nanoseconds, from the library's clock."
  (the nanoseconds (funcall *time-source*)))

(defmacro with-time-source ((source) &body body)
  "Run BODY with SOURCE as the library's clock."
  `(let ((*time-source* ,source))
     ,@body))

;;; A virtual clock only moves when told to. Replay advances it from the
;;; script's timeline.

(defstruct (virtual-clock (:constructor make-virtual-clock (&optional (ns 0))))
  (ns 0 :type nanoseconds))

(defun virtual-clock-source (clock)
  "A time source that reads CLOCK."
  (lambda () (virtual-clock-ns clock)))

(defun advance-virtual-clock (clock delta-ns)
  "Move CLOCK forward by DELTA-NS nanoseconds and return the new time."
  (check-type delta-ns (unsigned-byte 62))
  (incf (virtual-clock-ns clock) delta-ns))
