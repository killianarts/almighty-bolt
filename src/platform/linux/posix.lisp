(defpackage #:almighty-bolt/platform/linux/posix
  (:use #:cl)
  (:export #:with-traps-masked
           #:errno
           #:close-fd
           #:make-eventfd
           #:signal-eventfd
           #:drain-fd
           #:make-timerfd
           #:arm-timerfd
           #:disarm-timerfd
           #:make-pipe
           #:set-nonblocking
           #:read-some
           #:write-some
           #:map-file
           #:unmap
           #:wait-readable
           #:wait-writable
           #:with-environment-variable
           #:poll-fds
           #:+pollin+
           #:+pollout+
           #:+pollerr+
           #:+pollhup+))

(in-package #:almighty-bolt/platform/linux/posix)

;;; What Linux's parts of the library share: the float traps C libraries expect to be masked, and the
;;; few calls of the C library that the event loop needs (poll, an eventfd to wake it, a timerfd for
;;; key repeat, pipes for the clipboard, mmap for the keymap). The constants are Linux's, the same on
;;; x86-64 and arm64.

(defmacro with-traps-masked (&body body)
  "Run BODY with the floating-point traps masked, as C libraries expect of their caller: Mesa,
FreeType, Pango and the image loaders compute infinities and invalid values on purpose, which SBCL
on x86-64 would otherwise take for errors."
  `(sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
     ,@body))

(cffi:defcfun ("setenv" c-setenv) :int (name :string) (value :string) (overwrite :int))
(cffi:defcfun ("unsetenv" c-unsetenv) :int (name :string))

(defmacro with-environment-variable ((name value) &body body)
  "Run BODY with the environment variable NAME set to VALUE, as the C libraries read it, and then
leave it as it was."
  (let ((variable (gensym "NAME"))
        (before (gensym "BEFORE")))
    `(let* ((,variable ,name)
            (,before (sb-ext:posix-getenv ,variable)))
       (c-setenv ,variable ,value 1)
       (unwind-protect (progn ,@body)
         (if ,before
             (c-setenv ,variable ,before 1)
             (c-unsetenv ,variable))))))

(defconstant +o-nonblock+ #x800)
(defconstant +o-cloexec+ #x80000)
(defconstant +f-getfl+ 3)
(defconstant +f-setfl+ 4)
(defconstant +clock-monotonic+ 1)
(defconstant +pollin+ 1)
(defconstant +pollout+ 4)
(defconstant +pollerr+ 8)
(defconstant +pollhup+ 16)
(defconstant +prot-read+ 1)
(defconstant +map-private+ 2)
(defconstant +eintr+ 4)
(defconstant +eagain+ 11)

(cffi:defcfun ("__errno_location" errno-location) :pointer)

(defun errno ()
  (cffi:mem-ref (errno-location) :int))

(cffi:defcfun ("close" c-close) :int (fd :int))

(defun close-fd (fd)
  "Close the file descriptor FD, if it is one."
  (when (and fd (>= fd 0))
    (c-close fd))
  nil)

(cffi:defcfun ("eventfd" c-eventfd) :int (initial :uint) (flags :int))
(cffi:defcfun ("read" c-read) :long (fd :int) (buffer :pointer) (count :unsigned-long))
(cffi:defcfun ("write" c-write) :long (fd :int) (buffer :pointer) (count :unsigned-long))

(defun make-eventfd ()
  "A descriptor that becomes readable when SIGNAL-EVENTFD has been called on it."
  (let ((fd (c-eventfd 0 (logior +o-cloexec+ +o-nonblock+))))
    (when (minusp fd)
      (error "eventfd failed (errno ~d)." (errno)))
    fd))

(defun signal-eventfd (fd)
  (cffi:with-foreign-object (value :uint64)
    (setf (cffi:mem-ref value :uint64) 1)
    (c-write fd value 8)))

(defun drain-fd (fd)
  "Read and drop what FD, a non-blocking eventfd or timerfd, holds."
  (cffi:with-foreign-object (value :uint64)
    (c-read fd value 8)))

(cffi:defcfun ("timerfd_create" c-timerfd-create) :int (clock :int) (flags :int))
(cffi:defcfun ("timerfd_settime" c-timerfd-settime) :int (fd :int) (flags :int) (new :pointer) (old :pointer))

(defun make-timerfd ()
  "A timer on the monotonic clock, readable when it has expired."
  (let ((fd (c-timerfd-create +clock-monotonic+ (logior +o-cloexec+ +o-nonblock+))))
    (when (minusp fd)
      (error "timerfd_create failed (errno ~d)." (errno)))
    fd))

(defun set-timer (fd first interval)
  "Make the timer FD expire after FIRST seconds and then every INTERVAL seconds; zero FIRST stops it."
  ;; struct itimerspec: the interval, then the first expiry, each seconds and nanoseconds.
  (cffi:with-foreign-object (spec :long 4)
    (loop :for seconds :in (list interval first)
          :for i :from 0 :by 2
          :do (multiple-value-bind (whole rest) (floor (rational seconds))
                (setf (cffi:mem-aref spec :long i) whole
                      (cffi:mem-aref spec :long (1+ i)) (floor (* rest 1000000000)))))
    (c-timerfd-settime fd 0 spec (cffi:null-pointer))))

(defun arm-timerfd (fd first interval)
  (set-timer fd (max first 1/1000000) (max interval 0)))

(defun disarm-timerfd (fd)
  (set-timer fd 0 0))

(cffi:defcfun ("pipe2" c-pipe2) :int (fds :pointer) (flags :int))
(cffi:defcfun ("fcntl" c-fcntl) :int (fd :int) (command :int) &rest)

(defun make-pipe ()
  "A pipe, as two values: the end to read and the end to write. Both are closed on exec."
  (cffi:with-foreign-object (fds :int 2)
    (unless (zerop (c-pipe2 fds +o-cloexec+))
      (error "pipe2 failed (errno ~d)." (errno)))
    (values (cffi:mem-aref fds :int 0) (cffi:mem-aref fds :int 1))))

(defun set-nonblocking (fd)
  (let ((flags (c-fcntl fd +f-getfl+ :int 0)))
    (c-fcntl fd +f-setfl+ :int (logior flags +o-nonblock+))))

(defun read-some (fd vector start)
  "Read into VECTOR, a vector of bytes, from START. Returns the number of bytes read, 0 at the end of
the file, :AGAIN if FD has nothing now, or NIL on an error."
  (cffi:with-pointer-to-vector-data (data vector)
    (let ((n (c-read fd (cffi:inc-pointer data start) (- (length vector) start))))
      (cond ((>= n 0) n)
            ((member (errno) (list +eagain+ +eintr+)) :again)
            (t nil)))))

(defun write-some (fd vector start)
  "Write VECTOR, a vector of bytes, from START. Returns the number of bytes written, :AGAIN if FD
cannot take any now, or NIL on an error (the reader has gone)."
  (cffi:with-pointer-to-vector-data (data vector)
    (let ((n (c-write fd (cffi:inc-pointer data start) (- (length vector) start))))
      (cond ((>= n 0) n)
            ((member (errno) (list +eagain+ +eintr+)) :again)
            (t nil)))))

(cffi:defcfun ("mmap" c-mmap) :pointer
  (address :pointer) (length :unsigned-long) (protection :int) (flags :int) (fd :int) (offset :long))
(cffi:defcfun ("munmap" c-munmap) :int (address :pointer) (length :unsigned-long))

(defun map-file (fd size)
  "The first SIZE bytes of the file FD, mapped to read, or NIL if it cannot be mapped."
  (let ((address (c-mmap (cffi:null-pointer) size +prot-read+ +map-private+ fd 0)))
    (unless (eql (cffi:pointer-address address) (ldb (byte 64 0) -1))
      address)))

(defun unmap (address size)
  (c-munmap address size))

;;; --- poll ---

(cffi:defcfun ("poll" c-poll) :int (fds :pointer) (count :unsigned-long) (timeout :int))

(defun poll-fds (requests timeout)
  "Wait until one of REQUESTS, each a list of a descriptor and the events wanted (+POLLIN+,
+POLLOUT+), has something, at most TIMEOUT milliseconds (forever if negative). Returns a list of the
events that happened, in the order of REQUESTS, all zero if the time ran out or a signal came."
  (let ((count (length requests)))
    ;; struct pollfd: an int and two shorts, eight bytes.
    (cffi:with-foreign-object (fds :uint8 (* 8 (max count 1)))
      (loop :for (fd events) :in requests
            :for i :from 0
            :for pollfd := (cffi:inc-pointer fds (* 8 i))
            :do (setf (cffi:mem-ref pollfd :int 0) fd
                      (cffi:mem-ref pollfd :short 4) events
                      (cffi:mem-ref pollfd :short 6) 0))
      (let ((result (c-poll fds count timeout)))
        (loop :for i :below count
              :collect (if (plusp result)
                           (cffi:mem-ref fds :short (+ 6 (* 8 i)))
                           0))))))

(defun wait-readable (fd timeout)
  "True if FD has something to read within TIMEOUT milliseconds."
  (plusp (first (poll-fds (list (list fd +pollin+)) timeout))))

(defun wait-writable (fd timeout)
  (plusp (first (poll-fds (list (list fd +pollout+)) timeout))))
