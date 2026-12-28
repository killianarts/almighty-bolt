(defpackage #:almighty-bolt/compat
  (:use #:cl)
  (:export #:make-lock
           #:with-lock
           #:make-waitqueue
           #:condition-wait
           #:condition-notify
           #:condition-broadcast
           #:make-semaphore
           #:signal-semaphore
           #:wait-on-semaphore
           #:make-thread
           #:current-thread
           #:float-bits
           #:+hash-bits+
           #:hash
           #:atomic-incf
           #:bytes-consed
           #:gc-run-time
           #:collect-garbage
           #:exit-process
           #:foreign-pointer
           #:write-single
           #:write-u32))

(in-package #:almighty-bolt/compat)

;;; What the library asks of a Lisp beyond the standard. SBCL is what it is developed on; ECL is
;;; what runs it on iOS and Android, where code must be compiled ahead of time. The platforms' own
;;; files (AppKit, Win32, the Linux ones) are SBCL's and do not come here.
;;;
;;; On SBCL each of these is the SBCL operator itself, expanded or inlined in place: a frame calls
;;; several of them, and must not cons to do it.

;;; --- locks, queues, semaphores and threads ---

(defun make-lock (name)
  "A lock that one thread at a time holds. It is not recursive."
  #+sbcl (sb-thread:make-mutex :name name)
  #+ecl (mp:make-lock :name name :recursive nil))

(defmacro with-lock ((lock) &body body)
  "Run BODY with LOCK held."
  #+sbcl `(sb-thread:with-mutex (,lock) ,@body)
  #+ecl `(mp:with-lock (,lock) ,@body))

(defun make-waitqueue (name)
  "A queue of threads that wait, under a lock, to be told that something has changed."
  #+sbcl (sb-thread:make-waitqueue :name name)
  #+ecl (progn name (mp:make-condition-variable)))

(defun condition-wait (queue lock &key timeout)
  "Wait on QUEUE, letting go of LOCK, which the caller holds, until another thread notifies QUEUE or
TIMEOUT seconds pass. LOCK is held again on return either way. True if woken, NIL if it timed out."
  #+sbcl (let ((woken (sb-thread:condition-wait queue lock :timeout timeout)))
           ;; A wait that times out may return without the lock.
           (unless (sb-thread:holding-mutex-p lock)
             (sb-thread:grab-mutex lock))
           woken)
  #+ecl (if timeout
            (mp:condition-variable-timedwait queue lock timeout)
            (progn (mp:condition-variable-wait queue lock) t)))

(defun condition-notify (queue)
  "Wake one thread that waits on QUEUE. The caller holds the lock it waits with."
  #+sbcl (sb-thread:condition-notify queue)
  #+ecl (mp:condition-variable-signal queue))

(defun condition-broadcast (queue)
  "Wake every thread that waits on QUEUE. The caller holds the lock they wait with."
  #+sbcl (sb-thread:condition-broadcast queue)
  #+ecl (mp:condition-variable-broadcast queue))

(defun make-semaphore ()
  "A count that a thread waits to take from."
  #+sbcl (sb-thread:make-semaphore)
  #+ecl (mp:make-semaphore))

(defun signal-semaphore (semaphore)
  #+sbcl (sb-thread:signal-semaphore semaphore)
  #+ecl (mp:signal-semaphore semaphore))

(defun wait-on-semaphore (semaphore &key timeout)
  "Take one from SEMAPHORE's count, waiting for it at most TIMEOUT seconds. NIL if it timed out."
  #+sbcl (sb-thread:wait-on-semaphore semaphore :timeout timeout)
  #+ecl (mp:wait-on-semaphore semaphore :timeout timeout))

(defun make-thread (function &key (name "almighty-bolt") arguments)
  "A new thread that calls FUNCTION with ARGUMENTS."
  #+sbcl (sb-thread:make-thread function :name name :arguments arguments)
  #+ecl (mp:process-run-function name (lambda () (apply function arguments))))

(defun current-thread ()
  "The thread that is running."
  #+sbcl sb-thread:*current-thread*
  #+ecl mp:*current-process*)

;;; --- numbers ---

(defconstant +hash-bits+ #.(integer-length most-positive-fixnum)
  "The width of a hash that is a fixnum, so that one made and compared every frame never conses: 62
bits on SBCL and 61 on ECL.")

(deftype hash ()
  "A hash the ui makes and compares within one Lisp."
  `(unsigned-byte ,+hash-bits+))

(declaim (inline float-bits))
(defun float-bits (float)
  "The bits of the single float FLOAT, as an integer (signed or not, as the Lisp has it)."
  (declare (type single-float float))
  #+sbcl (sb-kernel:single-float-bits float)
  #+ecl (si:single-float-bits float))

(defmacro atomic-incf (place)
  "Add one to PLACE (the car of a cons) so that no two threads get the same number, and return what
it held before."
  #+sbcl `(sb-ext:atomic-incf ,place)
  #+ecl `(mp:atomic-incf ,place))

;;; --- what a frame's numbers are measured with ---

;; ECL's own count, SI:GC-STATS, adds what was allocated since the last collection again every time
;; it is asked, so the collector is asked instead.
#+ecl (ffi:clines "extern size_t GC_get_total_bytes(void);")

;; Not inline on ECL: it then moved the call to where the value was used, so that a count taken
;; before some work and one taken after it did not differ by what the work allocated.
#+sbcl (declaim (inline bytes-consed))
(defun bytes-consed ()
  "How many bytes the Lisp has allocated since it started."
  #+sbcl (sb-ext:get-bytes-consed)
  #+ecl (ffi:c-inline () () :object "ecl_make_unsigned_integer(GC_get_total_bytes())"
                      :one-liner t :side-effects t))

(declaim (inline gc-run-time))
(defun gc-run-time ()
  "The time spent collecting garbage so far, in internal time units, or 0 if the Lisp does not say."
  #+sbcl sb-ext:*gc-run-time*
  #+ecl 0)

(defun collect-garbage ()
  "Collect all the garbage, so that weak tables forget what nothing else holds."
  #+sbcl (sb-ext:gc :full t)
  #+ecl (ext:gc t))

(defun exit-process (code)
  "End the process with CODE, without unwinding."
  #+sbcl (sb-ext:exit :code code :abort t)
  #+ecl (ext:quit code))

;;; --- foreign memory ---

(deftype foreign-pointer ()
  "An address in foreign memory, as the Lisp's foreign interface has it."
  #+sbcl 'sb-sys:system-area-pointer
  #+ecl 'si:foreign-data)

(defmacro write-single (pointer offset value)
  "Store the single float VALUE, OFFSET bytes from POINTER."
  #+sbcl `(setf (sb-sys:sap-ref-single ,pointer ,offset) ,value)
  #+ecl `(ffi:c-inline (,pointer ,offset ,value) (:object :fixnum :float) :void
                       "*(float *)((#0)->foreign.data + (#1)) = (#2);"))

(defmacro write-u32 (pointer offset value)
  "Store the unsigned 32-bit word VALUE, OFFSET bytes from POINTER."
  #+sbcl `(setf (sb-sys:sap-ref-32 ,pointer ,offset) ,value)
  #+ecl `(ffi:c-inline (,pointer ,offset ,value) (:object :fixnum :uint32-t) :void
                       "*(uint32_t *)((#0)->foreign.data + (#1)) = (#2);"))
