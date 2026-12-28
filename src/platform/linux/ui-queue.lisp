(defpackage #:almighty-bolt/platform/linux/ui-queue
  (:use #:cl)
  (:local-nicknames (#:posix #:almighty-bolt/platform/linux/posix))
  (:export #:ui-thread-p
           #:queue-running-p
           #:start-queue
           #:stop-queue
           #:queue-fd
           #:drain-queue
           #:run-on-ui-thread
           #:run-on-ui-thread-later
           #:call-on-ui-thread))

(in-package #:almighty-bolt/platform/linux/ui-queue)

;;; A Wayland connection and the windows on it are used by one thread, the windows' thread, which
;;; waits in poll (src/platform/linux/host.lisp). Another thread (a REPL's, a test driver, an
;;; agent's) hands it work by putting a function on a queue here and writing to an eventfd that the
;;; poll waits on; the loop then runs what is on the queue. It is the API of the Windows queue
;;; (src/platform/windows/ui-queue.lisp), with QUEUE-FD and DRAIN-QUEUE for the loop to poll.

(defvar *lock* (sb-thread:make-mutex :name "windows' queue"))

(defvar *items* '()
  "The work waiting, newest first: conses of a function to call and a function to call instead if the
loop stops before it runs (or NIL).")

(defvar *fd* nil "The eventfd that says there is work, while the loop runs.")

(defvar *thread* nil "The windows' thread, while the loop runs.")

(defun ui-thread-p ()
  "True if the caller is the windows' thread."
  (eq sb-thread:*current-thread* *thread*))

(defun queue-running-p ()
  "True while the windows' thread takes work."
  (and *fd* t))

(defun queue-fd ()
  "The descriptor to poll: readable when there is work."
  *fd*)

(defun report (condition)
  (let ((*print-pretty* nil))
    (format *error-output* "~&Error in work run on the windows' thread: ~a~%" condition))
  (finish-output *error-output*))

(defun drain-queue ()
  "Run the work waiting, oldest first, on the windows' thread. Work put on the queue meanwhile wakes
the loop again."
  (posix:drain-fd *fd*)
  (let ((items (sb-thread:with-mutex (*lock*)
                 (prog1 (reverse *items*)
                   (setf *items* '())))))
    (dolist (item items)
      (handler-case (funcall (car item))
        (error (condition)
          (report condition))))))

(defun start-queue ()
  "Make the calling thread the windows' thread."
  (let ((fd (posix:make-eventfd)))
    (sb-thread:with-mutex (*lock*)
      (setf *items* '()
            *thread* sb-thread:*current-thread*
            *fd* fd))))

(defun stop-queue ()
  "The loop has stopped: the work still waiting is not done, and a thread waiting for some of it is
told so (CALL-ON-UI-THREAD signals an error)."
  (let ((items (sb-thread:with-mutex (*lock*)
                 (let ((fd *fd*))
                   (setf *fd* nil
                         *thread* nil)
                   (posix:close-fd fd))
                 (prog1 (reverse *items*)
                   (setf *items* '())))))
    (dolist (item items)
      (when (cdr item)
        (funcall (cdr item))))))

(defun enqueue (thunk &optional abandon)
  (sb-thread:with-mutex (*lock*)
    (unless *fd*
      (error "The windows' event loop is not running, so nothing can be done on its thread."))
    (push (cons thunk abandon) *items*)
    (posix:signal-eventfd *fd*)))

(defun run-on-ui-thread (thunk)
  "Call THUNK on the windows' thread, soon. Returns at once, unless the caller is that thread, in which
case THUNK has run when this returns."
  (if (ui-thread-p)
      (funcall thunk)
      (enqueue thunk))
  nil)

(defun run-on-ui-thread-later (thunk)
  "Call THUNK on the windows' thread after what it is doing now, even if the caller is that thread.
Returns at once."
  (enqueue thunk)
  nil)

(defun call-on-ui-thread (thunk)
  "Call THUNK on the windows' thread and return its values, waiting for it. An error THUNK signals is
signalled again here, and so is one if the loop stops before THUNK runs."
  (if (ui-thread-p)
      (funcall thunk)
      (let ((done (sb-thread:make-semaphore :name "windows' thread call"))
            (values '())
            (failure nil))
        (enqueue (lambda ()
                   (handler-case (setf values (multiple-value-list (funcall thunk)))
                     (error (condition) (setf failure condition)))
                   (sb-thread:signal-semaphore done))
                 (lambda ()
                   (setf failure (make-condition 'simple-error
                                                 :format-control "The windows' event loop stopped before the work was done."))
                   (sb-thread:signal-semaphore done)))
        (sb-thread:wait-on-semaphore done)
        (if failure
            (error failure)
            (values-list values)))))
