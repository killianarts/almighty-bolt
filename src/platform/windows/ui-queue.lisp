(defpackage #:almighty-bolt/platform/windows/ui-queue
  (:use #:cl)
  (:local-nicknames (#:win32 #:almighty-bolt/platform/windows/win32))
  (:export #:ui-thread-p
           #:queue-running-p
           #:start-queue
           #:stop-queue
           #:run-on-ui-thread
           #:run-on-ui-thread-later
           #:call-on-ui-thread))

(in-package #:almighty-bolt/platform/windows/ui-queue)

;;; A window belongs to the thread that made it, and only that thread gets its messages, so the
;;; windows and their message loop have one thread, the windows' thread. Another thread (the REPL's, a
;;; test driver, an agent's) hands it work by putting a function on a queue here and posting a message
;;; to a window that is never shown and only takes messages (a message-only window), which the loop
;;; answers by running what is on the queue. Messages posted are dispatched by every message loop the
;;; thread is in, the system's own too (while a window is moved or resized, or a dialog is open), so the
;;; work runs then as well.

(defconstant +wm-run+ (+ win32:+wm-app+ 1) "The message that says there is work on the queue.")

(defvar *lock* (sb-thread:make-mutex :name "windows' queue"))

(defvar *items* '()
  "The work waiting, newest first: conses of a function to call and a function to call instead if the
loop stops before it runs (or NIL).")

(defvar *hwnd* nil "The message-only window, while the loop runs.")

(defvar *thread* nil "The windows' thread, while the loop runs.")

(defun ui-thread-p ()
  "True if the caller is the windows' thread."
  (eq sb-thread:*current-thread* *thread*))

(defun queue-running-p ()
  "True while the windows' thread takes work."
  (and *hwnd* t))

(defun report (condition)
  (let ((*print-pretty* nil))
    (format *error-output* "~&Error in work run on the windows' thread: ~a~%" condition))
  (finish-output *error-output*))

(defun run-queued ()
  "Run the work waiting, oldest first. Work put on the queue meanwhile has a message of its own."
  (let ((items (sb-thread:with-mutex (*lock*)
                 (prog1 (reverse *items*)
                   (setf *items* '())))))
    (dolist (item items)
      (handler-case (funcall (car item))
        (error (condition)
          (report condition))))))

(cffi:defcallback queue-procedure :int64 ((hwnd :pointer) (message :uint32) (wparam :uint64) (lparam :int64))
  (cond ((= message +wm-run+)
         ;; An error must not unwind into user32's frames.
         (handler-case (run-queued)
           (error (condition) (report condition)))
         0)
        (t (win32:def-window-proc hwnd message wparam lparam))))

(defun start-queue ()
  "Make the calling thread the windows' thread, and its message loop the one that runs the work."
  (win32:register-class "AlmightyBoltQueue" (cffi:callback queue-procedure))
  (let ((hwnd (win32:create-window "AlmightyBoltQueue" "" :message-only t)))
    (sb-thread:with-mutex (*lock*)
      (setf *items* '()
            *thread* sb-thread:*current-thread*
            *hwnd* hwnd))))

(defun stop-queue ()
  "The loop has stopped: the work still waiting is not done, and a thread waiting for some of it is
told so (CALL-ON-UI-THREAD signals an error)."
  (let ((items (sb-thread:with-mutex (*lock*)
                 (let ((hwnd *hwnd*))
                   (setf *hwnd* nil
                         *thread* nil)
                   (when hwnd
                     (win32:destroy-window hwnd)))
                 (prog1 (reverse *items*)
                   (setf *items* '())))))
    (dolist (item items)
      (when (cdr item)
        (funcall (cdr item))))))

(defun enqueue (thunk &optional abandon)
  (sb-thread:with-mutex (*lock*)
    (unless *hwnd*
      (error "The windows' event loop is not running, so nothing can be done on its thread."))
    (push (cons thunk abandon) *items*)
    (unless (win32:post-message *hwnd* +wm-run+)
      (pop *items*)
      (error "The work could not be posted to the windows' thread: Windows error ~d."
             (win32:last-error)))))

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
