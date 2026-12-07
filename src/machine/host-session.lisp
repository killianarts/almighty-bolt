(defpackage #:almighty-bolt/machine/host-session
  (:use #:cl)
  (:local-nicknames (#:m #:almighty-bolt/machine)
                    (#:png #:almighty-bolt/machine/png)
                    (#:host #:almighty-bolt/host))
  (:export #:host-session
           #:open-session
           #:host-screenshot))

(in-package #:almighty-bolt/machine/host-session)

;;; The machine interface's view of a window: events go in on the windows' thread as the window's
;;; own do, and the wait for the app to answer is the host's, which is told by the frame that has
;;; nothing more to do and does not poll.

(defun host-screenshot (host)
  "What HOST last drew, as a PNG in a vector of bytes: the last frame drawn again by the platform,
into a target that nobody sees (FRAME-PIXELS)."
  (multiple-value-bind (width height pixels) (host:frame-pixels host)
    (png:png-octets width height pixels)))

(defun on-ui-thread (thunk)
  "Call THUNK on the windows' thread and return its values."
  (host:call-on-ui-thread host:*platform* thunk))

(defun host-session (host)
  "A session on the window of HOST (the machine interface's operations work on one)."
  (m:make-session :app (lambda () (host:host-app host))
                  :deliver (lambda (event)
                             (on-ui-thread (lambda () (host:host-deliver-event host event))))
                  :settle (lambda () (host:wait-for-idle host))
                  :on-main #'on-ui-thread
                  :screenshot (lambda () (host-screenshot host))))

(defun open-session (&optional window)
  "A session on WINDOW (one that OPEN-WINDOW returned), or on the window that OPEN-APP or RUN-APP has
open; an error if there is none. It is returned once the window has made its first frame, so that
what is seen and photographed through it is the window and not the nothing before it."
  (let ((host (or window (host:running-host))))
    (unless host
      (error 'm:cannot :message "There is no window open: call open-app or run-app first."))
    (host:wait-for-first-frame host)
    (host-session host)))
