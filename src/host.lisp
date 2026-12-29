(defpackage #:almighty-bolt/host
  (:use #:cl)
  (:local-nicknames (#:clock #:almighty-bolt/clock)
                    (#:compat #:almighty-bolt/compat)
                    (#:event #:almighty-bolt/event)
                    (#:ring #:almighty-bolt/ring)
                    (#:kept #:almighty-bolt/kept)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:settle #:almighty-bolt/settle)
                    (#:redefinition #:almighty-bolt/redefinition))
  (:export #:host
           #:host-app
           #:host-kept-state
           #:host-rebuild
           #:host-context
           #:host-display-list
           #:host-renderer
           #:host-ring
           #:host-wake
           #:host-owner
           #:host-on-close
           #:request-host-frame
           #:host-deliver-event
           #:click-at
           #:secondary-click-at
           #:type-at
           #:run-frame
           #:host-idle-p
           #:wait-for-idle
           #:wait-for-first-frame
           #:swap-app
           #:reload-host
           #:open-hosts
           #:host-open-p
           #:request-all-frames
           #:request-other-frames
           #:may-stop-p
           #:event-loop-state
           #:running-host
           #:window-closing
           #:run-host
           #:open-host
           #:close-host
           #:attach-mobile-host
           #:step-mobile-frame
           #:mobile-lifecycle-event
           ;; What a platform supplies (see below).
           #:*platform*
           #:ui-thread-p
           #:run-on-ui-thread
           #:run-on-ui-thread-later
           #:call-on-ui-thread
           #:run-event-loop
           #:start-event-loop
           #:make-host-window
           #:show-host-window
           #:close-host-window
           #:close-host-window-at-once
           #:forget-host-window
           #:request-draw
           #:acquire-target
           #:render-frame
           #:wait-for-render
           #:last-render-ns
           #:end-text-composition
           #:frame-pixels
           #:host-keyboard-state
           #:platform-load-image
           #:platform-load-font-file
           #:no-platform
           #:load-image
           #:load-font-file))

(in-package #:almighty-bolt/host)

;;; The host owns a window's app, context, display list and renderer, delivers events to the app,
;;; and builds and draws a frame whenever the window draws. It keeps the windows that are open and
;;; the state of the event loop they share, and makes the app again when code is compiled
;;; (RELOAD-HOST), putting the old one back if the new one fails.
;;;
;;; None of that is any one platform's. What is (the window, the view and its drawing, the event
;;; loop and its thread, the text engine and renderer in the context) a platform supplies through
;;; the generic functions below: those that act on a host are specialized on the platform's own
;;; host, a structure that includes HOST, and those that act before there is a host, on the object
;;; in *PLATFORM*, which the platform's host file sets when it is loaded.

;;; --- what a platform supplies ---

(defvar *platform* nil
  "The platform the windows are made on: the object the platform's host file puts here when it is
loaded, which the generic functions that need no host are specialized on. NIL where no platform is
loaded.")

(defgeneric ui-thread-p (platform)
  (:documentation "True if the caller is the thread the windows and their event loop belong to."))

(defgeneric run-on-ui-thread (platform thunk)
  (:documentation "Call THUNK on the windows' thread, soon. Returns at once, unless the caller is
that thread, in which case THUNK has run when this returns."))

(defgeneric run-on-ui-thread-later (platform thunk)
  (:documentation "Call THUNK on the windows' thread after what it is doing now, even if the caller
is that thread: for work that must not run inside a frame. Returns at once."))

(defgeneric call-on-ui-thread (platform thunk)
  (:documentation "Call THUNK on the windows' thread and return its values, waiting for it. Must not
be called from a thread that the windows' thread is itself waiting for."))

(defgeneric run-event-loop (platform setup &key ends-process)
  (:documentation "Run the windows' event loop on the calling thread, which must be the one the
platform runs it on, and return when it stops. SETUP is called once, on that thread, inside the
loop, to make the first window. With ENDS-PROCESS, closing the last window ends the process; without
it the loop stops and this returns, and it can be called again."))

(defgeneric start-event-loop (platform body)
  (:documentation "Have the windows' thread call BODY, a function of no arguments that runs the
event loop (RUN-EVENT-LOOP) and returns when it stops, and return at once. Called from a thread
that is not the windows' (a REPL's); signals an error if the event loop cannot be started from the
calling thread."))

(defgeneric make-host-window (platform instance &key title width height capacity kept-state)
  (:documentation "Make a window, not shown yet, WIDTH by HEIGHT points and called TITLE, with a host
for INSTANCE whose display list holds at most CAPACITY commands and which keeps KEPT-STATE, and
return the host. Called on the windows' thread. The window's events go to HOST-DELIVER-EVENT, its
drawing to RUN-FRAME, and when it closes it calls WINDOW-CLOSING."))

(defgeneric show-host-window (host placement)
  (:documentation "Show HOST's window where PLACEMENT says (a plist: :TOP, :LEFT, :BOTTOM and :RIGHT,
points from the edges of the screen; :BESIDE, a host, with :SIDE and :GAP; or :CASCADE, a host whose
window it opens below and to the right of), and ask it for a frame. Called on the windows' thread."))

(defgeneric close-host-window (host)
  (:documentation "Close HOST's window as the person would, with its close button. Safe from any
thread; the window has closed by a later turn of the event loop."))

(defgeneric close-host-window-at-once (host)
  (:documentation "Close HOST's window now. Called on the windows' thread, while the window HOST's
belongs to is closing."))

(defgeneric forget-host-window (host)
  (:documentation "Let go of what HOST's window held for others (a screen reader's view of it), now
that it has closed.")
  (:method ((host t))
    nil))

(defgeneric request-draw (host)
  (:documentation "Ask HOST's window for a frame, from a thread other than the windows'. Returns true
if it has been asked, and NIL if the host has no window to ask (a host made without one).")
  (:method ((host t))
    nil))

(defgeneric acquire-target (host)
  (:documentation "What the frame is drawn into, as two values (on macOS, the render pass and the
drawable), or zero for both if there is nothing to draw into just now."))

(defgeneric render-frame (host target drawable width height scale)
  (:documentation "Draw the host's display list into what ACQUIRE-TARGET returned, WIDTH by HEIGHT
points at SCALE pixels a point."))

(defgeneric wait-for-render (host)
  (:documentation "Wait until the renderer has finished drawing the frame before, whose glyphs and
buffers the next frame reuses."))

(defgeneric last-render-ns (host)
  (:documentation "How long the renderer took to draw the frame before, in nanoseconds, or 0 if it
does not say."))

(defgeneric end-text-composition (host)
  (:documentation "End the text that an input method was composing in HOST's window, if any: nothing
in the frame takes text now, or something else does than did.")
  (:method ((host t))
    nil))

(defgeneric host-keyboard-state (host)
  (:documentation "Where a key would go, as three values that are true or false: whether HOST's view
has the keyboard in its window, whether the window is the active one of its application, and whether
the application is the one in front. A person can type into the app only when all three are true.
Safe from any thread."))

(defgeneric frame-pixels (host)
  (:documentation "What HOST last drew, drawn again into a target that nobody sees, as three values:
its width and height in pixels, and a vector of four bytes a pixel (blue, green, red, alpha), row by
row from the top. Safe from any thread."))

(defgeneric platform-load-image (platform path scale)
  (:documentation "The image in the file at PATH, as MAKE-IMAGE makes one, with SCALE pixels a point
if SCALE is given; an error if there is no such file (see LOAD-IMAGE)."))

(defgeneric platform-load-font-file (platform path)
  (:documentation "Make the fonts in the file at PATH ones the process can ask for by name, and
return the names of their families; an error if there is no such file (see LOAD-FONT-FILE)."))

;;; --- where there is no platform ---

(define-condition no-platform (error)
  ((operation :initarg :operation :reader no-platform-operation))
  (:report (lambda (condition stream)
             (format stream "~(~a~) needs a platform, and almighty-bolt has none for ~a yet: its ~
                             windows are for macOS, Windows and Linux (Wayland)."
                     (no-platform-operation condition) (software-type)))))

(defun platform (operation)
  "The platform, or an error saying that there is none for OPERATION, a name."
  (or *platform* (error 'no-platform :operation operation)))

;;; --- images and fonts from files ---

(defun load-image (path &key scale)
  "The image in the file at PATH, as MAKE-IMAGE makes one. SCALE is how many pixels it has to a
point; by default 2 if the file's name ends in @2x, 3 if in @3x, and otherwise 1. Read an image
once, not each frame: each one read is a new image to copy to the GPU."
  (platform-load-image (platform 'load-image) path scale))

(defun load-font-file (path)
  "Make the fonts in the file at PATH (a .ttf, .otf or .ttc) ones that this process can ask for by
name, as if they were installed, until it ends; nothing is installed for the person. Returns the
names of their families, as a font is asked for by. A file loaded already is loaded again without
complaint. Load a font before the window first asks for it: a window keeps the fonts it was given,
and one it asked for by a name it did not have then is the system font."
  (platform-load-font-file (platform 'load-font-file) path))

;;; --- the host ---

(defstruct (host (:constructor nil))
  ;; The app the host builds. A replay that draws sets it for each run, so that one host's
  ;; renderer and glyph atlas stay warm from run to run.
  (app nil)
  ;; The app that SWAP-APP replaced, until the one that replaced it has made a frame
  ;; without an error. If that frame fails, this is the one that is put back.
  (previous nil)
  ;; What the app keeps between the times it is made (SESSION-LET), which is bound while the app is
  ;; made again and so outlives the app.
  (kept-state (kept:make-kept-state) :read-only t)
  (context nil :read-only t)
  (display-list nil :read-only t)
  ;; The platform's renderer, which only the platform's methods look into.
  (renderer nil :read-only t)
  (ring nil :read-only t)
  ;; Guards DRAWING-P and the context's frame-requested flag, so that a request
  ;; made from another thread while a frame ends is never lost.
  (lock (compat:make-lock "host") :read-only t)
  (drawing-p nil :type boolean)
  ;; The watcher of definitions that makes the app again, if the window was opened to do that.
  (watcher nil)
  ;; Function of no arguments that makes the app again (for hot reload and RESET-STATE), or NIL.
  (rebuild nil)
  ;; Asks the window for one more frame. It runs on the windows' thread and does not allocate, which
  ;; REQUEST-DRAW may (it hands work to that thread). NIL for a host with no window, which leaves
  ;; requests as a flag for whoever drives it.
  (wake nil :type (or null function))
  ;; True from the moment a draw is asked for until the frame that answers it starts, so that "no
  ;; frame is being made and none is wanted" (HOST-IDLE-P) has no gap in it.
  (draw-pending nil :type boolean)
  ;; When to ask for a frame though nothing has happened (see SET-ALARM), or NIL; the thread that
  ;; waits for it, or NIL; and the queue it waits on.
  (alarm-at nil :type (or null clock:nanoseconds))
  (alarm-thread nil)
  (alarm-queue (compat:make-waitqueue "host alarm"))
  ;; Callers of WAIT-FOR-IDLE, and the queue they wait on. A frame that ends with nothing more
  ;; wanted wakes them if there are any; with none it reads one number.
  (waiters 0 :type fixnum)
  (idle-queue (compat:make-waitqueue "host idle"))
  ;; True once a frame has been made: until then the window has no size, and a host that has
  ;; done nothing yet is idle without having shown anything.
  (drawn nil :type boolean)
  ;; The host whose window this one's belongs to (a tool's window belongs to the app's it looks at),
  ;; which it closes with; or NIL.
  (owner nil)
  ;; Called with no arguments, on the windows' thread, when the window closes, or NIL.
  (on-close nil)
  ;; Called with each state a phone's system moves the app to (ATTACH-MOBILE-HOST), or NIL.
  (on-lifecycle nil))

(defmethod print-object ((host host) stream)
  ;; What a REPL shows after (OPEN-APP ...), which returns the host: not its parts.
  (print-unreadable-object (host stream :type t :identity t)))

(defun request-host-frame (host)
  "What REQUEST-FRAME does for HOST. While a frame is being made, a request only
sets a flag, and the host asks for the next frame once this one is presented. At
any other time it asks at once: directly on the windows' thread, and through REQUEST-DRAW from
another thread. A host with no wake function, as in tests, leaves the flag set."
  (compat:with-lock ((host-lock host))
    (let ((wake (host-wake host)))
      (cond ((or (host-drawing-p host) (null wake))
             (setf (app-instance:context-frame-requested (host-context host)) t))
            ((ui-thread-p *platform*) (setf (host-draw-pending host) t) (funcall wake))
            ((request-draw host) (setf (host-draw-pending host) t))
            (t (setf (app-instance:context-frame-requested (host-context host)) t))))))

(defun host-deliver-event (host event)
  "Offer EVENT to the host's app, requesting a frame if it wants one. Called on
the windows' thread, once for each event, in order."
  (when host
    (app-instance:deliver-event (host-app host) (host-context host) event)))

(defun pointer-click-at (host x y button buttons)
  "Move the pointer to X, Y, press BUTTON (mask BUTTONS) and release it."
  (flet ((pointer (kind btn mask count)
           (host-deliver-event host (event:make-pointer-event :timestamp (clock:now-ns) :kind kind
                                                              :x (float x 1d0) :y (float y 1d0)
                                                              :button btn :buttons mask
                                                              :click-count count))))
    (pointer :move nil 0 0)
    (pointer :down button buttons 1)
    (pointer :up button 0 1)))

(defun click-at (host x y)
  "Press and release the primary button at X, Y (points from the top left of the window), the
pointer having moved there first: the events that a person's hand makes. Called on the windows'
thread; the window answers on the frames that follow."
  (pointer-click-at host x y 0 1))

(defun type-at (host x y text)
  "Put TEXT in place of what the field at X, Y holds, as a hand does: a click there, the shortcut that
selects all, then TEXT typed (or Backspace, for no text). Called on the windows' thread."
  (flet ((key (logical modifiers)
           (dolist (kind '(:down :up))
             (host-deliver-event host (event:make-key-event :timestamp (clock:now-ns) :kind kind
                                                            :physical-key 0 :logical-key logical
                                                            :modifiers modifiers)))))
    (click-at host x y)
    (key #\a event:+modifier-shortcut+)
    (if (plusp (length text))
        (host-deliver-event host (event:make-text-input-event :timestamp (clock:now-ns) :text text))
        (key #\Backspace 0))))

(defun secondary-click-at (host x y)
  "Press and release the secondary button at X, Y, as CLICK-AT does the primary: what opens a context
menu there."
  (pointer-click-at host x y 1 2))

;;; --- a frame later ---
;;;
;;; What changes by itself now and then (a caret that blinks) asks its context for a frame at a time
;;; (REQUEST-FRAME-AT), and between two of them the window makes none and is idle. A thread of the
;;; host's waits for that time. It is made when a time is first given and goes when none has been for a
;;; second, so a window with nothing that blinks has no thread.

(defun wait-for-alarms (host)
  "What the alarm thread of HOST does: ask for a frame each time the time in ALARM-AT comes."
  (loop
    (let ((due nil))
      (compat:with-lock ((host-lock host))
        (let* ((at (host-alarm-at host))
               (left (if at (/ (- at (clock:now-ns)) 1d9) 1d0)))
          (cond ((<= left 0)
                 (setf (host-alarm-at host) nil
                       due t))
                (t
                 (let ((woken (compat:condition-wait (host-alarm-queue host) (host-lock host)
                                                     :timeout left)))
                   (unless (or woken at (host-alarm-at host))
                     (setf (host-alarm-thread host) nil)
                     (return)))))))
      (when due
        (request-host-frame host)))))

(defun set-alarm (host at)
  "Ask for a frame of HOST at the time AT, in place of the time given before; with NIL, at none."
  (compat:with-lock ((host-lock host))
    (let ((before (host-alarm-at host)))
      (setf (host-alarm-at host) at)
      (cond ((null at))
            ((null (host-alarm-thread host))
             (setf (host-alarm-thread host)
                   (compat:make-thread #'wait-for-alarms :name "host alarm" :arguments (list host))))
            ;; One that waits for an earlier time looks again then.
            ((or (null before) (< at before))
             (compat:condition-notify (host-alarm-queue host)))))))

(defun start-drawing (host)
  (compat:with-lock ((host-lock host))
    (setf (host-drawing-p host) t
          (host-draw-pending host) nil)))

(defun stop-drawing (host)
  "End a frame. Returns true if a frame was requested while it was made and there is
a way to ask for another."
  (compat:with-lock ((host-lock host))
    (setf (host-drawing-p host) nil
          (host-drawn host) t)
    (let ((again (and (host-wake host)
                      (app-instance:take-frame-request (host-context host)))))
      (when again
        ;; The caller wakes the view next, outside the lock.
        (setf (host-draw-pending host) t))
      ;; Every waiter is woken at the end of a frame, and looks again at what it waits for: idle, or
      ;; (WAIT-FOR-FIRST-FRAME) a frame at all, which an animation that never rests also makes.
      (when (plusp (host-waiters host))
        (compat:condition-broadcast (host-idle-queue host)))
      again)))

(defun idle-p (host)
  (and (not (host-drawing-p host))
       (not (host-draw-pending host))
       (not (app-instance:context-frame-requested (host-context host)))))

(defun host-idle-p (host)
  "True if no frame is being made and none is wanted: what the app was asked is answered on the
screen."
  (compat:with-lock ((host-lock host))
    (idle-p host)))

(defun wait-until (host test timeout)
  "Wait until TEST, called with HOST's lock held, is true, at most TIMEOUT seconds; the end of each
frame wakes the waiter to look again. Returns what TEST last returned."
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (compat:with-lock ((host-lock host))
      (incf (host-waiters host))
      (unwind-protect
           (loop
             (when (funcall test)
               (return t))
             (let ((left (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)))
               (when (<= left 0)
                 (return nil))
               (let ((woken (compat:condition-wait (host-idle-queue host) (host-lock host)
                                                   :timeout left)))
                 (unless woken
                   (return (funcall test))))))
        (decf (host-waiters host))))))

(defun wait-for-first-frame (host &key (timeout 5))
  "Wait until HOST has made a frame (and so the window has its size), at most TIMEOUT seconds.
Returns true if it has."
  (wait-until host (lambda () (host-drawn host)) timeout))

(defun wait-for-idle (host &key (timeout 5))
  "Wait until HOST-IDLE-P, at most TIMEOUT seconds. Returns true if it is idle. The frame that
ends wakes the waiter; nothing polls, and a window that nobody waits for pays a read of one number a
frame."
  (wait-until host (lambda () (idle-p host)) timeout))

(defun report-hot-reload (what condition)
  "Say on the error output that WHAT happened, and why. Printed without the pretty printer, which
breaks the lines of an error's text at a narrow margin."
  (let ((*print-pretty* nil))
    (format *error-output* "~&Hot reload: ~a: ~a~%" what condition))
  (finish-output *error-output*))

(defun retire (instance)
  "RETIRE-APP, for an app that is no longer used. A failure to let go of it is reported and
does not stop what is going on."
  (handler-case (app-instance:retire-app instance)
    (error (condition)
      (report-hot-reload "an app that is no longer used could not be let go of" condition))))

(defun swap-app (host instance)
  "Make HOST run INSTANCE from the next frame, in place of the one it runs. The window, the
renderer and the glyph atlas stay, and the new app is given what the old one kept that is not
the app's own (INHERIT-STATE): the focus, the carets, the scrolls. If that signals an error, the
old one stays and the error is signalled again. If the new app's first frame signals an error,
the old one is put back and the error is reported (SETTLE-HOST), so that code that does not work
yet does not take the window with it. Call it on the thread that draws, the windows' thread, and ask
for a frame after (RELOAD-HOST does both)."
  (let ((old (or (host-previous host) (host-app host))))
    (handler-case (app-instance:inherit-state instance old)
      (error (condition)
        (retire instance)
        (error condition)))
    ;; An app that was swapped in and has not drawn yet is replaced by this one, and goes.
    (when (host-previous host)
      (retire (host-app host)))
    (setf (host-previous host) old
          (host-app host) instance))
  instance)

(defun settle-host (host context)
  "SETTLE-FRAME with HOST's app. An app that SWAP-APP has just put in has its first
frame made with the old one ready: if it signals an error, the old one is put back, the
error is reported, and the frame is made again with that one. Whichever of the two is not used
after that is retired."
  (let ((previous (host-previous host))
        (display-list (host-display-list host)))
    (cond ((null previous)
           ;; A frame of the app that fails shows the last one that did not, with the error over it:
           ;; the window answers still, and a press on what was there can put the app right.
           (let ((app-instance:*show-frame-errors* t))
             (settle:settle-frame (host-app host) context display-list)))
          (t
           (setf (host-previous host) nil)
           (let ((builds nil) (capped nil) (failure nil))
             (handler-case (multiple-value-setq (builds capped)
                             (settle:settle-frame (host-app host) context display-list))
               (error (condition)
                 (setf failure condition)))
             (cond ((null failure)
                    (retire previous)
                    (values builds capped))
                   (t
                    (report-hot-reload "the new app failed in its first frame, so the old one is back"
                                       failure)
                    (let ((failed (host-app host)))
                      (setf (host-app host) previous)
                      (retire failed))
                    (settle:settle-frame previous context display-list))))))))

(defun run-frame (host width height scale)
  "Make and draw one frame: the size and scale go into the context, the app
builds until the frame settles, the target is asked for, and the frame is
drawn. The time of each part goes into the ring: the
build, the wait for the display (the GPU finishing the frame before, and then
getting the target) and the drawing. A frame requested while this one was made
is asked for after it is presented, with the host's wake function, which does not
allocate. WIDTH and HEIGHT are in points. Does nothing past the build if there is
no target. On macOS it must run inside an autorelease pool. Returns how many times the app built
the frame: more than once if what it was given (a press, a key) changed what the app holds. Such a
frame asks the other windows for one (REQUEST-OTHER-FRAMES) before it ends, so that whoever sees
this window idle sees theirs wanted, not done."
  (declare (type single-float width height scale))
  (let ((context (host-context host))
        (ring (host-ring host))
        (again nil)
        (start (clock:real-time-source))
        (consed-before (the (unsigned-byte 64) (compat:bytes-consed)))
        (gc-before (compat:gc-run-time))
        (previous-gpu-ns 0)
        (made 0))
    (declare (type (unsigned-byte 64) start consed-before previous-gpu-ns)
             (type fixnum gc-before))
    (when (app-instance:context-phases-p context)
      (app-instance:reset-phases context))
    (start-drawing host)
    (unwind-protect
         (progn
           (setf (app-instance:context-width context) width
                 (app-instance:context-height context) height
                 (app-instance:context-scale context) scale)
           (incf (app-instance:context-frame-number context))
           (multiple-value-bind (builds capped)
               (settle-host host context)
             (setf made builds)
             ;; What it took in may have changed what the other windows show. They are asked now,
             ;; while this frame is not over: once it is, a waiter for this window (a click's) goes
             ;; on, and would find another idle with what it showed before.
             (when (> builds 1)
               (request-other-frames host))
             ;; Nothing takes text now, or something else does: a composition that was going on
             ;; is over.
             (when (or (not (app-instance:context-text-input-p context))
                       (app-instance:context-text-input-moved context))
               (end-text-composition host))
             (let ((built (clock:real-time-source)))
               (wait-for-render host)
               ;; The frame before has finished, and the renderer says how long it took.
               (when (app-instance:context-phases-p context)
                 (setf previous-gpu-ns (last-render-ns host)))
               (multiple-value-bind (target drawable) (acquire-target host)
                 (let ((acquired (clock:real-time-source)))
                   (unless (eql target 0)
                     (render-frame host target drawable width height scale))
                   (let ((done (clock:real-time-source)))
                     (ring:record-frame ring start done consed-before
                                        (the (unsigned-byte 64) (compat:bytes-consed))
                                        (- built start) (- acquired built) (- done acquired)
                                        builds capped)
                     (when (app-instance:context-phases-p context)
                       (let ((slots (app-instance:context-phase-ns context)))
                         (multiple-value-bind (events-ns events) (app-instance:take-events context)
                           (ring:record-frame-details
                            ring
                            :gc-ns (* (max 0 (- (compat:gc-run-time) gc-before))
                                      #.(floor 1000000000 internal-time-units-per-second))
                            :first-build-ns (aref slots app-instance:+phase-first-build+)
                            :update-ns (aref slots app-instance:+phase-update+)
                            :layout-ns (aref slots app-instance:+phase-layout+)
                            :paint-ns (aref slots app-instance:+phase-paint+)
                            :all-builds-ns (aref slots app-instance:+phase-all-builds+)
                            :gpu-ns previous-gpu-ns
                            :events-ns events-ns
                            :events events))))))))))
      (setf again (stop-drawing host)))
    (when (host-wake host)
      (let ((at (app-instance:context-frame-at context)))
        (when (or at (host-alarm-at host))
          (set-alarm host at))))
    (when again
      (funcall (the function (host-wake host))))
    made))

;;; --- the windows that are open ---
;;;
;;; An app can have more than one window, each with a host of its own: its own app, made by its own
;;; constructor, with its own SESSION-LET, view, renderer and glyph atlas. They share the windows'
;;; thread and its one event loop, which the first window starts and the last one, closing, stops.
;;;
;;; What one window's app holds may be what another shows (a preferences window and the window whose
;;; preferences they are), and an immediate-mode window draws only when it is asked. So a frame in
;;; which a window took input (a press, a key, the wheel: it built more than once) asks every other
;;; window for a frame (REQUEST-OTHER-FRAMES). That frame takes no input, builds once, and asks
;;; nothing of the others, so windows do not wake each other for ever.

(defvar *hosts-lock* (compat:make-lock "open windows")
  "Guards *HOSTS*, *LOOP* and *PENDING-OPENS*.")

(defvar *hosts* '()
  "The hosts whose windows are open, in the order they were opened.")

(defvar *loop* nil
  "The state of the windows' event loop: NIL before it starts and after it stops, :STARTING
while the windows' thread is being asked to run it, :RUNNING, and :STOPPING once the last window has
closed and it is about to return.")

(defvar *pending-opens* 0
  "How many windows other threads have asked the running loop to open, and it has not opened yet.
While there are any, the loop does not stop when the last window closes.")

(defun event-loop-state ()
  "The state of the windows' event loop: NIL if it is not running, or :STARTING, :RUNNING or
:STOPPING (see *LOOP*)."
  (compat:with-lock (*hosts-lock*)
    *loop*))

(defun open-hosts ()
  "The hosts whose windows are open, in the order they were opened."
  (compat:with-lock (*hosts-lock*)
    (copy-list *hosts*)))

(defun host-open-p (host)
  "True while HOST's window is open."
  (compat:with-lock (*hosts-lock*)
    (and (member host *hosts*) t)))

(defun request-all-frames ()
  "Ask every open window for a frame: what they all show has changed (a theme was defined again)."
  (dolist (host (open-hosts))
    (request-host-frame host)))

(defun request-other-frames (host)
  "Ask every open window but HOST's for a frame: HOST's frame took input, which may have changed what
they show (see above)."
  (dolist (other (open-hosts))
    (unless (eq other host)
      (request-host-frame other))))

(defun may-stop-p ()
  "Whether the loop may stop now that the last window has closed: not while a window is on its way.
If it may, it is marked as stopping, so that no other thread gives it work. The platform asks this
before it stops its event loop."
  (compat:with-lock (*hosts-lock*)
    (cond ((plusp *pending-opens*) nil)
          (t (setf *loop* :stopping)
             t))))

(defvar *running-host* nil
  "The host of the app's window that RUN-HOST or OPEN-HOST opened, while it is open.")

(defun running-host ()
  "The host of the app's window that RUN-HOST or OPEN-HOST opened (the first, not one that the
app or a tool opened beside it), or NIL. It is what a REPL has to ask for a frame with, or to make
the app again with (RELOAD-HOST), while the window is open."
  *running-host*)

(defun reload-host (host rebuild)
  "Call REBUILD, a function of no arguments that returns an app, and put what it returns in
place of the app HOST runs (SWAP-APP), and ask for a frame. It is done on the windows'
thread, so this is safe from any thread, and from any other thread it returns at once. If
REBUILD signals an error the error is reported and the old app stays."
  (run-on-ui-thread
   *platform*
   (lambda ()
     (handler-case
         (progn (swap-app host (kept:with-kept-state ((host-kept-state host))
                                 (funcall rebuild)))
                (request-host-frame host)
                (format t "~&Hot reload: made the app again.~%")
                (finish-output))
       (error (condition)
         (report-hot-reload "the app could not be made again, so the old one stays"
                            condition))))))

(defun forget-host (host)
  "What is left to do when HOST's window has closed: stop watching definitions, let the screen
reader go, and take it from the windows that are open."
  (let ((watcher (host-watcher host)))
    (when watcher
      (setf (host-watcher host) nil)
      (redefinition:stop-watching-redefinitions watcher)))
  (forget-host-window host)
  (compat:with-lock (*hosts-lock*)
    (setf *hosts* (remove host *hosts*))
    (when (eq *running-host* host)
      (setf *running-host* nil))))

(defun window-closing (host)
  "HOST's window is closing: the windows that belong to it close first, and then it is forgotten.
The platform's window calls it, on the windows' thread."
  (dolist (other (open-hosts))
    (when (eq (host-owner other) host)
      (close-host-window-at-once other)))
  (set-alarm host nil)
  (forget-host host)
  (let ((on-close (host-on-close host)))
    (when on-close
      (funcall on-close))))

(defun remove-key (plist key)
  (loop :for (k v) :on plist :by #'cddr
        :unless (eq k key) :append (list k v)))

(defun make-app-window (instance title width height capacity rebuild driver kept-state
                        &key owner main (show t) placement)
  "Make the window for INSTANCE and return its host, shown at once with SHOW, or else after what
the windows' thread is doing now (a frame, in which the window is asked for). Called inside the
event loop, on the windows' thread. OWNER is the host the window belongs to and closes with, and with
MAIN it is the app's window (RUNNING-HOST). PLACEMENT says where it opens (see SHOW-HOST-WINDOW);
with none, it opens below and to the right of the last window opened, or in the middle of the screen
if it is the first. The other arguments are RUN-HOST's."
  (let ((host (make-host-window *platform* instance :title title :width width :height height
                                                    :capacity capacity
                                                    :kept-state (or kept-state (kept:make-kept-state)))))
    (setf (host-owner host) owner)
    (let ((beside (getf placement :beside))
          (last (car (last (open-hosts)))))
      (setf placement
            (cond (beside (list* :beside beside (remove-key placement :beside)))
                  ((or placement (null last)) placement)
                  (t (list :cascade last)))))
    (compat:with-lock (*hosts-lock*)
      (setf *hosts* (append *hosts* (list host)))
      (when main
        (setf *running-host* host)))
    (flet ((show ()
             (when (host-open-p host)
               (show-host-window host placement))))
      ;; A window asked for in a frame is shown after it: it takes the keyboard from the window
      ;; whose frame it is, which must not be told of that while it is building.
      (if show (show) (run-on-ui-thread-later *platform* #'show)))
    (when rebuild
      (setf (host-rebuild host) rebuild)
      (setf (host-watcher host)
            (redefinition:watch-redefinitions (lambda () (reload-host host rebuild)))))
    (when driver
      (compat:make-thread
       (lambda ()
         (handler-case (funcall driver host)
           (error (condition)
             (format t "~&The driver failed: ~a~%" condition)
             (finish-output)
             (compat:exit-process 1))))
       :name "app driver"))
    host))

(defun loop-ended ()
  "The event loop has returned: forget every window that is left, and say the loop is not running."
  (dolist (host (open-hosts))
    (forget-host host))
  (compat:with-lock (*hosts-lock*)
    (setf *loop* nil
          *pending-opens* 0)))

(defun run-host (instance &key (title "almighty-bolt") (width 800) (height 600)
                            driver (capacity 65536) rebuild kept-state placement)
  "Open a window of WIDTH by HEIGHT points, run INSTANCE in it, and return only when
the application quits. This thread must be the one the platform runs its event loop on (on macOS,
the main thread), and it is the windows' until the last of them closes, which ends the process: it
is for a program that is only its windows (make 7guis). For a REPL, which must be free, see
OPEN-HOST. DRIVER, if given, is called on a new thread with the host once the window is up; a driver
that finishes should close the window.

REBUILD, if given, is a function of no arguments that returns an app. It is called again,
on the windows' thread, whenever functions are defined or redefined and the definitions have
stopped for a moment (WATCH-REDEFINITIONS), and what it returns takes the place of the
app that runs (RELOAD-HOST). So code that is compiled in a running
image, from an editor or from a file, changes the window with nothing else done. The new
app starts from nothing; if its first frame fails the old one is put back."
  (platform 'run-host)
  (compat:with-lock (*hosts-lock*)
    (when *loop*
      (error "The application is running already; open another window with OPEN-HOST."))
    (setf *loop* :starting))
  (unwind-protect
       (run-event-loop *platform*
                       (lambda ()
                         (compat:with-lock (*hosts-lock*)
                           (setf *loop* :running))
                         (make-app-window instance title width height capacity rebuild driver kept-state
                                          :main t :placement placement)))
    (loop-ended)))

(defun open-host (instance &key (title "almighty-bolt") (width 800) (height 600)
                             (capacity 65536) rebuild kept-state (timeout 10) owner (main t)
                             placement)
  "Open a window of WIDTH by HEIGHT points that runs INSTANCE, and return its host. With MAIN it is
the app's window (RUNNING-HOST), of which there is one at a time; without it, another window beside
it, which closes with OWNER if one is given. PLACEMENT says where it opens (see SHOW-HOST-WINDOW).

The first window starts the windows' event loop (START-EVENT-LOOP) and returns at once, with the
calling thread free: for a REPL, which goes on being one while the window is open. On macOS the loop
runs on the main thread, which has to be doing nothing that cannot be interrupted (a REPL in an
editor that starts Lisp itself leaves it waiting for input, as one does when it is the standard
input), so the first window is opened from another thread, as a REPL's forms are in Slynk or SLIME
with threads. A window opened while the loop runs (from the REPL, or from an app's frame, on the
windows' thread) joins it. Closing the last window, with its button, Command-W, Command-Q (which
closes them all) or CLOSE-HOST, stops the loop and leaves the Lisp running; OPEN-HOST can then be
called again.

REBUILD is as for RUN-HOST, which is what compiling a definition in the editor needs: with
it the window changes when code is compiled. What it prints, and what the window's callbacks
print when they fail, goes to the output of the thread that started the loop.

Signals an error if MAIN and the app's window is open, if the loop cannot be started from this
thread, if the window could not be made, or if the windows' thread had not made it in TIMEOUT
seconds."
  (platform 'open-host)
  (when (and main *running-host*)
    (error "A window is already open. Close it first with CLOSE-HOST."))
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second)))
        (state nil))
    ;; A loop that is starting or stopping is waited for: then it runs, or it has stopped.
    (loop
      (setf state (compat:with-lock (*hosts-lock*)
                    (case *loop*
                      (:running (incf *pending-opens*) :running)
                      ((nil) (setf *loop* :starting) :start)
                      (t :wait))))
      (unless (eq state :wait)
        (return))
      (when (> (get-internal-real-time) deadline)
        (error "The application's event loop did not start or stop in ~d seconds." timeout))
      (sleep 0.01))
    (if (eq state :running)
        (flet ((make (show)
                 (unwind-protect
                      (make-app-window instance title width height capacity rebuild nil
                                       kept-state :owner owner :main main :show show
                                       :placement placement)
                   (compat:with-lock (*hosts-lock*)
                     (decf *pending-opens*)))))
          (if (ui-thread-p *platform*)
              (make nil)
              (call-on-ui-thread *platform* (lambda () (make t)))))
        (start-loop instance title width height capacity rebuild kept-state timeout main
                    placement))))

(defun start-loop (instance title width height capacity rebuild kept-state timeout main placement)
  "Start the windows' event loop, with a window for INSTANCE, and return its host (see OPEN-HOST,
which has said that the loop is :STARTING)."
  (let ((out *standard-output*)
        (err *error-output*)
        (ready (compat:make-semaphore))
        (lock (compat:make-lock "open-host"))
        (host nil)
        (failure nil)
        (cancelled nil)
        (started nil))
    (unwind-protect
         (progn
           (start-event-loop
            *platform*
            (lambda ()
              (if (compat:with-lock (lock) cancelled)
                  (loop-ended)
                  (let ((*standard-output* out)
                        (*error-output* err))
                    (handler-case
                        (run-event-loop *platform*
                                        (lambda ()
                                          (compat:with-lock (*hosts-lock*)
                                            (setf *loop* :running))
                                          (setf host (make-app-window instance title width height
                                                                      capacity rebuild nil kept-state
                                                                      :main main
                                                                      :placement placement))
                                          (compat:signal-semaphore ready))
                                        :ends-process nil)
                      (error (condition)
                        (setf failure condition)))
                    (loop-ended)
                    (finish-output out)
                    (finish-output err)
                    ;; Setup failed before it said it was done.
                    (unless host
                      (compat:signal-semaphore ready))))))
           (setf started t))
      ;; The platform could not start the loop from this thread: it is not starting.
      (unless started
        (compat:with-lock (*hosts-lock*)
          (setf *loop* nil))))
    (unless (compat:wait-on-semaphore ready :timeout timeout)
      (compat:with-lock (lock)
        (setf cancelled t))
      (compat:with-lock (*hosts-lock*)
        (setf *loop* nil))
      (error "The windows' thread did not open the window in ~d seconds. Is it busy?" timeout))
    (when failure
      (error "The window could not be opened: ~a" failure))
    host))

(defun close-host (&key (host *running-host*) (timeout 5))
  "Close HOST's window (the app's window that OPEN-HOST opened, if not given), as its close button
would, and return the host once it has closed, or NIL if it was not open. Safe from any thread but
the windows' one."
  (when (and host (host-open-p host))
    (close-host-window host)
    (let ((end (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
      (loop :while (host-open-p host)
            :do (when (> (get-internal-real-time) end)
                  (error "The window did not close in ~d seconds." timeout))
                (sleep 0.01)))
    host))

;;; --- a host that a phone drives ---
;;;
;;; On a phone the system owns the event loop, the one window and the thread: a native shell makes the
;;; platform's host, attaches it, hands it events with HOST-DELIVER-EVENT and asks for frames with
;;; STEP-MOBILE-FRAME, at the display's rate for as long as that says more are wanted. The host's
;;; wake function, if it has one, is how a frame is asked for while none is being driven. All of it
;;; is called on the system's main thread.

(defun attach-mobile-host (host &key on-lifecycle)
  "Take HOST, the platform's, as the app's one window, and ask for its first frame. ON-LIFECYCLE is
called with each state the system moves the app to (:foreground, :background, :inactive,
:memory-warning or :terminate), at once, since no frame is made while the app is away: it is where an
app saves what it must. Returns HOST."
  (when on-lifecycle
    (setf (host-on-lifecycle host) on-lifecycle))
  (compat:with-lock (*hosts-lock*)
    (unless (member host *hosts*)
      (setf *hosts* (append *hosts* (list host))))
    (setf *running-host* host
          *loop* :running))
  (request-host-frame host)
  host)

(defun step-mobile-frame (host width height scale)
  "Make and draw a frame of HOST, whose window is WIDTH by HEIGHT points at SCALE pixels a point.
Returns true if another is wanted (something moves, or input is waiting), and how many times the app
built this one."
  ;; This frame answers what was asked for before it.
  (compat:with-lock ((host-lock host))
    (app-instance:take-frame-request (host-context host)))
  (let ((builds (run-frame host (float width 1f0) (float height 1f0) (float scale 1f0))))
    (values (not (host-idle-p host)) builds)))

(defun mobile-lifecycle-event (host state)
  "The system moved the app of HOST to STATE: :foreground, :background, :inactive, :memory-warning or
:terminate."
  (check-type state (member :foreground :background :inactive :memory-warning :terminate))
  (host-deliver-event host (event:make-lifecycle-event :timestamp (clock:now-ns) :state state))
  (case state
    ((:background :inactive)
     ;; No frame is coming, so none is waited for, to blink a caret or otherwise.
     (set-alarm host nil))
    (:memory-warning
     ;; What can be made again goes.
     (app-instance:forget-painting (host-app host))
     (clrhash (app-instance:context-face-cache (host-context host)))
     (setf (app-instance:context-last-face (host-context host)) nil)
     (compat:collect-garbage)))
  (let ((function (host-on-lifecycle host)))
    (when function
      (funcall function state)))
  (when (eq state :terminate)
    (window-closing host)
    (compat:with-lock (*hosts-lock*)
      (setf *loop* nil))))

