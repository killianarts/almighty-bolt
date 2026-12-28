(defpackage #:almighty-bolt/app
  (:use #:cl)
  (:local-nicknames (#:kept #:almighty-bolt/kept)
                    (#:host #:almighty-bolt/host)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:style #:almighty-bolt/ui/style)
                    (#:views #:almighty-bolt/ui/views)
                    (#:immediate #:almighty-bolt/ui/immediate)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:inspection #:almighty-bolt/ui/inspection)
                    (#:inspector #:almighty-bolt/ui/inspector)
                    (#:m #:almighty-bolt/machine)
                    (#:host-session #:almighty-bolt/machine/host-session)
                    (#:sources #:almighty-bolt/sources))
  (:export #:make-app-instance
           #:run-app
           #:open-app
           #:close-app
           #:open-window
           #:close-window
           #:*development*
           #:state
           #:reset-state))

(in-package #:almighty-bolt/app)

;;; How an app is started. An app is a function of no arguments, its constructor, that makes the
;;; function that describes the screen (and holds the app's state in SESSION-LET). The constructor is
;;; given by name, so that compiling it again is what the window runs: when code is compiled the
;;; window calls the constructor again and swaps what it makes in, with the state that SESSION-LET
;;; keeps, the caret and selection of fields, the scroll of lists and the keyboard focus.

;;; A theme defined again (DEFINE-THEME, compiled in the editor) is drawn at once in the open windows:
;;; its new id is in the hashes of the boxes drawn in them, so a frame is all that is needed.
(setf theme:*theme-defined-hook* #'host:request-all-frames
      style:*style-defined-hook* #'host:request-all-frames
      views:*view-defined-hook* #'host:request-all-frames)

(defvar *development* nil
  "True while the app is being developed: opened by OPEN-APP, or by RUN-APP with :HOT or
:WATCH-SYSTEMS. Then the windows it opens are made again when code is compiled, as its own is, and
the tools for developing it can be opened. Never true in an app that is delivered (RUN-APP alone).")

(defun make-app-instance (constructor)
  "Call CONSTRUCTOR, a function or the name of one, and make what the host runs from the function
that describes the screen that it returns. It is an error if there is no theme for a window to be in
(THEME:NO-WINDOW-THEME). While the app is developed (*DEVELOPMENT*), its window can
open the inspector."
  (let ((instance (immediate:make-immediate-app (funcall constructor))))
    ;; With no design system loaded, say so here, and not in every frame of an empty window.
    (theme:window-theme :light)
    (setf (immediate:immediate-app-tools instance) *development*)
    instance))

(defun placement (top left bottom right beside side gap)
  "The placement (see PLACE-WINDOW in the platform's window) that the keyword arguments give."
  (append (and top (list :top top)) (and left (list :left left))
          (and bottom (list :bottom bottom)) (and right (list :right right))
          (and beside (list :beside beside :side side :gap gap))))

(defun run-app (constructor &key (title "almighty-bolt") (width 800) (height 600)
                              hot watch-systems driver top left bottom right)
  "Open a window of WIDTH by HEIGHT points that shows the app that CONSTRUCTOR makes. This must be
called on the main thread, which the window then has, and closing the window ends the process: it is
for a program that is only the window (sbcl --load app.lisp). For a REPL, which has to be free and
keeps running, see OPEN-APP.

With HOT, the app is made again, in the window, whenever code is compiled into the image. With
WATCH-SYSTEMS, a list of system names, the systems are also loaded again when one of their files is
saved, which is for editing in a program that does not compile into the running image.
DRIVER, if given, is called with the host on a new thread once the window is up (it is how the
smoke checks and the benchmarks use a window). TOP, LEFT, BOTTOM and RIGHT say where the window
opens, as for OPEN-APP."
  (setf *development* (and (or hot watch-systems) t))
  (let* ((state (kept:make-kept-state))
         (instance (kept:with-kept-state (state) (make-app-instance constructor)))
         (watcher (and watch-systems (sources:watch-sources watch-systems))))
    (unwind-protect
         (host:run-host instance :title title :width width :height height
                              :kept-state state :driver driver
                              :placement (placement top left bottom right nil nil nil)
                              :rebuild (and (or hot watch-systems)
                                            (lambda () (make-app-instance constructor))))
      (when watcher
        (sources:stop-watching-files watcher)))))

(defun open-app (constructor &key (title "almighty-bolt") (width 800) (height 600)
                               top left bottom right beside (side :right) (gap 12))
  "Open a window of WIDTH by HEIGHT points that shows the app that CONSTRUCTOR makes, and return at
once, with the REPL free. Whenever code is compiled into the image, from the editor or by loading
a file, the app is made again in the same window, with the state it keeps. Closing the window (its
button, Command-W or Command-Q) or CLOSE-APP leaves Lisp running, and OPEN-APP can be called again;
the app then starts from the beginning.

It is called from a thread other than the main one, as the forms of an editor's REPL are in Slynk or
SLIME, and needs the main thread to be waiting for something that can be interrupted, as it is when
an editor starts Lisp with a pipe for its input. In a Lisp whose REPL runs on the main thread it is an
error; RUN-APP does what is wanted there.

Where the window opens: TOP, LEFT, BOTTOM and RIGHT are points from that edge of the screen's usable
area (below the menu bar and beside the Dock), as CSS's absolute positioning has them: LEFT before
RIGHT and TOP before BOTTOM when both are given, and the middle along an axis that has neither.
BESIDE is a window (one that OPEN-APP or OPEN-WINDOW returned, or THIS-WINDOW in an app), next to which it opens on its SIDE
(:right, :left, :above or :below), GAP points away, with the edges lined up, or on the other side
if there is no room there. With none of them, the first window opens in the middle of the screen and
the others below and to the right of the last one opened. Wherever it goes, it is kept on the
screen."
  (let ((state (kept:make-kept-state)))
    (setf *development* t)
    (host:open-host (kept:with-kept-state (state) (make-app-instance constructor))
                  :title title :width width :height height
                  :kept-state state
                  :placement (placement top left bottom right beside side gap)
                  :rebuild (lambda () (make-app-instance constructor)))))

(defun close-app ()
  "Close the window that OPEN-APP opened. Returns its host, or NIL if there was none. The other
windows stay open."
  (host:close-host))

(defun open-window (constructor &key (title "almighty-bolt") (width 800) (height 600)
                                  top left bottom right beside (side :right) (gap 12))
  "Open another window, WIDTH by HEIGHT points, that shows the app that CONSTRUCTOR makes, and return
it (for CLOSE-WINDOW). It is called from an app, in its function (say, when a button is pressed),
and the window opens after the frame; or from the REPL while a window is open, or before, when it
opens the first window as OPEN-APP does but is not the app's window.

The window's app is an app of its own, with its own SESSION-LET. What two windows share is the
ordinary Lisp they share: a closure that CONSTRUCTOR makes over the first app's variables, or a
special variable. A frame in which one window took input (a press, a key, the wheel) draws the
other windows again, so that each shows what the other changed. While the app is being developed
(*DEVELOPMENT*), compiling code makes the window's app again, as it does the app's own; the window
stays open when the app's window closes, and closing the last window stops the windows' loop.

Where it opens is as for OPEN-APP: BESIDE the window that OPEN-APP returned, say, or the window of
the app that opens it (THIS-WINDOW), or at a corner of the screen with TOP and RIGHT."
  (let ((state (kept:make-kept-state)))
    (host:open-host (kept:with-kept-state (state) (make-app-instance constructor))
                  :title title :width width :height height
                  :kept-state state
                  :main nil
                  :placement (placement top left bottom right beside side gap)
                  :rebuild (and *development* (lambda () (make-app-instance constructor))))))

(defun close-window (window)
  "Close WINDOW, which OPEN-WINDOW returned (or THIS-WINDOW, for an app's own), as its close button
would. Returns at once, and the window is closed by the next frame; closing one that is closed does
nothing."
  (when (host:host-open-p window)
    (host:close-host-window window))
  nil)

(defun resolve-window (window)
  (or window (host:running-host)))

(defun state (name &key window (occurrence 1))
  "The value of the kept variable NAME (a symbol: the one SESSION-LET was given, in the package it was
read in) of WINDOW (the open app window by default), for looking at it from the REPL. Returns the
value and true if found, or NIL and NIL."
  (let ((host (resolve-window window)))
    (if host
        (kept:kept-value (host:host-kept-state host) name occurrence)
        (values nil nil))))

(defun (setf state) (value name &key window (occurrence 1))
  "Set the kept variable NAME of WINDOW (the open app window by default) to VALUE from the REPL,
and ask the window for a frame so it shows the change."
  (let ((host (or (resolve-window window)
                  (error "No window is open to set ~s in." name))))
    (prog1 (kept:set-kept-value (host:host-kept-state host) name value occurrence)
      (host:request-host-frame host))))

(defun reset-state (&key window)
  "Forget all kept SESSION-LET values of WINDOW (the open app window by default) and, if the window
was opened with hot reload, rebuild its app from its initial values."
  (let ((host (resolve-window window)))
    (when host
      (kept:reset-kept-state (host:host-kept-state host))
      (let ((rebuild (host:host-rebuild host)))
        (if rebuild
            (host:reload-host host rebuild)
            (host:request-host-frame host))))
    nil))

;;; --- the inspector ---
;;;
;;; Command-Option-I in the window of an app that is developed opens the inspector (inspector.lisp)
;;; in a window of its own, which belongs to the app's window and closes with it; the keys again, in
;;; the app's window, close it. What it asks to be done to the app is done on a thread of its own,
;;; through a session on the app's window, as an agent's would be. When it closes, what it asked of
;;; the app's window (a pick, an outline) goes with it.

(defvar *inspectors* '()
  "The inspectors' hosts that are open, each with the host of the window it looks at: (app . inspector).")

(defun act-on (host)
  "What the inspector of HOST's window does with an action it asks for: do it after the frame, on a
thread of its own, through a session on the window, and report what went wrong on the windows'
thread."
  (lambda (action report)
    (sb-thread:make-thread
     (lambda ()
       (let ((message (handler-case (m:perform-actions (host-session:host-session host) (list action))
                        (error (condition) (princ-to-string condition)))))
         (when message
           (host:run-on-ui-thread host:*platform* (lambda () (funcall report message))))))
     :name "inspector action")))

(defun toggle-inspector (instance)
  "Open the inspector of the window whose app is INSTANCE, or close it if it is open. Called on the
main thread, in that window's frame."
  (setf *inspectors* (remove-if-not (lambda (pair) (host:host-open-p (cdr pair))) *inspectors*))
  (let ((host (find instance (host:open-hosts) :key #'host:host-app)))
    (when host
      (let ((open (cdr (assoc host *inspectors*))))
        (if open
            (host:close-host-window open)
            (let* ((closed nil)
                   (inspector
                    (host:open-host (immediate:make-immediate-app
                                        ;; A frame of the inspector's window may come after it has
                                        ;; closed; it must not put its pick in the app's ui again.
                                        (inspector:make-inspector (lambda () (and (not closed) (host:host-open-p host)
                                                                                  (host:host-app host)))
                                                                  (act-on host)))
                                  :title "Inspector" :width 360 :height 600 :main nil :owner host
                                  :placement (list :beside host :side :right))))
              (setf (host:host-on-close inspector)
                    (lambda ()
                      (setf closed t)
                      (when (host:host-open-p host)
                        (setf (ui:ui-inspection (immediate:immediate-app-ui (host:host-app host))) nil)
                        (host:request-host-frame host))))
              (push (cons host inspector) *inspectors*)))))))

(setf inspection:*inspector-opener* #'toggle-inspector)
