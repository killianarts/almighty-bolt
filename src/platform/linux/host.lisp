(defpackage #:almighty-bolt/platform/linux/host
  (:use #:cl)
  (:local-nicknames (#:dl #:almighty-bolt/display-list)
                    (#:ring #:almighty-bolt/ring)
                    (#:kept #:almighty-bolt/kept)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:host #:almighty-bolt/host)
                    (#:posix #:almighty-bolt/platform/linux/posix)
                    (#:ui-queue #:almighty-bolt/platform/linux/ui-queue)
                    (#:window #:almighty-bolt/platform/linux/window)
                    (#:clipboard #:almighty-bolt/platform/linux/clipboard)
                    (#:dbus #:almighty-bolt/platform/linux/dbus)
                    (#:portal #:almighty-bolt/platform/linux/portal)
                    (#:atspi #:almighty-bolt/platform/linux/atspi)
                    (#:screen-reader #:almighty-bolt/screen-reader)
                    (#:image-file #:almighty-bolt/platform/linux/image-file)
                    (#:device #:almighty-bolt/render/gl/device)
                    (#:renderer #:almighty-bolt/render/gl/renderer)
                    (#:image-atlas #:almighty-bolt/render/gl/image-atlas)
                    (#:atlas #:almighty-bolt/render/gl/glyph-atlas)
                    (#:host-context #:almighty-bolt/render/host-context)
                    (#:font #:almighty-bolt/text/pango/font))
  (:export #:linux-host
           #:linux-context
           #:make-linux-context
           #:make-host
           #:linux-host-window
           #:linux-host-offscreen
           #:*clear-color*))

(in-package #:almighty-bolt/platform/linux/host)

;;; The Linux host: what the host (src/host.lisp) needs of a platform, from Wayland and OpenGL. Its
;;; window is a Wayland window (window.lisp), used by one thread, the windows' thread (a thread of its
;;; own, made for it, when a REPL opens the window), which waits in poll for the compositor, for work
;;; other threads hand it (ui-queue.lisp) and for the rest. Frames are drawn by the OpenGL renderer
;;; into the window's EGL surface, and into a texture for a screenshot. A host with no window
;;; (MAKE-HOST) measures and draws as one with a window does, off screen, and needs no compositor.

(defvar *clear-color* '(0 0 0 1)
  "The colour a window is cleared to before its frame is drawn: red, green, blue and alpha, 0 to 1.")

;;; --- the context, with text from Pango and images from the renderer's atlas ---

(defstruct (linux-context (:include host-context:render-context)
                          (:constructor make-linux-context (&key width height scale requester renderer)))
  "A context whose text operations are answered by Pango, and whose images go into the OpenGL
renderer's image atlas. FONTS keeps the fonts made, by name and then by size."
  ;; True for the context of a host with a window, which uses the compositor's clipboard; any other
  ;; keeps what is copied to itself, as a test's context does.
  (windowed nil))

(defun system-clipboard (context)
  (and (linux-context-windowed context)
       (window:current-session)
       (window:session-clipboard (window:current-session))))

(defmethod app-instance:context-clipboard-text ((context linux-context))
  (let ((clipboard (system-clipboard context)))
    (if clipboard
        (clipboard:clipboard-text clipboard)
        (call-next-method))))

(defmethod app-instance:context-set-clipboard-text ((context linux-context) string)
  (let ((clipboard (system-clipboard context)))
    (if clipboard
        (clipboard:set-clipboard-text clipboard string (window:session-serial (window:current-session)))
        (call-next-method))))

(defmethod app-instance:context-forget-glyphs ((context linux-context))
  (let ((renderer (linux-context-renderer context)))
    (atlas:clear-glyph-atlas (renderer:renderer-atlas renderer))
    (image-atlas:clear-image-atlas (renderer:renderer-images renderer))))

(defmethod app-instance:context-push-image ((context linux-context) display-list image x y width height
                                            &key tint (opacity 1))
  ;; The image's top left is put on a whole pixel, so that one drawn at its own size is its pixels
  ;; one for one and not filtered soft.
  (let ((renderer (linux-context-renderer context))
        (scale (app-instance:context-scale context)))
    (dl:push-image display-list (/ (fround (* x scale)) scale) (/ (fround (* y scale)) scale)
                   width height (image-atlas:atlas-image-index (renderer:renderer-images renderer) image)
                   (or tint (dl:pack-color 255 255 255 (round (* 255 (max 0 (min 1 opacity))))))
                   (and tint t))))

;;; --- the host ---

(defstruct (linux-host (:include host:host)
                       (:constructor %make-linux-host)
                       (:conc-name linux-host-))
  (window nil)
  ;; The window's EGL surface.
  (surface nil)
  ;; An off-screen target (the device's MAKE-OFFSCREEN-TARGET) to draw into in place of a window, for
  ;; a host with no window that is timed (bench/results.lisp) or tested.
  (offscreen nil)
  ;; What a screen reader reads of the window (src/platform/linux/atspi.lisp).
  (bridge nil))

(defun make-host (instance device &key (capacity 65536) (ring-capacity 4096) (scale 2) (atlas-size 1024)
                                    (image-atlas-size 2048) phases (kept-state (kept:make-kept-state)))
  "A host for INSTANCE drawing with the OpenGL DEVICE, with no window (see the macOS MAKE-HOST, whose
arguments these are: SCALE is the pixels a point the glyph atlas is rasterized at, which is the scale
text must be drawn at)."
  (let* ((renderer (renderer:make-renderer device :capacity capacity :scale scale :atlas-size atlas-size
                                                  :image-atlas-size image-atlas-size))
         (context (let ((context (make-linux-context :width 0f0 :height 0f0 :scale 1f0 :renderer renderer)))
                    (setf (app-instance:context-phases-p context) (and phases t))
                    context))
         (host (%make-linux-host :app instance
                                 :kept-state kept-state
                                 :context context
                                 :renderer renderer
                                 :display-list (dl:make-display-list :capacity capacity)
                                 :ring (ring:make-frame-ring :capacity ring-capacity))))
    (setf (app-instance:context-requester context)
          (lambda (context)
            (declare (ignore context))
            (host:request-host-frame host))
          (app-instance:context-window context) host)
    host))

(defun host-device (host)
  (renderer:renderer-device (host:host-renderer host)))

;;; --- the desktop's file dialogs ---

(defvar *portal* nil "The desktop's portal, while the windows' loop runs; NIL where there is none.")

(defun choose-file (window kind types name callback)
  "Show the portal's dialog over WINDOW, and give CALLBACK the path chosen, or NIL, when it closes."
  (let (exported)
    (setf exported
          (window:export-window
           window
           (lambda (parent)
             (cond (*portal*
                    (portal:portal-choose-file *portal* parent kind types name
                                               (lambda (path)
                                                 (window:release-export exported)
                                                 (funcall callback path))))
                   (t (funcall callback nil))))))))

(defmethod app-instance:context-choose-file ((context linux-context) kind types name callback)
  ;; The portal's dialog, for a context with a window; after the frame.
  (if (linux-context-windowed context)
      (let ((host (app-instance:context-window context)))
        (ui-queue:run-on-ui-thread-later
         (lambda ()
           (let ((window (linux-host-window host)))
             (if (and *portal* window)
                 (choose-file window kind types name callback)
                 (funcall callback nil))))))
      (call-next-method)))

;;; --- drawing a frame ---

(defmethod host:acquire-target ((host linux-host))
  (let ((offscreen (linux-host-offscreen host))
        (surface (linux-host-surface host)))
    (cond (offscreen (values (device:offscreen-target-framebuffer offscreen) offscreen))
          (surface (values surface surface))
          (t (values 0 0)))))

(defmethod host:render-frame ((host linux-host) target drawable width height scale)
  ;; DRAWABLE is the window's surface, which is shown, or an off-screen target, which is not.
  (let ((renderer (host:host-renderer host))
        (display-list (host:host-display-list host)))
    (if (typep drawable 'device:window-surface)
        (let ((window (linux-host-window host)))
          (multiple-value-bind (pixel-width pixel-height) (window:window-pixel-size window)
            (device:with-window-surface (drawable)
              ;; Asked for before the swap, whose commit carries the request.
              (window:request-frame-callback window)
              (renderer:render-display-list renderer display-list 0 pixel-width pixel-height width height
                                            scale :clear-color *clear-color*)
              (device:swap-buffers drawable))))
        (renderer:render-display-list renderer display-list target
                                      (device:offscreen-target-width drawable)
                                      (device:offscreen-target-height drawable)
                                      width height scale :clear-color *clear-color*))))

(defmethod host:wait-for-render ((host linux-host))
  nil)

(defmethod host:last-render-ns ((host linux-host))
  0)

(defmethod host:request-draw ((host linux-host))
  (let ((window (linux-host-window host)))
    (when (and window (ui-queue:queue-running-p))
      (ui-queue:run-on-ui-thread-later (lambda () (window:request-redraw window)))
      t)))

(defmethod host:frame-pixels ((host linux-host))
  ;; The last frame drawn again into a texture nobody sees, on the windows' thread (the context is
  ;; that thread's while a window is drawn), or on this one if no loop is running.
  (flet ((draw ()
           (let* ((renderer (host:host-renderer host))
                  (device (host-device host))
                  (context (host:host-context host))
                  (scale (app-instance:context-scale context))
                  (width (max 1 (round (* (app-instance:context-width context) scale))))
                  (height (max 1 (round (* (app-instance:context-height context) scale))))
                  (target (device:make-offscreen-target device width height)))
             (unwind-protect
                  (progn (renderer:render-display-list renderer (host:host-display-list host)
                                                       (device:offscreen-target-framebuffer target) width height
                                                       (app-instance:context-width context)
                                                       (app-instance:context-height context) scale
                                                       :clear-color *clear-color*)
                         (values width height (device:read-pixels device target)))
               (device:release-offscreen-target target)))))
    (if (and (linux-host-window host) (ui-queue:queue-running-p))
        (ui-queue:call-on-ui-thread #'draw)
        (draw))))

(defmethod host:host-keyboard-state ((host linux-host))
  ;; A Wayland window is told only whether it has the keyboard, which stands for all three.
  (flet ((ask ()
           (let ((focused (and (linux-host-window host) (window:window-focused-p (linux-host-window host)) t)))
             (values focused focused focused))))
    (if (ui-queue:queue-running-p)
        (ui-queue:call-on-ui-thread #'ask)
        (ask))))

(defun report (what condition)
  (let ((*print-pretty* nil))
    (format *error-output* "~&Error ~a: ~a~%" what condition))
  (finish-output *error-output*))

(defvar *atspi* nil
  "The process on the accessibility bus, while the windows' loop runs; NIL where there is none.")

(defun draw-window (host)
  "The window is to be drawn: the glyph atlas takes the window's scale, and a frame is made."
  (handler-case
      (let* ((window (linux-host-window host))
             (device (host-device host))
             (scale (float (window:window-scale window) 1f0))
             (renderer (host:host-renderer host)))
        (unless (= scale (atlas:glyph-atlas-scale (renderer:renderer-atlas renderer)))
          ;; Text rasterized at the old scale would be drawn blurred: a new atlas, and nothing kept
          ;; that names the old one's glyphs.
          (renderer:set-renderer-scale renderer scale)
          (app-instance:forget-painting (host:host-app host)))
        (multiple-value-bind (width height) (window:window-size window)
          (host:run-frame host (float width 1f0) (float height 1f0) scale))
        ;; The pointer takes the shape the frame said, for what is under it, and the input method is
        ;; told whether the app takes text, and where the caret is.
        (window:set-window-cursor window (app-instance:context-cursor (host:host-context host)))
        (window:update-input-method window)
        ;; What a screen reader reads may have changed, and which window has the keyboard.
        (let ((bridge (linux-host-bridge host)))
          (when (and *atspi* bridge)
            (atspi:window-focus *atspi* bridge (window:window-focused-p window))
            (screen-reader:frame-presented bridge
                                           (app-instance:accessibility-stamp (host:host-app host)))))
        (device:report-debug-messages device))
    (error (condition)
      (report "drawing a window" condition))))

;;; --- the windows' loop ---

(defvar *device* nil "The device the windows are drawn with, while the loop runs.")

(defvar *quit* nil "True when the last window has closed and the loop is to stop.")

(defun window-device ()
  (or *device*
      (setf *device* (device:make-device :wayland (window:display-pointer)))))

(defun event-loop ()
  "Draw, dispatch and wait, until *QUIT*."
  (loop
    (when *quit*
      (return))
    (window:draw-windows)
    (window:dispatch)
    (when *quit*
      (return))
    (let* ((queue (ui-queue:queue-fd))
           (buses (loop :for bus :in (append (and *portal* (list (portal:portal-bus *portal*)))
                                             (and *atspi* (atspi:application-buses *atspi*)))
                        :for fd := (and (dbus:bus-connected-p bus) (dbus:bus-fd bus))
                        :when fd :collect (cons fd bus)))
           (requests (append (list (list queue posix:+pollin+))
                             (loop :for (fd) :in buses :collect (list fd posix:+pollin+))
                             (window:wait-list)))
           (ready (posix:poll-fds requests (window:draw-timeout))))
      (loop :for (fd) :in requests
            :for events :in ready
            :unless (zerop events)
              :do (cond ((eql fd queue) (ui-queue:drain-queue))
                        ((assoc fd buses) (dbus:dispatch (cdr (assoc fd buses))))
                        (t (window:handle-ready fd)))))))

(defun appearance-changed (appearance)
  "The desktop went dark or light: each window's theme follows."
  (dolist (host (host:open-hosts))
    (when (typep host 'linux-host)
      (setf (app-instance:context-appearance (host:host-context host)) appearance)
      (host:request-host-frame host))))

;;; --- a window ---

(defun window-closed (host)
  "HOST's window is being destroyed: the host forgets it, and the loop stops if it was the last."
  (unwind-protect (progn (when (and *atspi* (linux-host-bridge host))
                           (atspi:release-bridge *atspi* (linux-host-bridge host))
                           (setf (linux-host-bridge host) nil))
                         (host:window-closing host))
    (let ((surface (linux-host-surface host)))
      (setf (linux-host-surface host) nil
            (host:host-wake host) nil)
      (when surface
        (device:destroy-window-surface surface))
      (renderer:release-renderer (host:host-renderer host)))
    (when (and (null (host:open-hosts)) (host:may-stop-p))
      (setf *quit* t))))

(defmethod host:end-text-composition ((host linux-host))
  (let ((window (linux-host-window host)))
    (when window
      (window:end-composition window))))

(defmethod host:close-host-window ((host linux-host))
  (window:close-window (linux-host-window host)))

(defmethod host:close-host-window-at-once ((host linux-host))
  (window:destroy-window-now (linux-host-window host)))

(defmethod host:show-host-window ((host linux-host) placement)
  ;; A Wayland compositor places windows itself: where a window asks to open (:TOP, :LEFT, :BESIDE,
  ;; :CASCADE) cannot be asked of it.
  (declare (ignore placement))
  (let ((window (linux-host-window host))
        (owner (host:host-owner host)))
    (when (and owner (linux-host-window owner))
      (window:set-window-parent window (linux-host-window owner)))
    (window:show-window window)))

;;; --- the platform ---

(defstruct linux-platform
  "Linux's: the windows' thread is the one that runs the Wayland loop, and work is handed to it through
a queue it polls (see ui-queue).")

(defmethod host:ui-thread-p ((platform linux-platform))
  (ui-queue:ui-thread-p))

(defmethod host:run-on-ui-thread ((platform linux-platform) thunk)
  (ui-queue:run-on-ui-thread thunk))

(defmethod host:run-on-ui-thread-later ((platform linux-platform) thunk)
  (ui-queue:run-on-ui-thread-later thunk))

(defmethod host:call-on-ui-thread ((platform linux-platform) thunk)
  (ui-queue:call-on-ui-thread thunk))

(defmethod host:platform-load-image ((platform linux-platform) path scale)
  (image-file:load-image path :scale scale))

(defmethod host:platform-load-font-file ((platform linux-platform) path)
  (font:load-font-file path))

(defun stop-loop ()
  "Let go of the windows, the device and the connection, and stop taking work. The windows are
destroyed by the thread that made them, which is this one."
  (dolist (host (host:open-hosts))
    (when (and (typep host 'linux-host) (linux-host-window host))
      (window:destroy-window-now (linux-host-window host))))
  (when *device*
    (device:destroy-device *device*)
    (setf *device* nil))
  (window:close-session)
  (portal:close-portal *portal*)
  (setf *portal* nil)
  (atspi:close-application *atspi*)
  (setf *atspi* nil)
  (ui-queue:stop-queue))

(defmethod host:run-event-loop ((platform linux-platform) setup &key (ends-process t))
  (ui-queue:start-queue)
  (setf *quit* nil)
  (unwind-protect
       (posix:with-traps-masked
         (window:open-session)
         (setf *portal* (portal:open-portal #'appearance-changed)
               *atspi* (atspi:open-application))
         (funcall setup)
         (event-loop))
    ;; Not to be interrupted: a REPL that exits while the loop is still letting go of the windows
    ;; unwinds this thread in the middle of Mesa's and libwayland's code, and was seen to hang.
    (sb-sys:without-interrupts
      (stop-loop)))
  (when ends-process
    (sb-ext:exit :code 0)))

(defmethod host:start-event-loop ((platform linux-platform) body)
  ;; Any thread can run the loop, but libdecor's GTK plugin, whose title bars are GNOME's own, loads
  ;; only on the process's main thread. So a call from another thread (a REPL in an editor is on one)
  ;; gives the loop the main thread, as on macOS. A call from the main thread, which the loop would
  ;; take from the REPL there, gives the windows a thread of their own instead.
  (if (sb-thread:main-thread-p)
      (sb-thread:make-thread body :name "wayland")
      (sb-thread:interrupt-thread (sb-thread:main-thread)
                                  ;; An interruption runs with interrupts off, and EXIT could then
                                  ;; not unwind this thread.
                                  (lambda ()
                                    (sb-sys:with-interrupts
                                      (funcall body)))))
  nil)

(defun make-bridge (host window title)
  "The bridge that shows a screen reader what HOST's WINDOW, called TITLE, shows: the tree of the app
the host has when it is asked (the app may have been made again), and a press that is a click there,
posted so that the answer to the call goes first."
  (flet ((later (act)
           (lambda (&rest arguments)
             (ui-queue:run-on-ui-thread-later (lambda () (apply act host arguments))))))
    (atspi:make-bridge *atspi*
                       :title title
                       :size (lambda () (window:window-size window))
                       :tree (lambda () (app-instance:accessibility-tree (host:host-app host)))
                       :press (later #'host:click-at)
                       :secondary-press (later #'host:secondary-click-at)
                       :type-text (later #'host:type-at))))

(defmethod host:make-host-window ((platform linux-platform) instance &key title width height capacity
                                                                         kept-state)
  (let* ((host nil)
         (window (window:make-window
                  :title title :width width :height height
                  :event-handler (lambda (event)
                                   (when host (host:host-deliver-event host event)))
                  :on-draw (lambda () (when host (draw-window host)))
                  :on-close (lambda () (when host (window-closed host)))
                  :text-input (lambda ()
                                (when host
                                  (let* ((context (host:host-context host))
                                         (rect (app-instance:context-text-input-rect context)))
                                    (values (app-instance:context-text-input-p context)
                                            (aref rect 0) (aref rect 1) (aref rect 2) (aref rect 3))))))))
    (let ((device (window-device)))
      (setf host (make-host instance device :capacity capacity :kept-state kept-state
                                            :scale (window:window-scale window))
            (linux-host-window host) window
            (linux-host-surface host) (device:make-window-surface device (window:window-egl-window window))
            (linux-context-windowed (host:host-context host)) t
            ;; No system menu bar: the library draws the app's menus in the window.
            (app-instance:context-native-menus-p (host:host-context host)) nil
            (app-instance:context-appearance (host:host-context host))
            (if *portal* (portal:portal-appearance *portal*) :light))
      (device:report-debug-messages device))
    (when *atspi*
      (setf (linux-host-bridge host) (make-bridge host window title)))
    (setf (host:host-wake host) (lambda () (window:request-redraw window)))
    host))

(setf host:*platform* (make-linux-platform))
