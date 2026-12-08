(defpackage #:almighty-bolt/platform/macos/host
  (:use #:cl)
  (:local-nicknames (#:dl #:almighty-bolt/display-list)
                    (#:ring #:almighty-bolt/ring)
                    (#:kept #:almighty-bolt/kept)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:host #:almighty-bolt/host)
                    (#:objc #:almighty-bolt/platform/macos/objc)
                    (#:main-queue #:almighty-bolt/platform/macos/main-queue)
                    (#:macos-app #:almighty-bolt/platform/macos/app)
                    (#:window #:almighty-bolt/platform/macos/window)
                    (#:screen-reader #:almighty-bolt/screen-reader)
                    (#:view #:almighty-bolt/platform/macos/view)
                    (#:panel #:almighty-bolt/platform/macos/file-panel)
                    (#:pb #:almighty-bolt/platform/macos/pasteboard)
                    (#:font #:almighty-bolt/text/font)
                    (#:line #:almighty-bolt/text/line)
                    (#:device #:almighty-bolt/render/metal/device)
                    (#:renderer #:almighty-bolt/render/metal/renderer)
                    (#:target #:almighty-bolt/render/metal/target)
                    (#:image-file #:almighty-bolt/render/image-file)
                    (#:draw #:almighty-bolt/render/draw-text)
                    (#:atlas #:almighty-bolt/render/metal/glyph-atlas)
                    (#:image-atlas #:almighty-bolt/render/metal/image-atlas))
  (:export #:mac-host
           #:make-host
           #:mac-host-window
           #:mac-host-view
           #:mac-host-acquire
           #:make-mac-context
           #:mac-context-pasteboard
           #:host-keyboard-state))

(in-package #:almighty-bolt/platform/macos/host)

;;; The macOS host: what the host (src/host.lisp) needs of a platform, from AppKit, Core Text and
;;; Metal. Its window and view are an NSWindow and an MTKView, its event loop is NSApplication's on
;;; the process's main thread, its context answers text with Core Text and the renderer's glyph
;;; atlas, and its frames are drawn with Metal.

;;; --- the context, with text from Core Text and the glyph atlas ---

(defstruct (mac-context (:include app-instance:context)
                        (:constructor make-mac-context
                            (&key width height scale requester renderer)))
  "A context whose text operations are answered by Core Text and the renderer's
glyph atlas. FONTS keeps the fonts made, by name and then by size. PASTEBOARD is the macOS
pasteboard that copy and paste use; with none (a host made without a window, as in tests), what is
copied is kept in the context and the person's clipboard is never touched."
  (renderer nil :read-only t)
  (fonts (make-hash-table :test 'equal) :read-only t)
  (pasteboard nil)
  ;; True for the context of a host with a window, which shows the system's file panels.
  (windowed nil))

(defmethod app-instance:context-clipboard-text ((context mac-context))
  (let ((pasteboard (mac-context-pasteboard context)))
    (if pasteboard
        (pb:pasteboard-string pasteboard)
        (call-next-method))))

(defmethod app-instance:context-choose-file ((context mac-context) kind types name callback)
  ;; The system's panel, for a context with a window; after the frame, since the panel runs a loop
  ;; of its own.
  (if (mac-context-windowed context)
      (main-queue:run-on-main-in-a-turn (lambda ()
                                      (funcall callback (panel:run-file-panel (panel:make-file-panel kind :types types
                                                                                                          :name name)))))
      (call-next-method)))

(defmethod app-instance:context-set-clipboard-text ((context mac-context) string)
  (let ((pasteboard (mac-context-pasteboard context)))
    (if pasteboard
        (pb:set-pasteboard-string pasteboard string)
        (call-next-method))))

(defmethod app-instance:context-font ((context mac-context) name size &optional weight tracking)
  (let ((fonts (mac-context-fonts context))
        (weight (or weight :regular))
        (tracking (or tracking 0)))
    (multiple-value-bind (entries present) (gethash name fonts)
      ;; By name, then by size, weight (as given: :bold and 700 are kept apart, which costs a font)
      ;; and tracking, so that asking again allocates nothing.
      (or (loop :for (key . font) :in entries
                :when (and (= (first key) size) (eql (second key) weight) (= (third key) tracking))
                  :return font)
          (let ((font (font:make-font name size weight tracking)))
            ;; The caller's string may change later, so keep a copy as the key.
            (setf (gethash (if present name (copy-seq name)) fonts)
                  (acons (list size weight tracking) font entries))
            font)))))

(defmethod app-instance:context-measure ((context mac-context) font string)
  (line:measure-text font string))

(defmethod app-instance:context-break-lines ((context mac-context) font string width)
  (line:break-lines font string width))

(defmethod app-instance:context-caret-x ((context mac-context) font string index)
  (line:caret-x (line:get-line font string) index))

(defmethod app-instance:context-index-at-x ((context mac-context) font string x)
  (line:index-at-x (line:get-line font string) x))

(defmethod app-instance:context-caret-rect ((context mac-context) font string index)
  (line:caret-rect (line:get-line font string) index))

(defmethod app-instance:context-forget-glyphs ((context mac-context))
  ;; The frame before may still be drawing from the atlas.
  (let ((renderer (mac-context-renderer context)))
    (renderer:wait-for-last-frame renderer)
    (atlas:clear-glyph-atlas (renderer:renderer-atlas renderer))
    (image-atlas:clear-image-atlas (renderer:renderer-images renderer))))

(defmethod app-instance:context-push-text ((context mac-context) display-list font string x baseline color
                                           &optional turn)
  (draw:push-line display-list (renderer:renderer-atlas (mac-context-renderer context))
                  (line:get-line font string) (float x 1f0) (float baseline 1f0) color turn))

(defmethod app-instance:context-push-image ((context mac-context) display-list image x y width height
                                            &key tint (opacity 1))
  ;; The image's top left is put on a whole pixel, as a glyph's is, so that one drawn at its own
  ;; size is its pixels one for one and not filtered soft.
  (let* ((renderer (mac-context-renderer context))
         (scale (atlas:glyph-atlas-scale (renderer:renderer-atlas renderer))))
    (dl:push-image display-list (/ (fround (* x scale)) scale) (/ (fround (* y scale)) scale)
                   width height (image-atlas:atlas-image-index (renderer:renderer-images renderer) image)
                   (or tint (dl:pack-color 255 255 255 (round (* 255 (max 0 (min 1 opacity))))))
                   (and tint t))))

;;; --- the host ---

(defstruct (mac-host (:include host:host)
                     (:constructor %make-mac-host)
                     (:conc-name mac-host-))
  (window nil)
  (view nil)
  ;; Returns the render pass and the drawable to draw into, as two values, or zero
  ;; for both if there is nothing to draw into just now.
  (acquire (lambda () (values 0 0)) :type function))

(defun make-host (instance device pixel-format
                  &key (capacity 65536) (ring-capacity 4096) (scale 2) (atlas-size 1024)
                    (image-atlas-size 2048) phases
                    (kept-state (kept:make-kept-state)))
  "A host for INSTANCE drawing with DEVICE into targets of PIXEL-FORMAT, with no
window yet. CAPACITY is the most commands a frame may hold. SCALE is the pixels a
point that the glyph atlas is rasterized at, which is the scale text must be drawn
at, and ATLAS-SIZE the pixels square the atlas is; IMAGE-ATLAS-SIZE is the pixels square the image
atlas is. With PHASES, the instrumentation is on: the app's update, layout and paint
times, the first build, garbage collection and the GPU's time go into the ring as well
(see WITH-PHASE). KEPT-STATE is what the app keeps when it is made again (SESSION-LET); the one that
made INSTANCE had it bound. A window's host is made by MAKE-HOST-WINDOW; tests make one and call
RUN-FRAME."
  (let* ((renderer (renderer:make-renderer device pixel-format :capacity capacity :scale scale
                                                               :atlas-size atlas-size
                                                               :image-atlas-size image-atlas-size))
         (context (let ((context (make-mac-context :width 0f0 :height 0f0 :scale 1f0
                                                   :renderer renderer)))
                    (setf (app-instance:context-phases-p context) (and phases t))
                    context))
         (host (%make-mac-host :app instance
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

;;; --- drawing a frame ---

(defmethod host:acquire-target ((host mac-host))
  (funcall (mac-host-acquire host)))

(defmethod host:render-frame ((host mac-host) pass drawable width height scale)
  (renderer:render-display-list (host:host-renderer host) (host:host-display-list host)
                                pass drawable width height scale))

(defmethod host:wait-for-render ((host mac-host))
  (renderer:wait-for-last-frame (host:host-renderer host)))

(defmethod host:last-render-ns ((host mac-host))
  ;; The frame before's command buffer says how long it took.
  (renderer:last-frame-gpu-ns (host:host-renderer host)))

(defmethod host:end-text-composition ((host mac-host))
  (let ((view (mac-host-view host)))
    (when view
      (view:end-composition view))))

(defmethod host:request-draw ((host mac-host))
  (let ((view (mac-host-view host)))
    (when view
      (view:request-draw view)
      t)))

(defmethod host:frame-pixels ((host mac-host))
  ;; The display list of the last frame drawn again, with the host's own renderer (the glyphs it
  ;; names are in that renderer's atlas), into a texture that nobody sees, between frames, on the
  ;; main thread.
  (main-queue:call-on-main
   (lambda ()
     (objc:with-masked-float-traps
       (objc:with-autorelease-pool
         (let* ((context (host:host-context host))
                (width (app-instance:context-width context))
                (height (app-instance:context-height context))
                (scale (app-instance:context-scale context))
                (pixel-width (max 1 (round (* width scale))))
                (pixel-height (max 1 (round (* height scale))))
                (target (target:make-offscreen-target (device:default-device) pixel-width pixel-height)))
           (renderer:render-display-list (host:host-renderer host) (host:host-display-list host)
                                         (target:offscreen-target-descriptor target) 0 width height scale)
           (renderer:wait-for-last-frame (host:host-renderer host))
           (values pixel-width pixel-height (target:read-pixels target))))))))

;;; --- a window ---

(defun view-acquirer (object)
  "A function that asks the MTKView OBJECT for its render pass and drawable."
  (lambda ()
    (let ((pass (objc:msg-send :id object "currentRenderPassDescriptor"))
          (drawable (objc:msg-send :id object "currentDrawable")))
      (if (or (zerop pass) (zerop drawable))
          (values 0 0)
          (values pass drawable)))))

(defun draw-view (host view)
  "The view's draw callback: read its size and scale, and make a frame. A frame that took input asks
the other windows for one (see REQUEST-OTHER-FRAMES)."
  (when host
    (let ((object (view:metal-view-object view)))
      (multiple-value-bind (x y width height) (objc:msg-send :rect object "bounds")
        (declare (ignore x y))
        (let* ((pixel-width (objc:msg-send :size object "drawableSize"))
               (builds (host:run-frame host
                                       (float width 1f0) (float height 1f0)
                                       (if (plusp width) (float (/ pixel-width width) 1f0) 1f0))))
          ;; The pointer takes the shape the frame said, for what is under it.
          (view:set-view-cursor view (app-instance:context-cursor (host:host-context host)))
          ;; The menu bar has the menus of the window that has the keyboard.
          (when (objc:msg-send :bool (window:window-object (mac-host-window host)) "isKeyWindow")
            (macos-app:set-app-menus (app-instance:app-menus (host:host-app host))))
          ;; What a screen reader reads is out of date now, and is made when it is asked for.
          (let ((bridge (view:metal-view-bridge view)))
            (when bridge
              (screen-reader:frame-presented bridge)))
          (when (> builds 1)
            (host:request-other-frames host)))))))

(defmethod host:close-host-window ((host mac-host))
  (window:close-window (mac-host-window host)))

(defmethod host:close-host-window-at-once ((host mac-host))
  (objc:msg-send :void (window:window-object (mac-host-window host)) "close"))

(defmethod host:forget-host-window ((host mac-host))
  ;; The screen reader lets go of the view.
  (let* ((view (mac-host-view host))
         (bridge (and view (view:metal-view-bridge view))))
    (when bridge
      (setf (view:metal-view-bridge view) nil)
      (screen-reader:release-bridge bridge))))

(defun host-keyboard-state (host)
  "Where a key would go, as three values that are true or false: whether the host's view is the
first responder of its window, whether the window is the key window, and whether the application
is the active one. A person can type into the app only when all three are true. Safe from any
thread."
  (main-queue:call-on-main
   (lambda ()
     (let ((window (window:window-object (mac-host-window host)))
           (view (view:metal-view-object (mac-host-view host)))
           (app (objc:msg-send :id (objc:objc-class "NSApplication") "sharedApplication")))
       (values (eql (objc:msg-send :id window "firstResponder") view)
               (and (objc:msg-send :bool window "isKeyWindow") t)
               (and (objc:msg-send :bool app "isActive") t))))))

(defun window-placement (placement)
  "PLACEMENT with the hosts it names (:BESIDE, :CASCADE) given as their windows, as PLACE-WINDOW
takes it."
  (loop :for (key value) :on placement :by #'cddr
        :append (list key (if (member key '(:beside :cascade))
                              (mac-host-window value)
                              value))))

(defmethod host:show-host-window ((host mac-host) placement)
  (window:show-window (mac-host-window host) (window-placement placement))
  (view:request-draw (mac-host-view host)))

;;; --- the platform ---

(defstruct macos-platform
  "AppKit's: the windows' thread is the process's main thread, and work is handed to it through
Grand Central Dispatch's main queue.")

(defmethod host:ui-thread-p ((platform macos-platform))
  (main-queue:on-main-thread-p))

(defmethod host:run-on-ui-thread ((platform macos-platform) thunk)
  (main-queue:run-on-main thunk))

(defmethod host:run-on-ui-thread-later ((platform macos-platform) thunk)
  (main-queue:run-on-main-later thunk))

(defmethod host:call-on-ui-thread ((platform macos-platform) thunk)
  (main-queue:call-on-main thunk))

(defmethod host:platform-load-image ((platform macos-platform) path scale)
  (image-file:load-image path :scale scale))

(defmethod host:platform-load-font-file ((platform macos-platform) path)
  (font:load-font-file path))

(defmethod host:run-event-loop ((platform macos-platform) setup &key (ends-process t))
  (macos-app:run-application setup :ends-process ends-process))

(defmethod host:start-event-loop ((platform macos-platform) body)
  (when (main-queue:on-main-thread-p)
    (error "OPEN-HOST is called from the main thread, which it needs for the window's event ~
            loop and which would then never come back. Call it from another thread (a REPL in an ~
            editor is on one), or use RUN-HOST to give this thread to the window."))
  (sb-thread:interrupt-thread
   (sb-thread:main-thread)
   ;; An interruption runs with interrupts off, and this one is the window's event loop, which
   ;; goes on for as long as the window is open. With them off the Lisp cannot exit while a
   ;; window is open (Slynk's quit-lisp leaves the process hung), because EXIT unwinds the main
   ;; thread by interrupting it.
   (lambda ()
     (sb-sys:with-interrupts
       (funcall body)))))

(defmethod host:make-host-window ((platform macos-platform) instance &key title width height capacity
                                                                         kept-state)
  (let* ((host nil)
         (device (device:default-device))
         (window (window:make-window :title title :width width :height height
                                     :event-handler (lambda (event)
                                                      (host:host-deliver-event host event))
                                     :on-close (lambda () (host:window-closing host))))
         (view (view:make-metal-view :device device :width width :height height
                                     ;; Read when asked, from the app the host has then: the app
                                     ;; may have been made again.
                                     :accessibility-tree (lambda ()
                                                           (app-instance:accessibility-tree (host:host-app host)))
                                     :accessibility-press (lambda (x y) (host:click-at host x y))
                                     :accessibility-secondary-press
                                     (lambda (x y) (host:secondary-click-at host x y))
                                     :on-draw (lambda (view) (draw-view host view))
                                     ;; The system went dark or light: the window's theme follows.
                                     :on-appearance (lambda (view)
                                                      (setf (app-instance:context-appearance (host:host-context host))
                                                            (view:view-appearance (view:metal-view-object view)))
                                                      (host:request-host-frame host))
                                     :event-handler (lambda (event)
                                                      (host:host-deliver-event host event))
                                     :text-input (lambda ()
                                                   (let* ((context (host:host-context host))
                                                          (rect (app-instance:context-text-input-rect context)))
                                                     (values (app-instance:context-text-input-p context)
                                                             (float (aref rect 0) 1d0)
                                                             (float (aref rect 1) 1d0)
                                                             (float (aref rect 2) 1d0)
                                                             (float (aref rect 3) 1d0))))))
         (object (view:metal-view-object view)))
    (setf host (make-host instance device (objc:msg-send :ulong object "colorPixelFormat")
                          :capacity capacity
                          :scale (window:window-scale-factor window)
                          :kept-state kept-state))
    (setf (mac-context-pasteboard (host:host-context host)) (pb:general-pasteboard)
          (mac-context-windowed (host:host-context host)) t
          (app-instance:context-appearance (host:host-context host)) (view:view-appearance object))
    (setf (mac-host-window host) window
          (mac-host-view host) view
          (mac-host-acquire host) (view-acquirer object)
          (host:host-wake host) (lambda ()
                                  (objc:msg-send :void object "setNeedsDisplay:" (:bool t))))
    (window:set-content-view window object)
    host))

(setf host:*platform* (make-macos-platform)
      macos-app:*may-stop-p* #'host:may-stop-p)
