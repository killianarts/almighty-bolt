(defpackage #:almighty-bolt/platform/windows/host
  (:use #:cl)
  (:local-nicknames (#:dl #:almighty-bolt/display-list)
                    (#:ring #:almighty-bolt/ring)
                    (#:kept #:almighty-bolt/kept)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:host #:almighty-bolt/host)
                    (#:win32 #:almighty-bolt/platform/windows/win32)
                    (#:ui-queue #:almighty-bolt/platform/windows/ui-queue)
                    (#:window #:almighty-bolt/platform/windows/window)
                    (#:clipboard #:almighty-bolt/platform/windows/clipboard)
                    (#:wic #:almighty-bolt/platform/windows/wic)
                    (#:file-dialog #:almighty-bolt/platform/windows/file-dialog)
                    (#:uia #:almighty-bolt/platform/windows/uia)
                    (#:screen-reader #:almighty-bolt/screen-reader)
                    (#:device #:almighty-bolt/render/d3d11/device)
                    (#:renderer #:almighty-bolt/render/d3d11/renderer)
                    (#:image-atlas #:almighty-bolt/render/d3d11/image-atlas)
                    (#:atlas #:almighty-bolt/render/d3d11/glyph-atlas)
                    (#:draw #:almighty-bolt/render/draw-text)
                    (#:font #:almighty-bolt/text/directwrite/font)
                    (#:line #:almighty-bolt/text/directwrite/line))
  (:export #:win-host
           #:win-context
           #:make-win-context
           #:make-host
           #:win-host-window
           #:win-host-swap-chain
           #:win-host-offscreen
           #:win-host-bridge
           #:*clear-color*))

(in-package #:almighty-bolt/platform/windows/host)

;;; The Windows host: what the host (src/host.lisp) needs of a platform, from Win32 and Direct3D 11.
;;; Its window is a Win32 window, whose thread runs the message loop (a thread of its own, made for
;;; it, when a REPL opens the window); its frames are drawn by the Direct3D 11 renderer into a
;;; flip-model swap chain.
;;;
;;; The keyboard and input methods (window, ime), image files (wic), the clipboard, file dialogs,
;;; menus and screen readers (uia) are each in a file of their own under src/platform/windows/. The
;;; context measures text with DirectWrite, and draws it and images through the renderer's atlases.

(defvar *clear-color* '(0 0 0 1)
  "The colour a window is cleared to before its frame is drawn: red, green, blue and alpha, 0 to 1.")

;;; --- the context, with text from DirectWrite and images from the renderer's atlas ---

(defstruct (win-context (:include app-instance:context)
                        (:constructor make-win-context (&key width height scale requester renderer)))
  "A context whose text operations are answered by DirectWrite, and whose images go into the
Direct3D renderer's image atlas. FONTS keeps the fonts made, by name and then by size."
  (renderer nil :read-only t)
  (fonts (make-hash-table :test 'equal) :read-only t)
  ;; True for the context of a host with a window, which uses the system's clipboard; any other keeps
  ;; what is copied to itself, as a test's context does.
  (windowed nil))

(defmethod app-instance:context-clipboard-text ((context win-context))
  (if (win-context-windowed context)
      (clipboard:clipboard-text)
      (call-next-method)))

(defmethod app-instance:context-set-clipboard-text ((context win-context) string)
  (if (win-context-windowed context)
      (clipboard:set-clipboard-text string)
      (call-next-method)))

(defmethod app-instance:context-font ((context win-context) name size &optional weight tracking)
  (let ((fonts (win-context-fonts context))
        (weight (or weight :regular))
        (tracking (or tracking 0)))
    (multiple-value-bind (entries present) (gethash name fonts)
      ;; By name, then by size, weight (as given: :bold and 700 are kept apart, which costs a font)
      ;; and tracking, so that asking again allocates nothing (as the Mac's context does).
      (or (loop :for (key . font) :in entries
                :when (and (= (first key) size) (eql (second key) weight) (= (third key) tracking))
                  :return font)
          (let ((font (font:make-font name size weight tracking)))
            ;; The caller's string may change later, so keep a copy as the key.
            (setf (gethash (if present name (copy-seq name)) fonts)
                  (acons (list size weight tracking) font entries))
            font)))))

(defmethod app-instance:context-measure ((context win-context) font string)
  (line:measure-text font string))

(defmethod app-instance:context-break-lines ((context win-context) font string width)
  (line:break-lines font string width))

(defmethod app-instance:context-caret-x ((context win-context) font string index)
  (line:caret-x (line:get-line font string) index))

(defmethod app-instance:context-index-at-x ((context win-context) font string x)
  (line:index-at-x (line:get-line font string) x))

(defmethod app-instance:context-caret-rect ((context win-context) font string index)
  (line:caret-rect (line:get-line font string) index))

(defmethod app-instance:context-forget-glyphs ((context win-context))
  ;; Nothing waits, as the Mac's must for the frame before: Direct3D runs the commands of the device's
  ;; context in order, so the textures are emptied after the frames already handed to it have read
  ;; them.
  (let ((renderer (win-context-renderer context)))
    (atlas:clear-glyph-atlas (renderer:renderer-atlas renderer))
    (image-atlas:clear-image-atlas (renderer:renderer-images renderer))))

(defmethod app-instance:context-push-text ((context win-context) display-list font string x baseline color
                                           &optional turn)
  (draw:push-line display-list (renderer:renderer-atlas (win-context-renderer context))
                  (line:get-line font string) (float x 1f0) (float baseline 1f0) color turn))

(defmethod app-instance:context-push-image ((context win-context) display-list image x y width height
                                            &key tint (opacity 1))
  ;; The image's top left is put on a whole pixel, so that one drawn at its own size is its pixels
  ;; one for one and not filtered soft.
  (let ((renderer (win-context-renderer context))
        (scale (app-instance:context-scale context)))
    (dl:push-image display-list (/ (fround (* x scale)) scale) (/ (fround (* y scale)) scale)
                   width height (image-atlas:atlas-image-index (renderer:renderer-images renderer) image)
                   (or tint (dl:pack-color 255 255 255 (round (* 255 (max 0 (min 1 opacity))))))
                   (and tint t))))

;;; --- the host ---

(defstruct (win-host (:include host:host)
                     (:constructor %make-win-host)
                     (:conc-name win-host-))
  (window nil)
  (swap-chain nil)
  ;; An off-screen target (the device's MAKE-OFFSCREEN-TARGET) to draw into in place of a window's
  ;; swap chain, for a host with no window that is timed (bench/results.lisp), as the Mac host's
  ;; acquire function can give an off-screen texture.
  (offscreen nil)
  ;; What a screen reader reads of the window (src/platform/windows/uia.lisp).
  (bridge nil))

(defun make-host (instance device &key (capacity 65536) (ring-capacity 4096) (scale 2) (atlas-size 1024)
                                    (image-atlas-size 2048) phases (kept-state (kept:make-kept-state)))
  "A host for INSTANCE drawing with the Direct3D DEVICE, with no window yet (see the macOS MAKE-HOST,
whose arguments these are: SCALE is the pixels a point the glyph atlas is rasterized at, which is the
scale text must be drawn at)."
  (let* ((renderer (renderer:make-renderer device :capacity capacity :scale scale :atlas-size atlas-size
                                                  :image-atlas-size image-atlas-size))
         (context (let ((context (make-win-context :width 0f0 :height 0f0 :scale 1f0 :renderer renderer)))
                    (setf (app-instance:context-phases-p context) (and phases t))
                    context))
         (host (%make-win-host :app instance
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

(defmethod app-instance:context-choose-file ((context win-context) kind types name callback)
  ;; The shell's dialog, for a context with a window; after the frame, since the dialog runs a loop
  ;; of its own (the message posted is handled once the frame's message is done). After WIN-HOST,
  ;; whose window it is in front of.
  (if (win-context-windowed context)
      (let ((owner (window:window-hwnd (win-host-window (app-instance:context-window context)))))
        (ui-queue:run-on-ui-thread-later
         (lambda () (funcall callback (file-dialog:choose-file owner kind types name)))))
      (call-next-method)))

;;; --- drawing a frame ---

(defmethod host:acquire-target ((host win-host))
  (let ((swap-chain (win-host-swap-chain host))
        (offscreen (win-host-offscreen host)))
    (cond (offscreen (values (device:offscreen-target-view offscreen) offscreen))
          (swap-chain (values (device:swap-chain-view swap-chain) swap-chain))
          (t (values 0 0)))))

(defmethod host:render-frame ((host win-host) view target width height scale)
  ;; TARGET is the window's swap chain, which is presented, or an off-screen target, which is not.
  (if (typep target 'device:offscreen-target)
      (renderer:render-display-list (host:host-renderer host) (host:host-display-list host) view
                                    (device:offscreen-target-width target)
                                    (device:offscreen-target-height target)
                                    width height scale :clear-color *clear-color*)
      (progn
        (renderer:render-display-list (host:host-renderer host) (host:host-display-list host) view
                                      (device:swap-chain-width target) (device:swap-chain-height target)
                                      width height scale :clear-color *clear-color*)
        (device:present target))))

(defmethod host:wait-for-render ((host win-host))
  ;; Present waits for the frame before to be shown.
  nil)

(defmethod host:last-render-ns ((host win-host))
  0)

(defmethod host:request-draw ((host win-host))
  (let ((window (win-host-window host)))
    (when window
      (win32:invalidate (window:window-hwnd window))
      t)))

(defmethod host:frame-pixels ((host win-host))
  ;; The last frame drawn again into a texture nobody sees, on the windows' thread (the device's
  ;; context is that thread's), or on this one if no loop is running.
  (flet ((draw ()
           (let* ((device (host-device host))
                  (context (host:host-context host))
                  (scale (app-instance:context-scale context))
                  (width (max 1 (round (* (app-instance:context-width context) scale))))
                  (height (max 1 (round (* (app-instance:context-height context) scale))))
                  (target (device:make-offscreen-target device width height)))
             (unwind-protect
                  (progn (renderer:render-display-list (host:host-renderer host) (host:host-display-list host)
                                                       (device:offscreen-target-view target) width height
                                                       (app-instance:context-width context)
                                                       (app-instance:context-height context) scale
                                                       :clear-color *clear-color*)
                         (values width height (device:read-pixels device target)))
               (device:release-offscreen-target target)))))
    (if (ui-queue:queue-running-p)
        (ui-queue:call-on-ui-thread #'draw)
        (draw))))

(defmethod host:host-keyboard-state ((host win-host))
  ;; The window has the keyboard (GetFocus) and is active (GetActiveWindow), both asked on the
  ;; windows' thread, whose they are, and the window in front is this process's.
  (flet ((ask ()
           (let ((hwnd (window:window-hwnd (win-host-window host))))
             (values (cffi:pointer-eq (win32:keyboard-focus) hwnd)
                     (cffi:pointer-eq (win32:active-window) hwnd)
                     (win32:foreground-window-ours-p)))))
    (if (ui-queue:queue-running-p)
        (ui-queue:call-on-ui-thread #'ask)
        (ask))))

(defun draw-window (host)
  "The window's WM_PAINT: the swap chain takes the window's size, and a frame is made."
  (let* ((window (win-host-window host))
         (device (host-device host))
         (scale (window:window-scale window)))
    (multiple-value-bind (width height) (window:window-pixel-size window)
      (when (and (plusp width) (plusp height))
        (device:resize-swap-chain device (win-host-swap-chain host) width height)
        (host:run-frame host (float (/ width scale) 1f0) (float (/ height scale) 1f0) (float scale 1f0))
        ;; The pointer takes the shape the frame said, for what is under it.
        (window:set-window-cursor window (app-instance:context-cursor (host:host-context host)))
        ;; The input method is the window's while the app takes text, its candidates by the caret.
        (window:follow-text-input window)
        ;; The window's menu bar has the app's menus (each window has its own on Windows).
        (window:set-window-menus window (app-instance:app-menus (host:host-app host)))
        ;; What a screen reader reads may have changed.
        (when (win-host-bridge host)
          (screen-reader:frame-presented (win-host-bridge host)))
        (device:report-debug-messages device)))))

;;; --- a window ---

(defun window-closed (host)
  "HOST's window has been destroyed: the host forgets it, and the loop stops if it was the last."
  (unwind-protect (progn (when (win-host-bridge host)
                           (uia:release-bridge (win-host-bridge host)))
                         (host:window-closing host))
    (let ((swap-chain (win-host-swap-chain host)))
      (setf (win-host-swap-chain host) nil
            (host:host-wake host) nil)
      (when swap-chain
        (device:release-swap-chain swap-chain))
      (renderer:release-renderer (host:host-renderer host)))
    (when (and (null (host:open-hosts)) (host:may-stop-p))
      (win32:post-quit-message))))

(defmethod host:close-host-window ((host win-host))
  (window:close-window (win-host-window host)))

(defmethod host:close-host-window-at-once ((host win-host))
  (window:destroy-window-now (win-host-window host)))

(defmethod host:show-host-window ((host win-host) placement)
  (window:show-window (win-host-window host)
                      (loop :for (key value) :on placement :by #'cddr
                            :append (list key (if (member key '(:beside :cascade))
                                                  (win-host-window value)
                                                  value))))
  (win32:invalidate (window:window-hwnd (win-host-window host))))

;;; --- the platform ---

(defstruct windows-platform
  "Win32's: the windows' thread is the one that runs the message loop, and work is handed to it
through a message-only window (see ui-queue).")

(defmethod host:ui-thread-p ((platform windows-platform))
  (ui-queue:ui-thread-p))

(defmethod host:run-on-ui-thread ((platform windows-platform) thunk)
  (ui-queue:run-on-ui-thread thunk))

(defmethod host:run-on-ui-thread-later ((platform windows-platform) thunk)
  (ui-queue:run-on-ui-thread-later thunk))

(defmethod host:call-on-ui-thread ((platform windows-platform) thunk)
  (ui-queue:call-on-ui-thread thunk))

(defmethod host:platform-load-image ((platform windows-platform) path scale)
  (wic:load-image path :scale scale))

(defmethod host:platform-load-font-file ((platform windows-platform) path)
  (font:load-font-file path))

(defun message-loop ()
  "Dispatch the thread's messages until WM_QUIT."
  (cffi:with-foreign-object (msg '(:struct win32:msg))
    (loop
      (let ((result (win32:get-message msg)))
        (cond ((zerop result) (return))
              ((minusp result) (error "GetMessageW failed: Windows error ~d." (win32:last-error)))
              (t (win32:translate-message msg)
                 (win32:dispatch-message msg)))))))

(defmethod host:run-event-loop ((platform windows-platform) setup &key (ends-process t))
  (ui-queue:start-queue)
  (unwind-protect
       (progn (funcall setup)
              (message-loop))
    ;; A window is destroyed by the thread that made it, which is this one, and is about to stop
    ;; taking messages.
    (dolist (host (host:open-hosts))
      (when (typep host 'win-host)
        (window:destroy-window-now (win-host-window host))))
    (ui-queue:stop-queue))
  (when ends-process
    (sb-ext:exit :code 0)))

(defmethod host:start-event-loop ((platform windows-platform) body)
  ;; Any thread can run a message loop, so the windows get a thread of their own.
  (sb-thread:make-thread body :name "windows")
  nil)

(defun make-bridge (host window)
  "The bridge that shows a screen reader what HOST's WINDOW shows: the tree of the app the host has
when it is asked (the app may have been made again), and a press that is a click there, posted so
that UI Automation's call returns first."
  (flet ((later (act)
           (lambda (&rest arguments)
             (let ((thunk (lambda () (apply act host arguments))))
               (if (ui-queue:queue-running-p)
                   (ui-queue:run-on-ui-thread-later thunk)
                   (funcall thunk))))))
    (uia:make-bridge (window:window-hwnd window)
                     :tree (lambda () (app-instance:accessibility-tree (host:host-app host)))
                     :press (later #'host:click-at)
                     :secondary-press (later #'host:secondary-click-at)
                     :type-text (later #'host:type-at)
                     :scale (lambda () (window:window-scale window)))))

(defmethod host:make-host-window ((platform windows-platform) instance &key title width height capacity
                                                                           kept-state)
  ;; The window first, whose scale the glyph atlas is rasterized at (as on macOS, the scale it has
  ;; when it is made); what it says before the host is made goes nowhere.
  (let* ((device (device:default-device))
         (host nil)
         (window (window:make-window :title title :width width :height height
                                     :event-handler (lambda (event)
                                                      (when host (host:host-deliver-event host event)))
                                     :on-paint (lambda () (when host (draw-window host)))
                                     :on-close (lambda () (when host (window-closed host)))
                                     :text-input (lambda ()
                                                   (when host
                                                     (let* ((context (host:host-context host))
                                                            (rect (app-instance:context-text-input-rect context)))
                                                       (values (app-instance:context-text-input-p context)
                                                               (aref rect 0) (aref rect 1)
                                                               (aref rect 2) (aref rect 3)))))
                                     ;; The system's apps went dark or light: the window's theme follows.
                                     :on-appearance (lambda (appearance)
                                                      (when host
                                                        (setf (app-instance:context-appearance (host:host-context host))
                                                              appearance)
                                                        (host:request-host-frame host)))
                                     :get-object (lambda (wparam lparam)
                                                   (and host (win-host-bridge host)
                                                        (uia:answer-get-object (win-host-bridge host)
                                                                               wparam lparam)))))
         (hwnd (window:window-hwnd window)))
    (setf host (make-host instance device :capacity capacity :kept-state kept-state
                                          :scale (window:window-scale window))
          (win-host-window host) window
          (win-host-bridge host) (make-bridge host window)
          (app-instance:context-appearance (host:host-context host)) (window:window-appearance window)
          (win-context-windowed (host:host-context host)) t)
    (multiple-value-bind (pixel-width pixel-height) (window:window-pixel-size window)
      (setf (win-host-swap-chain host) (device:make-swap-chain device hwnd pixel-width pixel-height)))
    (device:report-debug-messages device)
    (setf (host:host-wake host) (lambda () (win32:invalidate hwnd)))
    host))

(setf host:*platform* (make-windows-platform))
