(defpackage #:almighty-bolt/platform/linux/host
  (:use #:cl)
  (:local-nicknames (#:dl #:almighty-bolt/display-list)
                    (#:ring #:almighty-bolt/ring)
                    (#:kept #:almighty-bolt/kept)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:host #:almighty-bolt/host)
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
           #:linux-host-offscreen
           #:*clear-color*))

(in-package #:almighty-bolt/platform/linux/host)

;;; The Linux host: what the host (src/host.lisp) needs of a platform. So far it has no windows: a
;;; host made with MAKE-HOST measures text with Pango, draws it and images through the OpenGL
;;; renderer's atlases, and draws its frames off screen, and images and fonts are loaded from files.

(defvar *clear-color* '(0 0 0 1)
  "The colour a frame is cleared to before it is drawn: red, green, blue and alpha, 0 to 1.")

;;; --- the context, with text from Pango and images from the renderer's atlas ---

(defstruct (linux-context (:include host-context:render-context)
                          (:constructor make-linux-context (&key width height scale requester renderer)))
  "A context whose text operations are answered by Pango, and whose images go into the OpenGL
renderer's image atlas. FONTS keeps the fonts made, by name and then by size.")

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
  ;; The off-screen target (the device's MAKE-OFFSCREEN-TARGET) its frames are drawn into, or NIL.
  (offscreen nil))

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

;;; --- drawing a frame ---

(defmethod host:acquire-target ((host linux-host))
  (let ((offscreen (linux-host-offscreen host)))
    (if offscreen
        (values (device:offscreen-target-framebuffer offscreen) offscreen)
        (values 0 0))))

(defmethod host:render-frame ((host linux-host) framebuffer target width height scale)
  (renderer:render-display-list (host:host-renderer host) (host:host-display-list host) framebuffer
                                (device:offscreen-target-width target)
                                (device:offscreen-target-height target)
                                width height scale :clear-color *clear-color*))

(defmethod host:wait-for-render ((host linux-host))
  nil)

(defmethod host:last-render-ns ((host linux-host))
  0)

(defmethod host:frame-pixels ((host linux-host))
  ;; The last frame drawn again into a texture nobody sees.
  (let* ((renderer (host:host-renderer host))
         (device (renderer:renderer-device renderer))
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
      (device:release-offscreen-target target))))

;;; --- the platform ---

(defstruct linux-platform
  "Linux, which so far has no windows of its own: no thread is the windows' thread.")

(defun no-windows ()
  (error "almighty-bolt has no windows on Linux yet: text, images and drawing off screen work."))

(defmethod host:ui-thread-p ((platform linux-platform))
  nil)

(defmethod host:run-on-ui-thread ((platform linux-platform) thunk)
  (declare (ignore thunk))
  (no-windows))

(defmethod host:run-on-ui-thread-later ((platform linux-platform) thunk)
  (declare (ignore thunk))
  (no-windows))

(defmethod host:call-on-ui-thread ((platform linux-platform) thunk)
  (declare (ignore thunk))
  (no-windows))

(defmethod host:run-event-loop ((platform linux-platform) setup &key ends-process)
  (declare (ignore setup ends-process))
  (no-windows))

(defmethod host:start-event-loop ((platform linux-platform) body)
  (declare (ignore body))
  (no-windows))

(defmethod host:platform-load-image ((platform linux-platform) path scale)
  (image-file:load-image path :scale scale))

(defmethod host:platform-load-font-file ((platform linux-platform) path)
  (font:load-font-file path))

(setf host:*platform* (make-linux-platform))
