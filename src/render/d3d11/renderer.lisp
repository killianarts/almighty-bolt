(defpackage #:almighty-bolt/render/d3d11/renderer
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com)
                    (#:device #:almighty-bolt/render/d3d11/device)
                    (#:rect-pipeline #:almighty-bolt/render/d3d11/rect-pipeline)
                    (#:image-atlas #:almighty-bolt/render/d3d11/image-atlas)
                    (#:instances #:almighty-bolt/render/instances)
                    (#:dl #:almighty-bolt/display-list))
  (:export #:renderer
           #:make-renderer
           #:release-renderer
           #:renderer-device
           #:renderer-capacity
           #:renderer-images
           #:renderer-shader-compile-ns
           #:renderer-pipeline-ns
           #:render-display-list
           #:wait-for-last-frame
           #:last-frame-gpu-ns))

(in-package #:almighty-bolt/render/d3d11/renderer)

;;; Draws a display list with Direct3D 11, as the Metal renderer does (src/render/metal/renderer.lisp):
;;; the commands are written into a buffer as instances (src/render/instances.lisp), and drawn as one
;;; instanced draw of a four-vertex strip, or, if the list clips, one for each stretch of commands that
;;; has the same clip, in order, each with its scissor rectangle. The instance buffer is mapped with
;;; WRITE_DISCARD each frame, so the driver gives a fresh one while the GPU still reads the last, and
;;; nothing waits for the frame before.
;;;
;;; The glyph atlas is not here yet: it comes with DirectWrite. Until then the shader's glyph texture
;;; and boxes are a texture of one pixel and a buffer of one box, which no command names.

(defconstant +context-vs-set-constant-buffers+ 7)
(defconstant +context-ps-set-shader-resources+ 8)
(defconstant +context-ps-set-shader+ 9)
(defconstant +context-ps-set-samplers+ 10)
(defconstant +context-vs-set-shader+ 11)
(defconstant +context-map+ 14)
(defconstant +context-unmap+ 15)
(defconstant +context-ia-set-input-layout+ 17)
(defconstant +context-ia-set-vertex-buffers+ 18)
(defconstant +context-draw-instanced+ 21)
(defconstant +context-ia-set-primitive-topology+ 24)
(defconstant +context-vs-set-shader-resources+ 25)
(defconstant +context-om-set-blend-state+ 35)
(defconstant +context-rs-set-state+ 43)
(defconstant +context-rs-set-scissor-rects+ 45)
(defconstant +context-update-subresource+ 48)

(defconstant +usage-default+ 0)
(defconstant +usage-dynamic+ 2)
(defconstant +bind-vertex-buffer+ #x1)
(defconstant +bind-constant-buffer+ #x4)
(defconstant +bind-shader-resource+ #x8)
(defconstant +cpu-access-write+ #x10000)
(defconstant +map-write-discard+ 4)
(defconstant +primitive-topology-triangle-strip+ 5)

(defstruct (renderer (:constructor %make-renderer))
  (device nil :read-only t)
  (pipeline nil :read-only t)
  (instance-buffer nil :read-only t)
  (constant-buffer nil :read-only t)
  (capacity 0 :type fixnum :read-only t)
  (images nil :read-only t)
  ;; Until the glyph atlas: a texture of one pixel, a buffer of one box, and their views.
  (glyph-texture nil :read-only t)
  (glyph-view nil :read-only t)
  (glyph-uv-buffer nil :read-only t)
  (glyph-uv-view nil :read-only t)
  (runs (instances:make-runs) :read-only t))

(defun renderer-shader-compile-ns (renderer)
  (rect-pipeline:pipeline-shader-compile-ns (renderer-pipeline renderer)))

(defun renderer-pipeline-ns (renderer)
  (rect-pipeline:pipeline-states-ns (renderer-pipeline renderer)))

(defun make-renderer (device &key (capacity 65536) (image-atlas-size 2048))
  "A renderer on DEVICE that draws up to CAPACITY commands a frame, with an image atlas
IMAGE-ATLAS-SIZE pixels square. Compiles the shaders, which takes a few milliseconds."
  (let ((glyph-texture (device:make-texture device 1 1 +usage-default+ +bind-shader-resource+ 0
                                            :format device:+format-r8-unorm+))
        (glyph-uv-buffer (device:make-buffer device 16 +usage-default+ +bind-shader-resource+)))
    (%make-renderer :device device
                    :pipeline (rect-pipeline:make-pipeline device)
                    :instance-buffer (device:make-buffer device (* capacity instances:+instance-bytes+)
                                                         +usage-dynamic+ +bind-vertex-buffer+
                                                         :cpu-access +cpu-access-write+)
                    :constant-buffer (device:make-buffer device 16 +usage-default+ +bind-constant-buffer+)
                    :capacity capacity
                    :images (image-atlas:make-image-atlas device :size image-atlas-size)
                    :glyph-texture glyph-texture
                    :glyph-view (device:texture-view device glyph-texture)
                    :glyph-uv-buffer glyph-uv-buffer
                    :glyph-uv-view (device:buffer-view device glyph-uv-buffer
                                                       device:+format-r32g32b32a32-float+ 1))))

(defun release-renderer (renderer)
  (rect-pipeline:release-pipeline (renderer-pipeline renderer))
  (image-atlas:release-image-atlas (renderer-images renderer))
  (mapc #'com:release (list (renderer-instance-buffer renderer) (renderer-constant-buffer renderer)
                            (renderer-glyph-view renderer) (renderer-glyph-texture renderer)
                            (renderer-glyph-uv-view renderer) (renderer-glyph-uv-buffer renderer)))
  nil)

(defun wait-for-last-frame (renderer)
  "Nothing: a frame never waits for the one before (see above)."
  (declare (ignore renderer))
  nil)

(defun last-frame-gpu-ns (renderer)
  "How long the GPU took for the last frame, which this renderer does not measure yet: 0."
  (declare (ignore renderer))
  0)

(defun copy-instances (renderer display-list width height scale)
  "Write DISPLAY-LIST's commands into the instance buffer, returning how many instances there are."
  (let ((context (device:device-context (renderer-device renderer)))
        (buffer (renderer-instance-buffer renderer)))
    (cffi:with-foreign-object (mapped :uint8 16)
      (com:check-hresult (com:com-call context +context-map+ :int32 :pointer buffer :uint32 0
                                                                    :uint32 +map-write-discard+ :uint32 0
                                                                    :pointer mapped)
                         "ID3D11DeviceContext::Map")
      (unwind-protect
           (instances:copy-commands (renderer-runs renderer) display-list (cffi:mem-ref mapped :pointer)
                                    (renderer-capacity renderer) width height scale)
        (com:com-call context +context-unmap+ :void :pointer buffer :uint32 0)))))

(defun set-scissor (context x y width height)
  (cffi:with-foreign-object (rect :int32 4)
    (setf (cffi:mem-aref rect :int32 0) x
          (cffi:mem-aref rect :int32 1) y
          (cffi:mem-aref rect :int32 2) (+ x width)
          (cffi:mem-aref rect :int32 3) (+ y height))
    (com:com-call context +context-rs-set-scissor-rects+ :void :uint32 1 :pointer rect)))

(defun set-state (renderer width height scale)
  "Set the pipeline, the instance buffer, the frame's constants and the atlases."
  (let* ((context (device:device-context (renderer-device renderer)))
         (pipeline (renderer-pipeline renderer))
         (images (renderer-images renderer)))
    (cffi:with-foreign-objects ((constants :float 4) (pointers :pointer 2) (stride :uint32) (offset :uint32))
      (setf (cffi:mem-aref constants :float 0) width
            (cffi:mem-aref constants :float 1) height
            (cffi:mem-aref constants :float 2) scale
            (cffi:mem-aref constants :float 3) 0f0)
      (com:com-call context +context-update-subresource+ :void :pointer (renderer-constant-buffer renderer)
                    :uint32 0 :pointer (cffi:null-pointer) :pointer constants :uint32 16 :uint32 0)
      (com:com-call context +context-ia-set-input-layout+ :void
                    :pointer (rect-pipeline:pipeline-input-layout pipeline))
      (com:com-call context +context-ia-set-primitive-topology+ :void
                    :uint32 +primitive-topology-triangle-strip+)
      (setf (cffi:mem-aref pointers :pointer 0) (renderer-instance-buffer renderer)
            (cffi:mem-ref stride :uint32) instances:+instance-bytes+
            (cffi:mem-ref offset :uint32) 0)
      (com:com-call context +context-ia-set-vertex-buffers+ :void
                    :uint32 0 :uint32 1 :pointer pointers :pointer stride :pointer offset)
      (com:com-call context +context-vs-set-shader+ :void
                    :pointer (rect-pipeline:pipeline-vertex-shader pipeline) :pointer (cffi:null-pointer)
                    :uint32 0)
      (setf (cffi:mem-aref pointers :pointer 0) (renderer-constant-buffer renderer))
      (com:com-call context +context-vs-set-constant-buffers+ :void :uint32 0 :uint32 1 :pointer pointers)
      ;; The boxes of the glyphs and the images, which the vertex shader reads as t2 and t3.
      (setf (cffi:mem-aref pointers :pointer 0) (renderer-glyph-uv-view renderer)
            (cffi:mem-aref pointers :pointer 1) (image-atlas:image-atlas-uv-view images))
      (com:com-call context +context-vs-set-shader-resources+ :void :uint32 2 :uint32 2 :pointer pointers)
      (com:com-call context +context-ps-set-shader+ :void
                    :pointer (rect-pipeline:pipeline-pixel-shader pipeline) :pointer (cffi:null-pointer)
                    :uint32 0)
      ;; The glyph and image textures, t0 and t1, and their samplers.
      (setf (cffi:mem-aref pointers :pointer 0) (renderer-glyph-view renderer)
            (cffi:mem-aref pointers :pointer 1) (image-atlas:image-atlas-view images))
      (com:com-call context +context-ps-set-shader-resources+ :void :uint32 0 :uint32 2 :pointer pointers)
      (setf (cffi:mem-aref pointers :pointer 0) (rect-pipeline:pipeline-nearest-sampler pipeline)
            (cffi:mem-aref pointers :pointer 1) (rect-pipeline:pipeline-smooth-sampler pipeline))
      (com:com-call context +context-ps-set-samplers+ :void :uint32 0 :uint32 2 :pointer pointers)
      (com:com-call context +context-om-set-blend-state+ :void
                    :pointer (rect-pipeline:pipeline-blend-state pipeline) :pointer (cffi:null-pointer)
                    :uint32 #xFFFFFFFF)
      (com:com-call context +context-rs-set-state+ :void
                    :pointer (rect-pipeline:pipeline-rasterizer-state pipeline)))))

(defun render-display-list (renderer display-list view pixel-width pixel-height width height scale
                            &key (clear-color '(0 0 0 1)))
  "Draw DISPLAY-LIST into the render target VIEW, PIXEL-WIDTH by PIXEL-HEIGHT pixels, cleared first to
CLEAR-COLOR (red, green, blue and alpha, 0 to 1). WIDTH and HEIGHT are the size of the drawing area
in points and SCALE the pixels a point. Call on the windows' thread."
  (declare (type renderer renderer))
  (let* ((device (renderer-device renderer))
         (context (device:device-context device))
         (width (float width 1f0))
         (height (float height 1f0))
         (scale (float scale 1f0)))
    (destructuring-bind (red green blue alpha) clear-color
      (device:begin-pass device view pixel-width pixel-height red green blue alpha))
    (let ((count (copy-instances renderer display-list width height scale))
          (runs (renderer-runs renderer)))
      (unless (zerop count)
        (set-state renderer width height scale)
        (cond
          ((not (instances:runs-clipped runs))
           (set-scissor context 0 0 pixel-width pixel-height)
           (com:com-call context +context-draw-instanced+ :void
                         :uint32 4 :uint32 count :uint32 0 :uint32 0))
          (t
           ;; A stretch at a time, each clipped to its scissor rectangle; one clipped to nothing is
           ;; not drawn.
           (dotimes (run (instances:runs-count runs))
             (multiple-value-bind (x y w h) (instances:run-scissor runs run)
               (when (and (plusp w) (plusp h))
                 (set-scissor context x y w h)
                 (com:com-call context +context-draw-instanced+ :void
                               :uint32 4 :uint32 (instances:run-length runs run)
                               :uint32 0 :uint32 (instances:run-first runs run)))))))))
    nil))
