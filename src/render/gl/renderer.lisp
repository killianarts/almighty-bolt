(defpackage #:almighty-bolt/render/gl/renderer
  (:use #:cl)
  (:local-nicknames (#:device #:almighty-bolt/render/gl/device)
                    (#:rect-pipeline #:almighty-bolt/render/gl/rect-pipeline)
                    (#:image-atlas #:almighty-bolt/render/gl/image-atlas)
                    (#:atlas #:almighty-bolt/render/gl/glyph-atlas)
                    (#:instances #:almighty-bolt/render/instances)
                    (#:dl #:almighty-bolt/display-list))
  (:export #:renderer
           #:make-renderer
           #:release-renderer
           #:set-renderer-scale
           #:renderer-device
           #:renderer-capacity
           #:renderer-atlas
           #:renderer-images
           #:renderer-shader-compile-ns
           #:renderer-pipeline-ns
           #:render-display-list
           #:wait-for-last-frame
           #:last-frame-gpu-ns))

(in-package #:almighty-bolt/render/gl/renderer)

;;; Draws a display list with OpenGL, as the Metal renderer does (src/render/metal/renderer.lisp): the
;;; commands are written into a buffer as instances (src/render/instances.lisp), and drawn as one
;;; instanced draw of a four-vertex strip, or, if the list clips, one for each stretch of commands
;;; that has the same clip, in order, each with its scissor rectangle. The instances are written to
;;; memory of the renderer's own and uploaded to the start of a buffer that stays its full size,
;;; whose old contents are given up first (see DEVICE:REFILL-BUFFER). (Writing into the mapped
;;; buffer would save a copy and cost an allocation a frame, for the pointer to it.) OpenGL 3.3 cannot
;;; start a draw at an instance, so each stretch points the vertex attributes at where it starts in
;;; the buffer.

(defconstant +gl-float+ #x1406)
(defconstant +gl-unsigned-int+ #x1405)
(defconstant +gl-triangle-strip+ 5)
(defconstant +gl-blend+ #x0BE2)
(defconstant +gl-depth-test+ #x0B71)
(defconstant +gl-cull-face+ #x0B44)
(defconstant +gl-scissor-test+ #x0C11)
(defconstant +gl-one+ 1)
(defconstant +gl-one-minus-src-alpha+ #x303)

(defstruct (renderer (:constructor %make-renderer))
  (device nil :read-only t)
  (pipeline nil :read-only t)
  (vertex-array 0 :type fixnum :read-only t)
  (instance-buffer 0 :type fixnum :read-only t)
  ;; CAPACITY instances in foreign memory, which the commands are written into.
  (staging nil :read-only t)
  (capacity 0 :type fixnum :read-only t)
  ;; Made again when a window's scale changes (SET-RENDERER-SCALE).
  (atlas nil)
  (images nil :read-only t)
  (runs (instances:make-runs) :read-only t)
  ;; A copy of the frame so far, which a backdrop blur reads, and the size it has; 0 until one is
  ;; drawn.
  (backdrop 0 :type fixnum)
  (backdrop-width 0 :type fixnum)
  (backdrop-height 0 :type fixnum))

(defun renderer-shader-compile-ns (renderer)
  (rect-pipeline:pipeline-shader-compile-ns (renderer-pipeline renderer)))

(defun renderer-pipeline-ns (renderer)
  (rect-pipeline:pipeline-states-ns (renderer-pipeline renderer)))

(defun make-renderer (device &key (capacity 65536) (scale 2) (atlas-size 1024) (image-atlas-size 2048))
  "A renderer on DEVICE that draws up to CAPACITY commands a frame. Its glyph atlas is ATLAS-SIZE
pixels square, rasterized at SCALE pixels a point, which is the scale that text must be drawn at; its
image atlas is IMAGE-ATLAS-SIZE pixels square. Compiles the shaders, which takes a few milliseconds."
  (device:with-device (device)
    (let ((pipeline (rect-pipeline:make-pipeline device))
          (vertex-array (device:generate #'device:gl-gen-vertex-arrays))
          (buffer (device:make-buffer device:+gl-array-buffer+ (* capacity instances:+instance-bytes+)
                                     device:+gl-stream-draw+)))
      (device:gl-bind-vertex-array vertex-array)
      (dotimes (location 5)
        (device:gl-enable-vertex-attrib-array location)
        (device:gl-vertex-attrib-divisor location 1))
      (%make-renderer :device device
                      :pipeline pipeline
                      :vertex-array vertex-array
                      :instance-buffer buffer
                      :staging (cffi:foreign-alloc :uint8 :count (* capacity instances:+instance-bytes+))
                      :capacity capacity
                      :atlas (atlas:make-glyph-atlas device :scale scale :width atlas-size :height atlas-size)
                      :images (image-atlas:make-image-atlas device :size image-atlas-size)))))

(defun set-renderer-scale (renderer scale)
  "Make RENDERER's glyph atlas again, empty, to rasterize at SCALE pixels a point: a window has moved to
a screen of another scale. Drawing commands made before name glyphs that are gone."
  (let ((old (renderer-atlas renderer))
        (device (renderer-device renderer)))
    (device:with-device (device)
      (setf (renderer-atlas renderer)
            (atlas:make-glyph-atlas device :scale scale
                                           :width (atlas:glyph-atlas-width old)
                                           :height (atlas:glyph-atlas-height old)))
      (atlas:release-glyph-atlas old)))
  renderer)

(defun release-renderer (renderer)
  (device:with-device ((renderer-device renderer))
    (rect-pipeline:release-pipeline (renderer-pipeline renderer))
    (atlas:release-glyph-atlas (renderer-atlas renderer))
    (image-atlas:release-image-atlas (renderer-images renderer))
    (device:delete-names #'device:gl-delete-vertex-arrays (renderer-vertex-array renderer))
    (device:delete-buffer (renderer-instance-buffer renderer))
    (unless (zerop (renderer-backdrop renderer))
      (device:delete-texture (renderer-backdrop renderer)))
    (cffi:foreign-free (renderer-staging renderer)))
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
  (let* ((staging (renderer-staging renderer))
         (count (instances:copy-commands (renderer-runs renderer) display-list staging
                                         (renderer-capacity renderer) width height scale)))
    (unless (zerop count)
      (device:gl-bind-buffer device:+gl-array-buffer+ (renderer-instance-buffer renderer))
      (device:refill-buffer device:+gl-array-buffer+
                            (* (renderer-capacity renderer) instances:+instance-bytes+)
                            (* count instances:+instance-bytes+)
                            staging))
    count))

(defun point-attributes (first)
  "Point the vertex attributes at the instances from FIRST on, in the bound buffer."
  (let ((base (* first instances:+instance-bytes+))
        (stride instances:+instance-bytes+))
    (declare (type fixnum base))
    (device:gl-vertex-attrib-pointer 0 4 +gl-float+ 0 stride base)
    (device:gl-vertex-attrib-pointer 1 1 +gl-float+ 0 stride (+ base 16))
    (device:gl-vertex-attrib-ipointer 2 1 +gl-unsigned-int+ stride (+ base 20))
    (device:gl-vertex-attrib-ipointer 3 1 +gl-unsigned-int+ stride (+ base 24))
    (device:gl-vertex-attrib-pointer 4 1 +gl-float+ 0 stride (+ base 28))))

(defun bind (unit target texture)
  (device:gl-active-texture (+ device:+gl-texture0+ unit))
  (device:gl-bind-texture target texture)
  ;; The atlases make their textures on the first unit.
  (device:gl-active-texture device:+gl-texture0+))

(defun set-state (renderer width height scale)
  "Set the program, the frame's constants, the atlases and the blending."
  (let ((pipeline (renderer-pipeline renderer))
        (atlas (renderer-atlas renderer))
        (images (renderer-images renderer)))
    (device:gl-use-program (rect-pipeline:pipeline-program pipeline))
    (device:gl-uniform2f (rect-pipeline:pipeline-viewport-location pipeline) width height)
    (device:gl-uniform1f (rect-pipeline:pipeline-scale-location pipeline) scale)
    (device:gl-uniform1f (rect-pipeline:pipeline-image-inverse-location pipeline)
                         (/ 1f0 (float (image-atlas:image-atlas-size images) 1f0)))
    (bind 0 device:+gl-texture-2d+ (atlas:glyph-atlas-texture atlas))
    (bind 1 device:+gl-texture-2d+ (image-atlas:image-atlas-texture images))
    (bind 2 device:+gl-texture-2d+ (atlas:glyph-atlas-uv-texture atlas))
    (bind 3 device:+gl-texture-2d+ (image-atlas:image-atlas-uv-texture images))
    (device:gl-bind-vertex-array (renderer-vertex-array renderer))
    (device:gl-disable +gl-depth-test+)
    (device:gl-disable +gl-cull-face+)
    (device:gl-enable +gl-blend+)
    (device:gl-blend-func +gl-one+ +gl-one-minus-src-alpha+)))

(defun copy-backdrop (renderer width height)
  "Copy the WIDTH by HEIGHT frame drawn so far into the texture that a blur reads, on its unit."
  (device:gl-active-texture (+ device:+gl-texture0+ 4))
  (when (zerop (renderer-backdrop renderer))
    (setf (renderer-backdrop renderer) (device:make-backdrop-texture)))
  (let ((resize (not (and (= width (renderer-backdrop-width renderer))
                          (= height (renderer-backdrop-height renderer))))))
    (device:copy-to-backdrop (renderer-backdrop renderer) width height resize)
    (setf (renderer-backdrop-width renderer) width
          (renderer-backdrop-height renderer) height))
  (device:gl-active-texture device:+gl-texture0+))

(defun render-display-list (renderer display-list framebuffer pixel-width pixel-height width height scale
                            &key (clear-color '(0 0 0 1)))
  "Draw DISPLAY-LIST into FRAMEBUFFER (an off-screen target's, or a window's), PIXEL-WIDTH by
PIXEL-HEIGHT pixels, cleared first to CLEAR-COLOR (red, green, blue and alpha, 0 to 1). WIDTH and
HEIGHT are the size of the drawing area in points and SCALE the pixels a point."
  (declare (type renderer renderer))
  (let ((width (float width 1f0))
        (height (float height 1f0))
        (scale (float scale 1f0)))
    (device:with-device ((renderer-device renderer))
      (destructuring-bind (red green blue alpha) clear-color
        (device:begin-pass framebuffer pixel-width pixel-height red green blue alpha))
      (let ((count (copy-instances renderer display-list width height scale))
            (runs (renderer-runs renderer)))
        (unless (zerop count)
          (set-state renderer width height scale)
          (cond
            ((not (instances:runs-clipped runs))
             (point-attributes 0)
             (device:gl-draw-arrays-instanced +gl-triangle-strip+ 0 4 count))
            (t
             ;; A stretch at a time, each clipped to its scissor rectangle, whose y OpenGL counts
             ;; from the bottom; one clipped to nothing is not drawn.
             (device:gl-enable +gl-scissor-test+)
             (dotimes (run (instances:runs-count runs))
               (multiple-value-bind (x y w h) (instances:run-scissor runs run)
                 (when (and (plusp w) (plusp h))
                   (when (instances:run-backdrop-p runs run)
                     (copy-backdrop renderer pixel-width pixel-height))
                   (device:gl-scissor x (- pixel-height y h) w h)
                   (point-attributes (instances:run-first runs run))
                   (device:gl-draw-arrays-instanced +gl-triangle-strip+ 0 4
                                                    (instances:run-length runs run)))))))))
    nil)))
