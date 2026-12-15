(defpackage #:almighty-bolt/render/metal/renderer
  (:use #:cl)
  (:local-nicknames (#:objc #:almighty-bolt/platform/macos/objc)
                    (#:device #:almighty-bolt/render/metal/device)
                    (#:rect-pipeline #:almighty-bolt/render/metal/rect-pipeline)
                    (#:atlas #:almighty-bolt/render/metal/glyph-atlas)
                    (#:image-atlas #:almighty-bolt/render/metal/image-atlas)
                    (#:instances #:almighty-bolt/render/instances)
                    (#:dl #:almighty-bolt/display-list))
  (:export #:renderer
           #:make-renderer
           #:renderer-capacity
           #:renderer-atlas
           #:renderer-images
           #:renderer-shader-compile-ns
           #:renderer-pipeline-ns
           #:render-display-list
           #:wait-for-next-slot
           #:wait-for-last-frame
           #:wait-for-all-frames
           #:last-frame-gpu-ns))

(in-package #:almighty-bolt/render/metal/renderer)

;;; Draws a display list with Metal. A frame copies the commands into one of three
;;; shared instance buffers (a ring of +FRAMES-IN-FLIGHT+ slots), encodes one instanced
;;; draw (or, if the list clips, one per stretch with its scissor rectangle), and commits.
;;; Before reusing a slot, the frame waits only on the command buffer that last used that
;;; slot (+FRAMES-IN-FLIGHT+ frames ago), so continuous frames rarely stall on the GPU.

(defconstant +frames-in-flight+ 3)

(defstruct (renderer (:constructor %make-renderer))
  (device 0 :type (unsigned-byte 64))
  (queue 0 :type (unsigned-byte 64))
  (pipeline 0 :type (unsigned-byte 64))
  (buffers nil :type (simple-array (unsigned-byte 64) (*)) :read-only t)
  (contents nil :type (simple-array (unsigned-byte 64) (*)) :read-only t)
  (command-buffers nil :type (simple-array (unsigned-byte 64) (*)) :read-only t)
  (slot 0 :type fixnum)
  (last-slot -1 :type fixnum)
  (slot-ready-p nil :type boolean)
  ;; The command buffer most recently confirmed finished, for LAST-FRAME-GPU-NS.
  (completed-command-buffer 0 :type (unsigned-byte 64))
  (capacity 0 :type fixnum :read-only t)
  (atlas nil :read-only t)
  (images nil :read-only t)
  (shader-compile-ns 0 :type fixnum :read-only t)
  (pipeline-ns 0 :type fixnum :read-only t)
  ;; The stretches of instances that share a clip, from the last frame copied.
  (runs (instances:make-runs) :read-only t))

(defun make-renderer (device pixel-format &key (capacity 65536) (scale 2) (atlas-size 1024)
                                              (image-atlas-size 2048))
  "A renderer on DEVICE for targets of PIXEL-FORMAT that draws up to CAPACITY
commands a frame. Compiles the shaders, which takes a few milliseconds. Its glyph
atlas is ATLAS-SIZE pixels square, rasterized at SCALE pixels a point, which is the scale that
text must be drawn at; its image atlas is IMAGE-ATLAS-SIZE pixels square."
  (multiple-value-bind (pipeline compile-ns pipeline-ns)
      (rect-pipeline:make-rect-pipeline device pixel-format)
    (let ((buffers (make-array +frames-in-flight+ :element-type '(unsigned-byte 64) :initial-element 0))
          (contents (make-array +frames-in-flight+ :element-type '(unsigned-byte 64) :initial-element 0))
          (command-buffers (make-array +frames-in-flight+ :element-type '(unsigned-byte 64) :initial-element 0))
          (byte-size (* capacity instances:+instance-bytes+)))
      (dotimes (i +frames-in-flight+)
        (let ((buffer (objc:msg-send :id device "newBufferWithLength:options:"
                                     (:ulong byte-size) (:ulong 0))))
          (setf (aref buffers i) buffer
                (aref contents i) (objc:msg-send :id buffer "contents"))))
      (%make-renderer :device device
                      :queue (device:make-command-queue device)
                      :pipeline pipeline
                      :buffers buffers
                      :contents contents
                      :command-buffers command-buffers
                      :capacity capacity
                      :atlas (atlas:make-glyph-atlas device :scale scale :width atlas-size :height atlas-size)
                      :images (image-atlas:make-image-atlas device :size image-atlas-size)
                      :shader-compile-ns compile-ns
                      :pipeline-ns pipeline-ns))))

(defun wait-for-next-slot (renderer)
  "Block until the GPU has finished using the next instance-buffer slot in the ring."
  (declare (type renderer renderer))
  (unless (renderer-slot-ready-p renderer)
    (let* ((slot (renderer-slot renderer))
           (previous (aref (renderer-command-buffers renderer) slot)))
      (unless (zerop previous)
        (objc:msg-send :void previous "waitUntilCompleted")
        (setf (renderer-completed-command-buffer renderer) previous))
      (setf (renderer-slot-ready-p renderer) t))))

(defun wait-for-last-frame (renderer)
  "Block until the GPU has finished the most recent frame that RENDERER committed."
  (declare (type renderer renderer))
  (let ((last (renderer-last-slot renderer)))
    (when (>= last 0)
      (let ((previous (aref (renderer-command-buffers renderer) last)))
        (unless (zerop previous)
          (objc:msg-send :void previous "waitUntilCompleted")
          (setf (renderer-completed-command-buffer renderer) previous))))))

(defun wait-for-all-frames (renderer)
  "Block until the GPU has finished every in-flight frame (before clearing shared atlases)."
  (declare (type renderer renderer))
  (let ((cbs (renderer-command-buffers renderer)))
    (dotimes (i +frames-in-flight+)
      (let ((cb (aref cbs i)))
        (unless (zerop cb)
          (objc:msg-send :void cb "waitUntilCompleted"))))))

(defun last-frame-gpu-ns (renderer)
  "Nanoseconds the GPU took for the most recently completed frame."
  (let ((buffer (renderer-completed-command-buffer renderer)))
    (if (zerop buffer)
        0
        (values (round (* 1d9 (- (the double-float (objc:msg-send :double buffer "GPUEndTime"))
                                 (the double-float (objc:msg-send :double buffer "GPUStartTime")))))))))

(defun set-scissor (encoder x y width height)
  "Clip what ENCODER draws next to the pixels from X, Y, WIDTH by HEIGHT. The rectangle is
four words and so is passed by address, as the region of the pixel read-back is."
  (sb-alien:with-alien ((rectangle (array sb-alien:unsigned-long 4)))
    (setf (sb-alien:deref rectangle 0) x
          (sb-alien:deref rectangle 1) y
          (sb-alien:deref rectangle 2) width
          (sb-alien:deref rectangle 3) height)
    (objc:msg-send :void encoder "setScissorRect:"
                   (:pointer (sb-sys:sap-int (sb-alien:alien-sap rectangle))))))

(defun set-pass-clear-color (pass color)
  "Set the first colour attachment of render pass descriptor PASS to packed RGBA word COLOR."
  (declare (type (unsigned-byte 32) color))
  (let ((attachment (objc:msg-send :id (objc:msg-send :id pass "colorAttachments")
                                   "objectAtIndexedSubscript:" (:ulong 0))))
    (objc:msg-send :void attachment "setClearColor:"
                   (:color (/ (ldb (byte 8 24) color) 255d0)
                           (/ (ldb (byte 8 16) color) 255d0)
                           (/ (ldb (byte 8 8) color) 255d0)
                           (/ (ldb (byte 8 0) color) 255d0)))))

(defun render-display-list (renderer display-list pass drawable width height scale)
  "Draw DISPLAY-LIST with the render pass descriptor PASS (a window's current one,
or an off-screen target's), then present DRAWABLE unless it is zero. WIDTH and
HEIGHT are the size of the drawing area in points and SCALE the pixels per point.
Returns the command buffer. Must run inside an autorelease pool."
  (declare (type renderer renderer))
  (wait-for-next-slot renderer)
  (let* ((slot (renderer-slot renderer))
         (runs (renderer-runs renderer))
         (count (instances:copy-commands runs display-list
                                         (sb-sys:int-sap (aref (renderer-contents renderer) slot))
                                         (renderer-capacity renderer)
                                         (float width 1f0) (float height 1f0) (float scale 1f0)
                                         :lift-background (not (zerop drawable)))))
    (when (instances:runs-clear-color-p runs)
      (set-pass-clear-color pass (instances:runs-clear-color runs)))
    (let* ((buffer (objc:msg-send :id (renderer-queue renderer) "commandBuffer"))
           (encoder (objc:msg-send :id buffer "renderCommandEncoderWithDescriptor:" (:id pass)))
           (images (renderer-images renderer)))
      (objc:msg-send :void encoder "setRenderPipelineState:" (:id (renderer-pipeline renderer)))
      (objc:msg-send :void encoder "setVertexBuffer:offset:atIndex:"
                     (:id (aref (renderer-buffers renderer) slot)) (:ulong 0) (:ulong 0))
      ;; The glyph atlas: where each glyph lies in the texture, and the texture.
      (objc:msg-send :void encoder "setVertexBuffer:offset:atIndex:"
                     (:id (atlas:glyph-atlas-uv-buffer (renderer-atlas renderer))) (:ulong 0) (:ulong 2))
      (objc:msg-send :void encoder "setFragmentTexture:atIndex:"
                     (:id (atlas:glyph-atlas-texture (renderer-atlas renderer))) (:ulong 0))
      ;; The image atlas, the same way.
      (objc:msg-send :void encoder "setVertexBuffer:offset:atIndex:"
                     (:id (image-atlas:image-atlas-uv-buffer images)) (:ulong 0) (:ulong 3))
      (objc:msg-send :void encoder "setFragmentTexture:atIndex:"
                     (:id (image-atlas:image-atlas-texture images)) (:ulong 1))
      ;; The frame constants: the size in points, the scale, and 1/image-atlas-size.
      (sb-alien:with-alien ((constants (array sb-alien:single-float 4)))
        (setf (sb-alien:deref constants 0) (float width 1f0)
              (sb-alien:deref constants 1) (float height 1f0)
              (sb-alien:deref constants 2) (float scale 1f0)
              (sb-alien:deref constants 3) (/ 1f0 (float (image-atlas:image-atlas-size images) 1f0)))
        (objc:msg-send :void encoder "setVertexBytes:length:atIndex:"
                       (:pointer (sb-sys:sap-int (sb-alien:alien-sap constants)))
                       (:ulong 16) (:ulong 1)))
      (cond
        ((zerop count))
        ((not (instances:runs-clipped runs))
         ;; A strip of four vertices (a quad) for each of COUNT instances.
         (objc:msg-send :void encoder "drawPrimitives:vertexStart:vertexCount:instanceCount:"
                        (:ulong 4) (:ulong 0) (:ulong 4) (:ulong count)))
        (t
         ;; The same, a stretch at a time, each clipped to its scissor rectangle. A stretch
         ;; that is clipped to nothing is not drawn.
         (dotimes (run (instances:runs-count runs))
           (multiple-value-bind (x y w h) (instances:run-scissor runs run)
             (when (and (plusp w) (plusp h))
               (set-scissor encoder x y w h)
               (objc:msg-send :void encoder
                              "drawPrimitives:vertexStart:vertexCount:instanceCount:baseInstance:"
                              (:ulong 4) (:ulong 0) (:ulong 4)
                              (:ulong (instances:run-length runs run))
                              (:ulong (instances:run-first runs run))))))))
      (objc:msg-send :void encoder "endEncoding")
      (unless (zerop drawable)
        (objc:msg-send :void buffer "presentDrawable:" (:id drawable)))
      (objc:msg-send :void buffer "commit")
      ;; Keep the command buffer in this slot to wait on when the ring wraps around.
      (objc:msg-send :id buffer "retain")
      (let* ((cbs (renderer-command-buffers renderer))
             (previous (aref cbs slot)))
        (when (= previous (renderer-completed-command-buffer renderer))
          (setf (renderer-completed-command-buffer renderer) 0))
        (unless (zerop previous)
          (objc:release previous))
        (setf (aref cbs slot) buffer))
      (setf (renderer-last-slot renderer) slot
            (renderer-slot renderer) (mod (1+ slot) +frames-in-flight+)
            (renderer-slot-ready-p renderer) nil)
      buffer)))
