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
           #:wait-for-last-frame
           #:last-frame-gpu-ns))

(in-package #:almighty-bolt/render/metal/renderer)

;;; Draws a display list with Metal. A frame copies the commands into a shared
;;; buffer, encodes one instanced draw for all of them (or, if the list clips, one for
;;; each stretch of commands that has the same clip, in order, each with a scissor
;;; rectangle), and commits. At most one
;;; frame is in flight: a frame first waits for the one before it, which has
;;; usually finished long ago. (The wait exists because one instance buffer is
;;; reused. Several in flight would need several buffers and a way to know
;;; when each is free again. A completion handler, which is an Objective-C
;;; block, is the usual way; waiting on the command buffer that last used each
;;; buffer should also work. Neither is built or tried yet.)

(defstruct (renderer (:constructor %make-renderer))
  (device 0 :type (unsigned-byte 64))
  (queue 0 :type (unsigned-byte 64))
  (pipeline 0 :type (unsigned-byte 64))
  (buffer 0 :type (unsigned-byte 64))
  (contents 0 :type (unsigned-byte 64))
  (capacity 0 :type fixnum :read-only t)
  (atlas nil :read-only t)
  (images nil :read-only t)
  (last-command-buffer 0 :type (unsigned-byte 64))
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
    (let ((buffer (objc:msg-send :id device "newBufferWithLength:options:"
                                 (:ulong (* capacity instances:+instance-bytes+)) (:ulong 0))))
      (%make-renderer :device device
                      :queue (device:make-command-queue device)
                      :pipeline pipeline
                      :buffer buffer
                      :contents (objc:msg-send :id buffer "contents")
                      :capacity capacity
                      :atlas (atlas:make-glyph-atlas device :scale scale :width atlas-size :height atlas-size)
                      :images (image-atlas:make-image-atlas device :size image-atlas-size)
                      :shader-compile-ns compile-ns
                      :pipeline-ns pipeline-ns))))

(defun wait-for-last-frame (renderer)
  "Block until the GPU has finished the last frame that RENDERER committed."
  (let ((previous (renderer-last-command-buffer renderer)))
    (unless (zerop previous)
      (objc:msg-send :void previous "waitUntilCompleted"))))

(defun last-frame-gpu-ns (renderer)
  "Nanoseconds the GPU took for the last frame, once it has finished."
  (let ((buffer (renderer-last-command-buffer renderer)))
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

(defun render-display-list (renderer display-list pass drawable width height scale)
  "Draw DISPLAY-LIST with the render pass descriptor PASS (a window's current one,
or an off-screen target's), then present DRAWABLE unless it is zero. WIDTH and
HEIGHT are the size of the drawing area in points and SCALE the pixels per point.
Returns the command buffer. Must run inside an autorelease pool."
  (declare (type renderer renderer))
  (wait-for-last-frame renderer)
  (let* ((count (instances:copy-commands (renderer-runs renderer) display-list
                                         (sb-sys:int-sap (renderer-contents renderer))
                                         (renderer-capacity renderer)
                                         (float width 1f0) (float height 1f0) (float scale 1f0)))
         (buffer (objc:msg-send :id (renderer-queue renderer) "commandBuffer"))
         (encoder (objc:msg-send :id buffer "renderCommandEncoderWithDescriptor:" (:id pass))))
    (objc:msg-send :void encoder "setRenderPipelineState:" (:id (renderer-pipeline renderer)))
    (objc:msg-send :void encoder "setVertexBuffer:offset:atIndex:"
                   (:id (renderer-buffer renderer)) (:ulong 0) (:ulong 0))
    ;; The glyph atlas: where each glyph lies in the texture, and the texture.
    (objc:msg-send :void encoder "setVertexBuffer:offset:atIndex:"
                   (:id (atlas:glyph-atlas-uv-buffer (renderer-atlas renderer))) (:ulong 0) (:ulong 2))
    (objc:msg-send :void encoder "setFragmentTexture:atIndex:"
                   (:id (atlas:glyph-atlas-texture (renderer-atlas renderer))) (:ulong 0))
    ;; The image atlas, the same way.
    (objc:msg-send :void encoder "setVertexBuffer:offset:atIndex:"
                   (:id (image-atlas:image-atlas-uv-buffer (renderer-images renderer))) (:ulong 0) (:ulong 3))
    (objc:msg-send :void encoder "setFragmentTexture:atIndex:"
                   (:id (image-atlas:image-atlas-texture (renderer-images renderer))) (:ulong 1))
    ;; The frame constants: the size in points, the scale, and a pad word. Four
    ;; floats are 16 bytes, which Metal takes as bytes in the command.
    (sb-alien:with-alien ((constants (array sb-alien:single-float 4)))
      (setf (sb-alien:deref constants 0) (float width 1f0)
            (sb-alien:deref constants 1) (float height 1f0)
            (sb-alien:deref constants 2) (float scale 1f0)
            (sb-alien:deref constants 3) 0f0)
      (objc:msg-send :void encoder "setVertexBytes:length:atIndex:"
                     (:pointer (sb-sys:sap-int (sb-alien:alien-sap constants)))
                     (:ulong 16) (:ulong 1)))
    (cond
      ((zerop count))
      ((not (instances:runs-clipped (renderer-runs renderer)))
       ;; A strip of four vertices (a quad) for each of COUNT instances.
       (objc:msg-send :void encoder "drawPrimitives:vertexStart:vertexCount:instanceCount:"
                      (:ulong 4) (:ulong 0) (:ulong 4) (:ulong count)))
      (t
       ;; The same, a stretch at a time, each clipped to its scissor rectangle. A stretch
       ;; that is clipped to nothing is not drawn.
       (let ((runs (renderer-runs renderer)))
         (dotimes (run (instances:runs-count runs))
           (multiple-value-bind (x y w h) (instances:run-scissor runs run)
             (when (and (plusp w) (plusp h))
               (set-scissor encoder x y w h)
               (objc:msg-send :void encoder
                              "drawPrimitives:vertexStart:vertexCount:instanceCount:baseInstance:"
                              (:ulong 4) (:ulong 0) (:ulong 4)
                              (:ulong (instances:run-length runs run))
                              (:ulong (instances:run-first runs run)))))))))
    (objc:msg-send :void encoder "endEncoding")
    (unless (zerop drawable)
      (objc:msg-send :void buffer "presentDrawable:" (:id drawable)))
    (objc:msg-send :void buffer "commit")
    ;; Keep the command buffer to wait on at the next frame.
    (objc:msg-send :id buffer "retain")
    (let ((previous (renderer-last-command-buffer renderer)))
      (unless (zerop previous)
        (objc:release previous)))
    (setf (renderer-last-command-buffer renderer) buffer)
    buffer))
