(defpackage #:almighty-bolt/render/metal/rect-pipeline
  (:use #:cl)
  (:local-nicknames (#:objc #:almighty-bolt/platform/macos/objc)
                    (#:device #:almighty-bolt/render/metal/device)
                    (#:metal-shader #:almighty-bolt/render/metal-shader)
                    (#:clock #:almighty-bolt/clock))
  (:export #:make-rect-pipeline))

(in-package #:almighty-bolt/render/metal/rect-pipeline)

;;; The pipeline that draws rectangles, rounded rectangles, glyphs and images. Every
;;; command is one instance of a four-vertex strip. For a shape the vertex shader
;;; places the quad one pixel larger than the shape all round and the fragment
;;; shader covers the shape by its signed distance, so that edges and corners are
;;; antialiased and a plain rectangle is a rounded one with radius zero. For a
;;; glyph the quad is its bitmap, and the fragment shader reads the coverage from
;;; the glyph atlas; for an image the quad is where it is drawn, and the colour is
;;; read from the image atlas. Colours are premultiplied by coverage and blended with
;;; "source over". The instances are as src/render/instances.lisp writes them.

(defconstant +blend-one+ 1)
(defconstant +blend-one-minus-source-alpha+ 5)

(defun make-rect-pipeline (device pixel-format)
  "Compile the shaders and make the pipeline state for drawing into textures of
PIXEL-FORMAT. Returns the state and, for measuring, the nanoseconds the shader
compiler and the pipeline took, as three values."
  (let* ((start (clock:now-ns))
         (library (device:compile-library device metal-shader:+shader-source+))
         (compiled (clock:now-ns))
         (vertex (device:make-function library "rect_vertex"))
         (fragment (device:make-function library "rect_fragment"))
         (descriptor (objc:msg-send :id (objc:msg-send :id (objc:objc-class "MTLRenderPipelineDescriptor")
                                                       "alloc")
                                    "init"))
         (attachment (objc:msg-send :id (objc:msg-send :id descriptor "colorAttachments")
                                    "objectAtIndexedSubscript:" (:ulong 0))))
    (objc:msg-send :void descriptor "setVertexFunction:" (:id vertex))
    (objc:msg-send :void descriptor "setFragmentFunction:" (:id fragment))
    (objc:msg-send :void attachment "setPixelFormat:" (:ulong pixel-format))
    (objc:msg-send :void attachment "setBlendingEnabled:" (:bool t))
    (objc:msg-send :void attachment "setSourceRGBBlendFactor:" (:ulong +blend-one+))
    (objc:msg-send :void attachment "setDestinationRGBBlendFactor:"
                   (:ulong +blend-one-minus-source-alpha+))
    (objc:msg-send :void attachment "setSourceAlphaBlendFactor:" (:ulong +blend-one+))
    (objc:msg-send :void attachment "setDestinationAlphaBlendFactor:"
                   (:ulong +blend-one-minus-source-alpha+))
    (let ((state (device:make-pipeline-state device descriptor)))
      (values state (- compiled start) (- (clock:now-ns) compiled)))))
