(defpackage #:almighty-bolt/render/gl/rect-pipeline
  (:use #:cl)
  (:local-nicknames (#:device #:almighty-bolt/render/gl/device)
                    (#:glsl-shader #:almighty-bolt/render/glsl-shader)
                    (#:clock #:almighty-bolt/clock))
  (:export #:+vertex-source+
           #:+fragment-source+
           #:pipeline
           #:make-pipeline
           #:release-pipeline
           #:pipeline-program
           #:pipeline-viewport-location
           #:pipeline-scale-location
           #:pipeline-image-inverse-location
           #:pipeline-shader-compile-ns
           #:pipeline-states-ns))

(in-package #:almighty-bolt/render/gl/rect-pipeline)

;;; The pipeline that draws rectangles, rounded rectangles, strokes, shadows, glyphs and images, with
;;; the shader of glsl-shader.lisp.

(defparameter +vertex-source+ (glsl-shader:shader-source :vertex nil)
  "The GLSL source of the vertex shader of the rectangle, glyph and image pipeline.")

(defparameter +fragment-source+ (glsl-shader:shader-source :fragment nil)
  "The GLSL source of the fragment shader.")

(defconstant +gl-vertex-shader+ #x8B31)
(defconstant +gl-fragment-shader+ #x8B30)
(defconstant +gl-compile-status+ #x8B81)
(defconstant +gl-link-status+ #x8B82)

(defstruct (pipeline (:constructor %make-pipeline))
  (program 0 :read-only t)
  (viewport-location 0 :type fixnum :read-only t)
  (scale-location 0 :type fixnum :read-only t)
  (image-inverse-location 0 :type fixnum :read-only t)
  (shader-compile-ns 0 :read-only t)
  (states-ns 0 :read-only t))

(defun status (getter object name)
  (cffi:with-foreign-object (value :int)
    (funcall getter object name value)
    (cffi:mem-ref value :int)))

(defun info-log (getter object)
  (cffi:with-foreign-object (log :char 8192)
    (setf (cffi:mem-ref log :char) 0)
    (funcall getter object 8192 (cffi:null-pointer) log)
    (cffi:foreign-string-to-lisp log)))

(defun compile-shader (kind source)
  (let ((shader (device:gl-create-shader kind)))
    (cffi:with-foreign-string (text source :encoding :utf-8)
      (cffi:with-foreign-object (strings :pointer)
        (setf (cffi:mem-ref strings :pointer) text)
        (device:gl-shader-source shader 1 strings (cffi:null-pointer))))
    (device:gl-compile-shader shader)
    (when (zerop (status #'device:gl-get-shaderiv shader +gl-compile-status+))
      (error "A shader did not compile:~%~a" (info-log #'device:gl-get-shader-info-log shader)))
    shader))

(defun uniform (program name)
  (device:gl-get-uniform-location program name))

(defun make-pipeline (device)
  "Compile the shaders on DEVICE and link them into the program the renderer draws with."
  (device:with-device (device)
    (let* ((start (clock:now-ns))
           (vertex (compile-shader +gl-vertex-shader+ +vertex-source+))
           (fragment (compile-shader +gl-fragment-shader+ +fragment-source+))
           (compiled (clock:now-ns))
           (program (device:gl-create-program)))
      (device:gl-attach-shader program vertex)
      (device:gl-attach-shader program fragment)
      (device:gl-link-program program)
      (device:gl-delete-shader vertex)
      (device:gl-delete-shader fragment)
      (when (zerop (status #'device:gl-get-programiv program +gl-link-status+))
        (error "The shaders did not link:~%~a" (info-log #'device:gl-get-program-info-log program)))
      ;; The textures are always in the same units: the glyphs, the images, the boxes of each, and
      ;; the copy of the frame that a blur reads.
      (device:gl-use-program program)
      (loop :for name :in '("atlas" "images" "glyph_uvs" "image_uvs" "backdrop")
            :for unit :from 0
            :do (device:gl-uniform1i (uniform program name) unit))
      (%make-pipeline :program program
                      :viewport-location (uniform program "viewport")
                      :scale-location (uniform program "frame_scale")
                      :image-inverse-location (uniform program "image_inv_size")
                      :shader-compile-ns (- compiled start)
                      :states-ns (- (clock:now-ns) compiled)))))

(defun release-pipeline (pipeline)
  (device:gl-delete-program (pipeline-program pipeline))
  nil)
