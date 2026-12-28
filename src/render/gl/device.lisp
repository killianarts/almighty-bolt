(defpackage #:almighty-bolt/render/gl/device
  (:use #:cl)
  (:local-nicknames (#:glsl-shader #:almighty-bolt/render/glsl-shader)
                    (#:posix #:almighty-bolt/platform/linux/posix))
  (:export #:*debug-layer*
           #:*driver*
           #:device
           #:device-driver
           #:device-renderer-name
           #:device-debug-p
           #:device-debug-count
           #:make-device
           #:destroy-device
           #:window-surface
           #:make-window-surface
           #:destroy-window-surface
           #:with-window-surface
           #:swap-buffers
           #:default-device
           #:with-device
           #:report-debug-messages
           #:offscreen-target
           #:make-offscreen-target
           #:offscreen-target-framebuffer
           #:offscreen-target-width
           #:offscreen-target-height
           #:read-pixels
           #:release-offscreen-target
           #:begin-pass
           ;; textures and buffers, for the renderer and its atlases
           #:make-texture
           #:update-texture
           #:delete-texture
           #:make-backdrop-texture
           #:copy-to-backdrop
           #:make-buffer
           #:refill-buffer
           #:delete-buffer
           #:+table-width+
           #:make-table
           #:update-table
           #:generate
           #:delete-names
           ;; OpenGL
           #:define-gl
           #:gl-enable
           #:gl-disable
           #:gl-scissor
           #:gl-active-texture
           #:gl-bind-texture
           #:gl-bind-buffer
           #:gl-buffer-data
           #:gl-gen-vertex-arrays
           #:gl-bind-vertex-array
           #:gl-delete-vertex-arrays
           #:gl-enable-vertex-attrib-array
           #:gl-vertex-attrib-pointer
           #:gl-vertex-attrib-ipointer
           #:gl-vertex-attrib-divisor
           #:gl-draw-arrays-instanced
           #:gl-blend-func
           #:gl-create-shader
           #:gl-shader-source
           #:gl-compile-shader
           #:gl-get-shaderiv
           #:gl-get-shader-info-log
           #:gl-delete-shader
           #:gl-create-program
           #:gl-attach-shader
           #:gl-link-program
           #:gl-get-programiv
           #:gl-get-program-info-log
           #:gl-delete-program
           #:gl-use-program
           #:gl-get-uniform-location
           #:gl-uniform1i
           #:gl-uniform1f
           #:gl-uniform2f
           #:+gl-texture-2d+
           #:+gl-texture0+
           #:+gl-array-buffer+
           #:+gl-stream-draw+
           #:+gl-r8+
           #:+gl-red+
           #:+gl-rgba8+
           #:+gl-rgba+
           #:+gl-nearest+
           #:+gl-linear+))

(in-package #:almighty-bolt/render/gl/device)

;;; OpenGL 3.3 Core through EGL, as the Linux renderer draws with: one context for the process, and
;;; off-screen textures whose pixels can be read back, for screenshots and tests. No window system is
;;; needed for those: EGL gives a context with no surface (on a Mesa device, or surfaceless), and
;;; llvmpipe, Mesa's renderer in software, is on every desktop Linux, and gives the same pixels on
;;; every machine, as WARP does on Windows. The constants are the headers' (EGL 1.5, glcorearb.h),
;;; and every function of OpenGL is asked for with eglGetProcAddress.
;;;
;;; A context is current on one thread at a time, so everything that calls OpenGL does it in
;;; WITH-DEVICE, which makes the context current on the calling thread and lets it go after. It is
;;; let go every time, not kept for the next: while one thread holds a context EGL refuses it to any
;;; other (EGL_BAD_ACCESS), and only the holder can let it go. Letting go flushes what is queued, as
;;; showing a frame does anyway: on llvmpipe a frame that was finished each time took as long with
;;; the context held as with it let go. A GPU's driver has not been measured.

(cffi:define-foreign-library egl (:unix "libEGL.so.1"))
(cffi:use-foreign-library egl)

;;; --- EGL ---

(defconstant +egl-platform-surfaceless-mesa+ #x31DD)
(defconstant +egl-platform-device-ext+ #x313F)
(defconstant +egl-platform-wayland-khr+ #x31D8)
(defconstant +egl-surface-type+ #x3033)
(defconstant +egl-window-bit+ 4)
(defconstant +egl-renderable-type+ #x3040)
(defconstant +egl-opengl-bit+ 8)
(defconstant +egl-red-size+ #x3024)
(defconstant +egl-green-size+ #x3023)
(defconstant +egl-blue-size+ #x3022)
(defconstant +egl-alpha-size+ #x3021)
(defconstant +egl-opengl-api+ #x30A2)
(defconstant +egl-extensions+ #x3055)
(defconstant +egl-none+ #x3038)
(defconstant +egl-context-major-version+ #x3098)
(defconstant +egl-context-minor-version+ #x30FB)
(defconstant +egl-context-opengl-profile-mask+ #x30FD)
(defconstant +egl-context-opengl-core-profile-bit+ 1)
(defconstant +egl-context-opengl-debug+ #x31B0)

(cffi:defcfun ("eglGetProcAddress" egl-get-proc-address) :pointer (name :string))
(cffi:defcfun ("eglGetError" egl-get-error) :int)
(cffi:defcfun ("eglGetPlatformDisplay" egl-get-platform-display) :pointer
  (platform :uint) (native :pointer) (attributes :pointer))
(cffi:defcfun ("eglInitialize" egl-initialize) :uint (display :pointer) (major :pointer) (minor :pointer))
(cffi:defcfun ("eglBindAPI" egl-bind-api) :uint (api :uint))
(cffi:defcfun ("eglCreateContext" egl-create-context) :pointer
  (display :pointer) (config :pointer) (share :pointer) (attributes :pointer))
(cffi:defcfun ("eglMakeCurrent" egl-make-current) :uint
  (display :pointer) (draw :pointer) (read :pointer) (context :pointer))
(cffi:defcfun ("eglChooseConfig" egl-choose-config) :uint
  (display :pointer) (attributes :pointer) (configs :pointer) (size :int) (count :pointer))
(cffi:defcfun ("eglGetConfigAttrib" egl-get-config-attribute) :uint
  (display :pointer) (config :pointer) (attribute :int) (value :pointer))
(cffi:defcfun ("eglCreatePlatformWindowSurface" egl-create-window-surface) :pointer
  (display :pointer) (config :pointer) (window :pointer) (attributes :pointer))
(cffi:defcfun ("eglDestroySurface" egl-destroy-surface) :uint (display :pointer) (surface :pointer))
(cffi:defcfun ("eglSwapBuffers" egl-swap-buffers) :uint (display :pointer) (surface :pointer))
(cffi:defcfun ("eglSwapInterval" egl-swap-interval) :uint (display :pointer) (interval :int))
(cffi:defcfun ("eglDestroyContext" egl-destroy-context) :uint (display :pointer) (context :pointer))
(cffi:defcfun ("eglTerminate" egl-terminate) :uint (display :pointer))

;;; --- OpenGL ---

(defvar *gl-functions* '()
  "The cell of each OpenGL function defined: its address, once it has been asked for.")

(defun forget-addresses ()
  (dolist (cell *gl-functions*)
    (setf (car cell) nil)))

(pushnew 'forget-addresses sb-ext:*save-hooks*)

(defun resolve (cell name)
  (let ((address (egl-get-proc-address name)))
    (when (cffi:null-pointer-p address)
      (error "This OpenGL has no ~a." name))
    (setf (car cell) address)))

(defmacro define-gl ((name c-name) result &rest arguments)
  "Define NAME to call the OpenGL function C-NAME, whose ARGUMENTS are lists of a name and a CFFI
type."
  (let ((cell (intern (format nil "*~a-ADDRESS*" name))))
    `(progn
       (defvar ,cell (let ((cell (list nil)))
                       (push cell *gl-functions*)
                       cell))
       (declaim (inline ,name))
       (defun ,name ,(mapcar #'first arguments)
         (cffi:foreign-funcall-pointer (or (car ,cell) (resolve ,cell ,c-name)) ()
                                       ,@(loop :for (argument type) :in arguments
                                               :append (list type argument))
                                       ,result)))))

(define-gl (gl-get-string "glGetString") :pointer (name :uint))
(define-gl (gl-get-stringi "glGetStringi") :pointer (name :uint) (index :uint))
(define-gl (gl-get-integerv "glGetIntegerv") :void (name :uint) (value :pointer))
(define-gl (gl-get-error "glGetError") :uint)
(define-gl (gl-enable "glEnable") :void (capability :uint))
(define-gl (gl-disable "glDisable") :void (capability :uint))
(define-gl (gl-viewport "glViewport") :void (x :int) (y :int) (width :int) (height :int))
(define-gl (gl-scissor "glScissor") :void (x :int) (y :int) (width :int) (height :int))
(define-gl (gl-clear-color "glClearColor") :void (red :float) (green :float) (blue :float) (alpha :float))
(define-gl (gl-clear "glClear") :void (mask :uint))
(define-gl (gl-blend-func "glBlendFunc") :void (source :uint) (destination :uint))
(define-gl (gl-gen-framebuffers "glGenFramebuffers") :void (count :int) (names :pointer))
(define-gl (gl-bind-framebuffer "glBindFramebuffer") :void (target :uint) (framebuffer :uint))
(define-gl (gl-draw-buffer "glDrawBuffer") :void (buffer :uint))
(define-gl (gl-framebuffer-texture-2d "glFramebufferTexture2D") :void
  (target :uint) (attachment :uint) (texture-target :uint) (texture :uint) (level :int))
(define-gl (gl-check-framebuffer-status "glCheckFramebufferStatus") :uint (target :uint))
(define-gl (gl-delete-framebuffers "glDeleteFramebuffers") :void (count :int) (names :pointer))
(define-gl (gl-gen-textures "glGenTextures") :void (count :int) (names :pointer))
(define-gl (gl-active-texture "glActiveTexture") :void (unit :uint))
(define-gl (gl-bind-texture "glBindTexture") :void (target :uint) (texture :uint))
(define-gl (gl-tex-image-2d "glTexImage2D") :void
  (target :uint) (level :int) (internal :int) (width :int) (height :int) (border :int) (format :uint)
  (type :uint) (pixels :pointer))
(define-gl (gl-tex-sub-image-2d "glTexSubImage2D") :void
  (target :uint) (level :int) (x :int) (y :int) (width :int) (height :int) (format :uint) (type :uint)
  (pixels :pointer))
(define-gl (gl-tex-parameteri "glTexParameteri") :void (target :uint) (name :uint) (value :int))
(define-gl (gl-delete-textures "glDeleteTextures") :void (count :int) (names :pointer))
(define-gl (gl-pixel-storei "glPixelStorei") :void (name :uint) (value :int))
(define-gl (gl-read-pixels "glReadPixels") :void
  (x :int) (y :int) (width :int) (height :int) (format :uint) (type :uint) (pixels :pointer))
(define-gl (gl-gen-buffers "glGenBuffers") :void (count :int) (names :pointer))
(define-gl (gl-bind-buffer "glBindBuffer") :void (target :uint) (buffer :uint))
(define-gl (gl-buffer-data "glBufferData") :void (target :uint) (size :long) (data :pointer) (usage :uint))
(define-gl (gl-buffer-sub-data "glBufferSubData") :void
  (target :uint) (offset :long) (size :long) (data :pointer))
(define-gl (gl-delete-buffers "glDeleteBuffers") :void (count :int) (names :pointer))
(define-gl (gl-gen-vertex-arrays "glGenVertexArrays") :void (count :int) (names :pointer))
(define-gl (gl-bind-vertex-array "glBindVertexArray") :void (array :uint))
(define-gl (gl-delete-vertex-arrays "glDeleteVertexArrays") :void (count :int) (names :pointer))
(define-gl (gl-enable-vertex-attrib-array "glEnableVertexAttribArray") :void (index :uint))
;; The offset into the bound buffer goes where a pointer would, as an integer, so that no pointer
;; object is made for it.
(define-gl (gl-vertex-attrib-pointer "glVertexAttribPointer") :void
  (index :uint) (size :int) (type :uint) (normalized :uint8) (stride :int) (offset :uintptr))
(define-gl (gl-vertex-attrib-ipointer "glVertexAttribIPointer") :void
  (index :uint) (size :int) (type :uint) (stride :int) (offset :uintptr))
(define-gl (gl-vertex-attrib-divisor "glVertexAttribDivisor") :void (index :uint) (divisor :uint))
(define-gl (gl-draw-arrays-instanced "glDrawArraysInstanced") :void
  (mode :uint) (first :int) (count :int) (instances :int))
(define-gl (gl-create-shader "glCreateShader") :uint (type :uint))
(define-gl (gl-shader-source "glShaderSource") :void (shader :uint) (count :int) (strings :pointer) (lengths :pointer))
(define-gl (gl-compile-shader "glCompileShader") :void (shader :uint))
(define-gl (gl-get-shaderiv "glGetShaderiv") :void (shader :uint) (name :uint) (value :pointer))
(define-gl (gl-get-shader-info-log "glGetShaderInfoLog") :void (shader :uint) (size :int) (length :pointer) (log :pointer))
(define-gl (gl-delete-shader "glDeleteShader") :void (shader :uint))
(define-gl (gl-create-program "glCreateProgram") :uint)
(define-gl (gl-attach-shader "glAttachShader") :void (program :uint) (shader :uint))
(define-gl (gl-link-program "glLinkProgram") :void (program :uint))
(define-gl (gl-get-programiv "glGetProgramiv") :void (program :uint) (name :uint) (value :pointer))
(define-gl (gl-get-program-info-log "glGetProgramInfoLog") :void (program :uint) (size :int) (length :pointer) (log :pointer))
(define-gl (gl-delete-program "glDeleteProgram") :void (program :uint))
(define-gl (gl-use-program "glUseProgram") :void (program :uint))
(define-gl (gl-get-uniform-location "glGetUniformLocation") :int (program :uint) (name :string))
(define-gl (gl-uniform1i "glUniform1i") :void (location :int) (value :int))
(define-gl (gl-uniform1f "glUniform1f") :void (location :int) (value :float))
(define-gl (gl-uniform2f "glUniform2f") :void (location :int) (x :float) (y :float))
(define-gl (gl-debug-message-control "glDebugMessageControl") :void
  (source :uint) (type :uint) (severity :uint) (count :int) (ids :pointer) (enabled :uint8))
(define-gl (gl-get-debug-message-log "glGetDebugMessageLog") :uint
  (count :uint) (size :int) (sources :pointer) (types :pointer) (ids :pointer) (severities :pointer)
  (lengths :pointer) (log :pointer))

(defconstant +gl-renderer+ #x1F01)
(defconstant +gl-extensions+ #x1F03)
(defconstant +gl-major-version+ #x821B)
(defconstant +gl-minor-version+ #x821C)
(defconstant +gl-num-extensions+ #x821D)
(defconstant +gl-texture-2d+ #x0DE1)
(defconstant +gl-texture0+ #x84C0)
(defconstant +gl-array-buffer+ #x8892)
(defconstant +gl-stream-draw+ #x88E0)
(defconstant +gl-r8+ #x8229)
(defconstant +gl-red+ #x1903)
(defconstant +gl-rgb8+ #x8051)
(defconstant +gl-rgba8+ #x8058)
(defconstant +gl-rgba+ #x1908)
(defconstant +gl-rgba32f+ #x8814)
(defconstant +gl-unsigned-byte+ #x1401)
(defconstant +gl-float+ #x1406)
(defconstant +gl-nearest+ #x2600)
(defconstant +gl-linear+ #x2601)
(defconstant +gl-linear-mipmap-linear+ #x2703)
(defconstant +gl-texture-mag-filter+ #x2800)
(defconstant +gl-texture-min-filter+ #x2801)
(defconstant +gl-texture-wrap-s+ #x2802)
(defconstant +gl-texture-wrap-t+ #x2803)
(defconstant +gl-texture-max-level+ #x813D)
(defconstant +gl-clamp-to-edge+ #x812F)
(defconstant +gl-unpack-alignment+ #x0CF5)
(defconstant +gl-framebuffer+ #x8D40)
(defconstant +gl-back+ #x0405)
(defconstant +gl-color-attachment0+ #x8CE0)
(defconstant +gl-framebuffer-complete+ #x8CD5)
(defconstant +gl-color-buffer-bit+ #x4000)
(defconstant +gl-scissor-test+ #x0C11)
(defconstant +gl-dither+ #x0BD0)
(defconstant +gl-dont-care+ #x1100)
(defconstant +gl-debug-severity-notification+ #x826B)
(defconstant +gl-debug-output-synchronous+ #x8242)

;;; --- the device ---

(defvar *debug-layer* nil
  "True to make the device with a debug context, whose driver keeps what it finds wrong for
REPORT-DEBUG-MESSAGES.")

(defvar *driver* :hardware
  "Which renderer DEFAULT-DEVICE uses: :HARDWARE, the GPU's driver (Mesa's software renderer if there
is none), or :SOFTWARE, llvmpipe.")

(defstruct (device (:constructor %make-device))
  (display nil :read-only t)
  (context nil :read-only t)
  (driver nil :read-only t)
  ;; What OpenGL calls itself, as "llvmpipe (LLVM 19.1.7, 128 bits)".
  (renderer-name "")
  ;; True if the context keeps the debug messages it was asked for.
  (debug-p nil)
  (lock (sb-thread:make-mutex :name "OpenGL context") :read-only t)
  ;; How many messages the driver has had since the device was made.
  (debug-count 0))

(defvar *current* nil
  "The device whose context this thread has made current, inside WITH-DEVICE.")

;; One null pointer for every call that needs one while a frame is made: a new one each time is
;; allocated.
(defvar *null* (cffi:null-pointer))

(defun make-current (device)
  (egl-bind-api +egl-opengl-api+)
  (when (zerop (egl-make-current (device-display device) *null* *null* (device-context device)))
    (error "The OpenGL context could not be made current (EGL error #x~x)." (egl-get-error))))

(defun release-current (device)
  (egl-make-current (device-display device) *null* *null* *null*))

(defmacro with-device ((device) &body body)
  "Run BODY with DEVICE's context current on this thread, and no other thread using it."
  (let ((made (gensym "DEVICE"))
        (outer (gensym "OUTER")))
    `(let ((,made ,device))
       (posix:with-traps-masked
         (sb-thread:with-recursive-lock ((device-lock ,made))
           (let ((,outer *current*))
             (unless (eq ,outer ,made)
               (make-current ,made))
             (unwind-protect (let ((*current* ,made)) ,@body)
               (cond ((null ,outer) (release-current ,made))
                     ((not (eq ,outer ,made)) (make-current ,outer))))))))))

(defun egl-devices ()
  "The devices EGL can render with, each a pointer."
  (let ((query (egl-get-proc-address "eglQueryDevicesEXT")))
    (unless (cffi:null-pointer-p query)
      (cffi:with-foreign-objects ((devices :pointer 16) (count :int))
        (when (plusp (cffi:foreign-funcall-pointer query () :int 16 :pointer devices :pointer count :uint))
          (loop :for i :below (cffi:mem-ref count :int)
                :collect (cffi:mem-aref devices :pointer i)))))))

(defun software-device-p (egl-device)
  (let ((query (egl-get-proc-address "eglQueryDeviceStringEXT")))
    (and (not (cffi:null-pointer-p query))
         (let ((extensions (cffi:foreign-funcall-pointer query () :pointer egl-device
                                                         :int +egl-extensions+ :string)))
           (and extensions (search "EGL_MESA_device_software" extensions))))))

(defun initialized (platform native)
  "The EGL display of PLATFORM for NATIVE, ready, or NIL."
  (let ((display (egl-get-platform-display platform native (cffi:null-pointer))))
    (and (not (cffi:null-pointer-p display))
         (plusp (egl-initialize display (cffi:null-pointer) (cffi:null-pointer)))
         display)))

(defun open-display (driver)
  "An EGL display with no window system for DRIVER (see *DRIVER*)."
  (or (if (eq driver :software)
          (let ((software (find-if #'software-device-p (egl-devices))))
            (and software (initialized +egl-platform-device-ext+ software)))
          (or (initialized +egl-platform-surfaceless-mesa+ (cffi:null-pointer))
              (loop :for each :in (egl-devices)
                    :thereis (initialized +egl-platform-device-ext+ each))))
      (progn
        ;; A Mesa without a device of its own for the software renderer takes this instead.
        (when (eq driver :software)
          (cffi:foreign-funcall "setenv" :string "LIBGL_ALWAYS_SOFTWARE" :string "1" :int 1 :int))
        (initialized +egl-platform-surfaceless-mesa+ (cffi:null-pointer)))
      (error "EGL could not open a display (error #x~x). Is Mesa installed?" (egl-get-error))))

(defun create-context (display debug)
  (cffi:with-foreign-object (attributes :int 9)
    (loop :for value :in (list +egl-context-major-version+ 3
                               +egl-context-minor-version+ 3
                               +egl-context-opengl-profile-mask+ +egl-context-opengl-core-profile-bit+
                               +egl-context-opengl-debug+ (if debug 1 0)
                               +egl-none+)
          :for i :from 0
          :do (setf (cffi:mem-aref attributes :int i) value))
    ;; No config: the context draws into textures, and into whatever a window brings.
    (let ((context (egl-create-context display (cffi:null-pointer) (cffi:null-pointer) attributes)))
      (when (cffi:null-pointer-p context)
        (error "OpenGL 3.3 Core is not available (EGL error #x~x)." (egl-get-error)))
      context)))

(defun gl-integer (name)
  (cffi:with-foreign-object (value :int)
    (gl-get-integerv name value)
    (cffi:mem-ref value :int)))

(defun debug-output-p ()
  "Whether the current context can keep debug messages: it is OpenGL 4.3, or has GL_KHR_debug.
(eglGetProcAddress cannot say: Mesa gives an address for any name.) Call in WITH-DEVICE."
  (or (>= (+ (* 10 (gl-integer +gl-major-version+)) (gl-integer +gl-minor-version+)) 43)
      (loop :for i :below (gl-integer +gl-num-extensions+)
            :thereis (string= "GL_KHR_debug"
                              (cffi:foreign-string-to-lisp (gl-get-stringi +gl-extensions+ i))))))

(defun make-device (&key (driver *driver*) (debug *debug-layer*) wayland)
  "An OpenGL 3.3 Core context on DRIVER (see *DRIVER*), a debug context if DEBUG. A driver that
keeps no debug messages still gives one, whose DEVICE-DEBUG-P is false (see REPORT-DEBUG-MESSAGES).
With WAYLAND, a wl_display, the context is on that compositor's EGL display, and can draw into its
windows (MAKE-WINDOW-SURFACE)."
  (posix:with-traps-masked
    (let ((display (if wayland
                       (or (initialized +egl-platform-wayland-khr+ wayland)
                           (error "EGL could not open the Wayland display (error #x~x). Is Mesa installed?"
                                  (egl-get-error)))
                       (open-display driver))))
      (egl-bind-api +egl-opengl-api+)
      (let ((device (%make-device :display display :context (create-context display debug)
                                  :driver driver)))
        (with-device (device)
          (setf (device-renderer-name device)
                (cffi:foreign-string-to-lisp (gl-get-string +gl-renderer+)))
          (when (and debug (debug-output-p))
            (setf (device-debug-p device) t)
            (gl-enable +gl-debug-output-synchronous+)
            (gl-debug-message-control +gl-dont-care+ +gl-dont-care+ +gl-debug-severity-notification+
                                      0 (cffi:null-pointer) 0)))
        device))))

(defun destroy-device (device)
  "Destroy DEVICE's context and its EGL display, which no other device uses."
  (posix:with-traps-masked
    (egl-destroy-context (device-display device) (device-context device))
    (egl-terminate (device-display device)))
  nil)

;;; --- a window's surface ---

(defstruct (window-surface (:constructor %make-window-surface (device surface)))
  (device nil :read-only t)
  (surface nil :read-only t)
  ;; True once its swap interval has been set, which needs it to be current.
  (paced nil))

(defun window-config (display)
  "A config for a window's surface: eight bits of red, green and blue, as every other target has, and
no alpha, so that the compositor shows the window opaque."
  (cffi:with-foreign-objects ((attributes :int 13) (configs :pointer 256) (count :int) (value :int))
    (loop :for each :in (list +egl-surface-type+ +egl-window-bit+
                              +egl-renderable-type+ +egl-opengl-bit+
                              +egl-red-size+ 8 +egl-green-size+ 8 +egl-blue-size+ 8
                              +egl-alpha-size+ 0
                              +egl-none+)
          :for i :from 0
          :do (setf (cffi:mem-aref attributes :int i) each))
    (when (or (zerop (egl-choose-config display attributes configs 256 count))
              (zerop (cffi:mem-ref count :int)))
      (error "EGL offers no config for a window (error #x~x)." (egl-get-error)))
    ;; The sizes asked for are the least that will do, and EGL lists the deeper ones first: a window
    ;; of ten bits a colour would be shown rounded to eight, not quite as a screenshot has it.
    (or (loop :for i :below (cffi:mem-ref count :int)
              :for config := (cffi:mem-aref configs :pointer i)
              :do (egl-get-config-attribute display config +egl-red-size+ value)
              :when (= (cffi:mem-ref value :int) 8)
                :return config)
        (cffi:mem-aref configs :pointer 0))))

(defun make-window-surface (device native-window)
  "The surface of NATIVE-WINDOW (a wl_egl_window), for DEVICE's context to draw into."
  (posix:with-traps-masked
    (let ((surface (egl-create-window-surface (device-display device) (window-config (device-display device))
                                              native-window (cffi:null-pointer))))
      (when (cffi:null-pointer-p surface)
        (error "The window's EGL surface could not be made (error #x~x)." (egl-get-error)))
      (%make-window-surface device surface))))

(defun destroy-window-surface (surface)
  (let ((device (window-surface-device surface)))
    (posix:with-traps-masked
      (egl-destroy-surface (device-display device) (window-surface-surface surface))))
  nil)

(defun make-surface-current (surface)
  (let ((device (window-surface-device surface)))
    (egl-bind-api +egl-opengl-api+)
    (when (zerop (egl-make-current (device-display device) (window-surface-surface surface)
                                   (window-surface-surface surface) (device-context device)))
      (error "The window's OpenGL surface could not be made current (EGL error #x~x)." (egl-get-error)))
    ;; A context with no config takes its default draw buffer from the first surface it is made
    ;; current with. This one's first had none (MAKE-DEVICE), so it draws nowhere until told: what is
    ;; then shown is whatever memory the buffer had.
    (gl-bind-framebuffer +gl-framebuffer+ 0)
    (gl-draw-buffer +gl-back+)
    ;; Swapping does not wait for the display: a window that is not shown would wait for ever, and
    ;; the frames are paced by wl_surface.frame.
    (unless (window-surface-paced surface)
      (egl-swap-interval (device-display device) 0)
      (setf (window-surface-paced surface) t))))

(defmacro with-window-surface ((surface) &body body)
  "Run BODY with the context current on this thread and drawing into SURFACE, and no other thread
using the device."
  (let ((made (gensym "SURFACE"))
        (device (gensym "DEVICE"))
        (outer (gensym "OUTER")))
    `(let* ((,made ,surface)
            (,device (window-surface-device ,made)))
       (posix:with-traps-masked
         (sb-thread:with-recursive-lock ((device-lock ,device))
           (let ((,outer *current*))
             (make-surface-current ,made)
             (unwind-protect (let ((*current* ,device)) ,@body)
               (cond ((null ,outer) (release-current ,device))
                     (t (make-current ,outer))))))))))

(defun swap-buffers (surface)
  "Show what was drawn into SURFACE. Call in WITH-WINDOW-SURFACE."
  (let ((device (window-surface-device surface)))
    (when (zerop (egl-swap-buffers (device-display device) (window-surface-surface surface)))
      (error "The frame could not be shown (EGL error #x~x)." (egl-get-error)))))

(defvar *default-device* nil)

(defun forget-device ()
  (setf *default-device* nil))

(pushnew 'forget-device sb-ext:*save-hooks*)

(defun default-device ()
  "The process's device, made the first time it is asked for (see *DRIVER* and *DEBUG-LAYER*)."
  (or *default-device* (setf *default-device* (make-device))))

(defun report-debug-messages (device &optional (stream *error-output*))
  "Write what OpenGL has found wrong since it was last asked to STREAM, one line each, and forget it.
Returns how many there were (DEVICE-DEBUG-COUNT keeps them all): the debug context's messages, or,
without one, the error flags that are set."
  (with-device (device)
    (let ((count 0))
      (loop :for error := (gl-get-error)
            :until (zerop error)
            :repeat 16
            :do (incf count)
                (format stream "~&OpenGL: error #x~x~%" error))
      (when (device-debug-p device)
        (cffi:with-foreign-object (text :char 4096)
          (loop :while (plusp (gl-get-debug-message-log 1 4096 (cffi:null-pointer) (cffi:null-pointer)
                                                        (cffi:null-pointer) (cffi:null-pointer)
                                                        (cffi:null-pointer) text))
                :do (incf count)
                    (format stream "~&OpenGL: ~a~%" (cffi:foreign-string-to-lisp text)))))
      (finish-output stream)
      (incf (device-debug-count device) count)
      count)))

;;; --- textures and buffers ---

(defun generate (generator)
  "The name of a new object made by GENERATOR, one of glGen*."
  (cffi:with-foreign-object (name :uint)
    (funcall generator 1 name)
    (cffi:mem-ref name :uint)))

(defun delete-names (deleter name)
  (cffi:with-foreign-object (names :uint)
    (setf (cffi:mem-ref names :uint) name)
    (funcall deleter 1 names)))

(defun make-texture (width height internal format filter &optional (type +gl-unsigned-byte+))
  "A new WIDTH by HEIGHT texture of INTERNAL format, whose pixels are given as FORMAT values of TYPE,
filtered by FILTER, with one mip level. Its contents are not defined. Call in WITH-DEVICE."
  (let ((texture (generate #'gl-gen-textures)))
    (gl-bind-texture +gl-texture-2d+ texture)
    (gl-tex-parameteri +gl-texture-2d+ +gl-texture-min-filter+ filter)
    (gl-tex-parameteri +gl-texture-2d+ +gl-texture-mag-filter+ filter)
    (gl-tex-parameteri +gl-texture-2d+ +gl-texture-wrap-s+ +gl-clamp-to-edge+)
    (gl-tex-parameteri +gl-texture-2d+ +gl-texture-wrap-t+ +gl-clamp-to-edge+)
    (gl-tex-parameteri +gl-texture-2d+ +gl-texture-max-level+ 0)
    (gl-tex-image-2d +gl-texture-2d+ 0 internal width height 0 format type (cffi:null-pointer))
    texture))

(defun update-texture (texture x y width height format pixels)
  "Copy PIXELS, a vector of bytes of FORMAT, row by row from the top, into the box of TEXTURE at X, Y.
Call in WITH-DEVICE."
  (gl-bind-texture +gl-texture-2d+ texture)
  ;; Rows of one byte a pixel are not padded to four.
  (gl-pixel-storei +gl-unpack-alignment+ 1)
  (cffi:with-pointer-to-vector-data (data pixels)
    (gl-tex-sub-image-2d +gl-texture-2d+ 0 x y width height format +gl-unsigned-byte+ data)))

(define-gl (gl-copy-tex-image-2d "glCopyTexImage2D") :void
  (target :uint) (level :int) (internal :uint) (x :int) (y :int) (width :int) (height :int) (border :int))
(define-gl (gl-copy-tex-sub-image-2d "glCopyTexSubImage2D") :void
  (target :uint) (level :int) (to-x :int) (to-y :int) (x :int) (y :int) (width :int) (height :int))
(define-gl (gl-generate-mipmap "glGenerateMipmap") :void (target :uint))

(defun make-backdrop-texture ()
  "A texture for a copy of the frame that a backdrop blur reads, which COPY-TO-BACKDROP gives its
size and contents. Call in WITH-DEVICE."
  (let ((texture (generate #'gl-gen-textures)))
    (gl-bind-texture +gl-texture-2d+ texture)
    ;; Between its smaller copies, which a wide blur reads.
    (gl-tex-parameteri +gl-texture-2d+ +gl-texture-min-filter+ +gl-linear-mipmap-linear+)
    (gl-tex-parameteri +gl-texture-2d+ +gl-texture-mag-filter+ +gl-linear+)
    (gl-tex-parameteri +gl-texture-2d+ +gl-texture-wrap-s+ +gl-clamp-to-edge+)
    (gl-tex-parameteri +gl-texture-2d+ +gl-texture-wrap-t+ +gl-clamp-to-edge+)
    texture))

(defun copy-to-backdrop (texture width height resize)
  "Copy the WIDTH by HEIGHT frame being drawn into TEXTURE, which RESIZE says is not yet that size,
and make its smaller copies. TEXTURE is left bound to the unit that is active. Call in WITH-DEVICE."
  (gl-bind-texture +gl-texture-2d+ texture)
  (if resize
      (gl-copy-tex-image-2d +gl-texture-2d+ 0 +gl-rgb8+ 0 0 width height 0)
      (gl-copy-tex-sub-image-2d +gl-texture-2d+ 0 0 0 0 0 width height))
  (gl-generate-mipmap +gl-texture-2d+))

(defun delete-texture (texture)
  (delete-names #'gl-delete-textures texture))

(defun make-buffer (target size usage)
  "A new buffer of SIZE bytes, bound to TARGET, written to as USAGE says (the driver's hint: +GL-STREAM-DRAW+
for what is written again every frame). Call in WITH-DEVICE."
  (let ((buffer (generate #'gl-gen-buffers)))
    (gl-bind-buffer target buffer)
    (gl-buffer-data target size (cffi:null-pointer) usage)
    buffer))

(defun refill-buffer (target capacity size data)
  "Make the first SIZE bytes of the buffer bound to TARGET, one of CAPACITY bytes written again each
frame, those at DATA. What it held is given up first, so that the driver can hand out other memory of
the same size while the GPU still reads the old. Call in WITH-DEVICE."
  (gl-buffer-data target capacity *null* +gl-stream-draw+)
  (gl-buffer-sub-data target 0 size data))

(defun delete-buffer (buffer)
  (delete-names #'gl-delete-buffers buffer))

;; A table is a texture of one vector of four floats a texel, which a shader reads by an index with
;; texelFetch: entry I is at column I mod +TABLE-WIDTH+, row I / +TABLE-WIDTH+. (A buffer texture
;; would be the desktop's way; OpenGL ES 3.0 has none.)
(defconstant +table-width+ glsl-shader:+table-width+)

(defun make-table (capacity)
  "A new table of CAPACITY entries. Call in WITH-DEVICE."
  (make-texture +table-width+ (ceiling capacity +table-width+) +gl-rgba32f+ +gl-rgba+ +gl-nearest+ +gl-float+))

(defun update-table (table index floats)
  "Set entry INDEX of TABLE to the four floats at FLOATS. Call in WITH-DEVICE."
  (gl-bind-texture +gl-texture-2d+ table)
  (gl-tex-sub-image-2d +gl-texture-2d+ 0 (mod index +table-width+) (floor index +table-width+) 1 1
                       +gl-rgba+ +gl-float+ floats))

;;; --- a pass ---

(defun begin-pass (framebuffer width height red green blue alpha)
  "Draw into FRAMEBUFFER, WIDTH by HEIGHT pixels, from here on, and clear it to the colour RED, GREEN,
BLUE, ALPHA (0 to 1). Call in WITH-DEVICE."
  (gl-bind-framebuffer +gl-framebuffer+ framebuffer)
  (gl-viewport 0 0 width height)
  (gl-disable +gl-scissor-test+)
  (gl-disable +gl-dither+)
  (gl-clear-color (float red 1f0) (float green 1f0) (float blue 1f0) (float alpha 1f0))
  (gl-clear +gl-color-buffer-bit+))

;;; --- a target nobody sees ---

(defstruct (offscreen-target (:constructor %make-offscreen-target))
  (device nil :read-only t)
  (texture 0 :read-only t)
  (framebuffer 0 :type fixnum :read-only t)
  (width 0 :type fixnum :read-only t)
  (height 0 :type fixnum :read-only t))

(defun make-offscreen-target (device width height)
  (with-device (device)
    (let ((texture (make-texture width height +gl-rgba8+ +gl-rgba+ +gl-nearest+))
          (framebuffer (generate #'gl-gen-framebuffers)))
      (gl-bind-framebuffer +gl-framebuffer+ framebuffer)
      (gl-framebuffer-texture-2d +gl-framebuffer+ +gl-color-attachment0+ +gl-texture-2d+ texture 0)
      (unless (= (gl-check-framebuffer-status +gl-framebuffer+) +gl-framebuffer-complete+)
        (error "OpenGL cannot draw into a ~d by ~d texture." width height))
      (%make-offscreen-target :device device :texture texture :framebuffer framebuffer
                              :width width :height height))))

(defun read-pixels (device target)
  "The pixels of TARGET: a vector of four bytes a pixel (blue, green, red, alpha), row by row from
the top."
  (with-device (device)
    (let* ((width (offscreen-target-width target))
           (height (offscreen-target-height target))
           (row (* 4 width))
           (pixels (make-array (* row height) :element-type '(unsigned-byte 8)))
           (swap (make-array row :element-type '(unsigned-byte 8))))
      (gl-bind-framebuffer +gl-framebuffer+ (offscreen-target-framebuffer target))
      (cffi:with-pointer-to-vector-data (data pixels)
        (gl-read-pixels 0 0 width height +gl-rgba+ +gl-unsigned-byte+ data))
      ;; Red and blue change places (OpenGL ES reads back only red first).
      (loop :for i :from 0 :below (length pixels) :by 4
            :do (rotatef (aref pixels i) (aref pixels (+ i 2))))
      ;; OpenGL's first row is the bottom one.
      (loop :for top :from 0
            :for bottom :downfrom (1- height)
            :while (< top bottom)
            :do (let ((a (* top row))
                      (b (* bottom row)))
                  (replace swap pixels :start2 a :end2 (+ a row))
                  (replace pixels pixels :start1 a :start2 b :end2 (+ b row))
                  (replace pixels swap :start1 b)))
      pixels)))

(defun release-offscreen-target (target)
  (with-device ((offscreen-target-device target))
    (delete-names #'gl-delete-framebuffers (offscreen-target-framebuffer target))
    (delete-texture (offscreen-target-texture target)))
  nil)
