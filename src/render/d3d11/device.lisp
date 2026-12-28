(defpackage #:almighty-bolt/render/d3d11/device
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com))
  (:export #:*debug-layer*
           #:*driver*
           #:device
           #:device-object
           #:device-context
           #:device-driver
           #:device-feature-level
           #:device-debug-p
           #:device-debug-count
           #:make-device
           #:default-device
           #:report-debug-messages
           #:swap-chain
           #:swap-chain-width
           #:swap-chain-height
           #:swap-chain-view
           #:make-swap-chain
           #:resize-swap-chain
           #:release-swap-chain
           #:present
           #:begin-pass
           #:offscreen-target
           #:make-offscreen-target
           #:offscreen-target-view
           #:offscreen-target-width
           #:offscreen-target-height
           #:read-pixels
           #:release-offscreen-target
           ;; for the renderer and its atlases
           #:+format-r8-unorm+
           #:+format-r8g8b8a8-unorm+
           #:+format-r32g32b32a32-float+
           #:make-buffer
           #:make-texture
           #:make-backdrop-texture
           #:copy-to-backdrop
           #:buffer-view
           #:texture-view
           #:update-texture
           #:update-buffer))

(in-package #:almighty-bolt/render/d3d11/device)

;;; Direct3D 11: one device for the process, a flip-model swap chain for each window, and a texture
;;; nobody sees, whose pixels can be read back, for screenshots and tests. Direct3D 11 is on every
;;; Windows since 7, and WARP, its renderer in software, is always there too: on a machine with no
;;; GPU driver, over Remote Desktop, and in tests, which it gives the same pixels everywhere.
;;;
;;; The device's immediate context is not safe to use from two threads, and only the windows' thread
;;; uses it.

(cffi:define-foreign-library d3d11 (:windows "d3d11.dll"))
(cffi:use-foreign-library d3d11)

;;; --- the methods used, by their slot in the interface's table (from d3d11.h, dxgi.h and dxgi1_2.h) ---

(defconstant +device-create-buffer+ 3)
(defconstant +device-create-texture-2d+ 5)
(defconstant +device-create-shader-resource-view+ 7)
(defconstant +device-create-render-target-view+ 9)
(defconstant +device-get-feature-level+ 37)
(defconstant +device-get-creation-flags+ 38)

(defconstant +context-map+ 14)
(defconstant +context-unmap+ 15)
(defconstant +context-om-set-render-targets+ 33)
(defconstant +context-rs-set-viewports+ 44)
(defconstant +context-copy-resource+ 47)
(defconstant +context-update-subresource+ 48)
(defconstant +context-clear-render-target-view+ 50)

(defconstant +dxgi-device-get-adapter+ 7)
(defconstant +dxgi-object-get-parent+ 6)
(defconstant +factory-make-window-association+ 8)
(defconstant +factory-2-create-swap-chain-for-hwnd+ 15)

(defconstant +swap-chain-present+ 8)
(defconstant +swap-chain-get-buffer+ 9)
(defconstant +swap-chain-resize-buffers+ 13)
(defconstant +swap-chain-1-get-desc-1+ 18)

(defconstant +info-queue-clear-stored-messages+ 4)
(defconstant +info-queue-get-message+ 5)
(defconstant +info-queue-get-num-stored-messages+ 8)

;;; --- constants ---

(defconstant +driver-type-hardware+ 1)
(defconstant +driver-type-warp+ 5)
(defconstant +create-device-debug+ #x2)
(defconstant +create-device-bgra-support+ #x20)
(defconstant +sdk-version+ 7)
(defconstant +format-b8g8r8a8-unorm+ #x57)
(defconstant +format-r8-unorm+ #x3d)
(defconstant +format-r8g8b8a8-unorm+ #x1c)
(defconstant +format-r32g32b32a32-float+ #x2)
(defconstant +bind-shader-resource+ #x8)
(defconstant +srv-dimension-buffer+ 1)
(defconstant +usage-render-target-output+ #x20)
(defconstant +scaling-none+ 1)
(defconstant +swap-effect-flip-discard+ 4)
(defconstant +alpha-mode-unspecified+ 0)
(defconstant +usage-default+ 0)
(defconstant +usage-staging+ 3)
(defconstant +bind-render-target+ #x20)
(defconstant +cpu-access-read+ #x20000)
(defconstant +map-read+ 1)
(defconstant +mwa-no-alt-enter+ 2)

;;; --- structures (d3d11.h, dxgi1_2.h, d3d11sdklayers.h) ---

(cffi:defcstruct swap-chain-desc-1
  (width :uint32)
  (height :uint32)
  (format :uint32)
  (stereo :int32)
  (sample-count :uint32)
  (sample-quality :uint32)
  (buffer-usage :uint32)
  (buffer-count :uint32)
  (scaling :uint32)
  (swap-effect :uint32)
  (alpha-mode :uint32)
  (flags :uint32))

(cffi:defcstruct texture-2d-desc
  (width :uint32)
  (height :uint32)
  (mip-levels :uint32)
  (array-size :uint32)
  (format :uint32)
  (sample-count :uint32)
  (sample-quality :uint32)
  (usage :uint32)
  (bind-flags :uint32)
  (cpu-access-flags :uint32)
  (misc-flags :uint32))

(cffi:defcstruct buffer-desc
  (byte-width :uint32)
  (usage :uint32)
  (bind-flags :uint32)
  (cpu-access-flags :uint32)
  (misc-flags :uint32)
  (structure-byte-stride :uint32))

;;; D3D11_SHADER_RESOURCE_VIEW_DESC with the union as a buffer's: the first element and how many.
;;; The union is 16 bytes, its largest member's size.
(cffi:defcstruct buffer-view-desc
  (format :uint32)
  (view-dimension :uint32)
  (first-element :uint32)
  (element-count :uint32)
  (unused-1 :uint32)
  (unused-2 :uint32))

(cffi:defcstruct box
  (left :uint32)
  (top :uint32)
  (front :uint32)
  (right :uint32)
  (bottom :uint32)
  (back :uint32))

(cffi:defcstruct mapped-subresource
  (data :pointer)
  (row-pitch :uint32)
  (depth-pitch :uint32))

(cffi:defcstruct viewport
  (x :float)
  (y :float)
  (width :float)
  (height :float)
  (min-depth :float)
  (max-depth :float))

(cffi:defcstruct message
  (category :int32)
  (severity :int32)
  (id :int32)
  (description :pointer)
  (description-length :size))

(defmacro with-iid-texture-2d ((var) &body body)
  `(com:with-guid (,var #x6f15aaf2 #xd208 #x4e89 #x9a #xb4 #x48 #x95 #x35 #xd3 #x4f #x9c) ,@body))

(defmacro with-iid-dxgi-device ((var) &body body)
  `(com:with-guid (,var #x54ec77fa #x1377 #x44e6 #x8c #x32 #x88 #xfd #x5f #x44 #xc8 #x4c) ,@body))

(defmacro with-iid-dxgi-factory-2 ((var) &body body)
  `(com:with-guid (,var #x50c83a1c #xe072 #x4c48 #x87 #xb0 #x36 #x30 #xfa #x36 #xa6 #xd0) ,@body))

(defmacro with-iid-info-queue ((var) &body body)
  `(com:with-guid (,var #x6543dbb6 #x1b48 #x42f5 #xab #x82 #xe9 #x7e #xc7 #x43 #x26 #xf6) ,@body))

;;; --- the device ---

(defvar *debug-layer* nil
  "True to make the device with Direct3D's debug layer, which checks every call and keeps what it
finds for REPORT-DEBUG-MESSAGES. It needs the Graphics Tools (an optional feature of Windows); without
them the device is made without it.")

(defvar *driver* :hardware
  "Which renderer DEFAULT-DEVICE uses: :HARDWARE, the GPU's driver (WARP if there is none), or :WARP,
Direct3D's renderer in software.")

(defstruct (device (:constructor %make-device))
  (object nil :read-only t)
  (context nil :read-only t)
  ;; The DXGI factory of the device's adapter, which makes the swap chains.
  (factory nil :read-only t)
  ;; The debug layer's store of messages, or NIL without the debug layer.
  (info-queue nil :read-only t)
  (driver nil :read-only t)
  (feature-level 0 :read-only t)
  ;; How many messages the debug layer has found since the device was made.
  (debug-count 0))

(defun create-device (driver-type flags)
  "A Direct3D 11 device and its immediate context, as two values, or NIL and the HRESULT if it could
not be made."
  (cffi:with-foreign-objects ((levels :uint32 4) (device :pointer) (context :pointer) (level :uint32))
    (loop :for value :in '(#xb100 #xb000 #xa100 #xa000)
          :for i :from 0
          :do (setf (cffi:mem-aref levels :uint32 i) value))
    (let ((hresult (cffi:foreign-funcall "D3D11CreateDevice"
                                         :pointer (cffi:null-pointer) :uint32 driver-type
                                         :pointer (cffi:null-pointer) :uint32 flags
                                         :pointer levels :uint32 4 :uint32 +sdk-version+
                                         :pointer device :pointer level :pointer context
                                         :int32)))
      (if (minusp hresult)
          (values nil hresult)
          (values (cffi:mem-ref device :pointer) (cffi:mem-ref context :pointer))))))

(defun make-device (&key (driver *driver*) (debug *debug-layer*))
  "A Direct3D 11 device that can draw BGRA targets, on DRIVER (see *DRIVER*), with the debug layer if
DEBUG and it is installed."
  (let* ((flags (logior +create-device-bgra-support+ (if debug +create-device-debug+ 0)))
         ;; Without the debug layer installed, a device asked for with it cannot be made.
         (flag-sets (if debug (list flags (logandc2 flags +create-device-debug+)) (list flags)))
         (types (if (eq driver :hardware)
                    `((:hardware ,+driver-type-hardware+) (:warp ,+driver-type-warp+))
                    `((:warp ,+driver-type-warp+))))
         (object nil) (context nil) (used nil))
    (loop :named found
          :for flags :in flag-sets
          :do (loop :for (name type) :in types
                    :do (multiple-value-bind (d c) (create-device type flags)
                          (when d
                            (setf object d context c used name)
                            (return-from found)))))
    (unless object
      (error "Direct3D 11 could not make a device."))
    (let* ((level (com:com-call object +device-get-feature-level+ :uint32))
           (made-flags (com:com-call object +device-get-creation-flags+ :uint32))
           (factory (with-iid-dxgi-device (iid)
                      (let ((dxgi-device (com:query-interface object iid "QueryInterface IDXGIDevice")))
                        (unwind-protect
                             (com:with-out-pointer (adapter)
                               (com:check-hresult (com:com-call dxgi-device +dxgi-device-get-adapter+ :int32
                                                                :pointer adapter)
                                                  "IDXGIDevice::GetAdapter")
                               (let ((adapter (cffi:mem-ref adapter :pointer)))
                                 (unwind-protect
                                      (with-iid-dxgi-factory-2 (iid)
                                        (com:with-out-pointer (factory)
                                          (com:check-hresult
                                           (com:com-call adapter +dxgi-object-get-parent+ :int32
                                                         :pointer iid :pointer factory)
                                           "IDXGIAdapter::GetParent IDXGIFactory2")
                                          (cffi:mem-ref factory :pointer)))
                                   (com:release adapter))))
                          (com:release dxgi-device)))))
           (info-queue (and (logtest made-flags +create-device-debug+)
                            (with-iid-info-queue (iid)
                              (com:query-interface object iid "QueryInterface ID3D11InfoQueue")))))
      (unless (logtest made-flags +create-device-bgra-support+)
        (error "The Direct3D device was made without BGRA support (its flags are #x~x)." made-flags))
      (%make-device :object object :context context :factory factory :info-queue info-queue
                    :driver used :feature-level level))))

(defvar *default-device* nil)

(defun default-device ()
  "The process's device, made the first time it is asked for (see *DRIVER* and *DEBUG-LAYER*)."
  (or *default-device* (setf *default-device* (make-device))))

(defun device-debug-p (device)
  (and (device-info-queue device) t))

(defun report-debug-messages (device &optional (stream *error-output*))
  "Write what the debug layer has found since it was last asked to STREAM, one line each, and forget
it. Returns how many there were (DEVICE-DEBUG-COUNT keeps them all). Does nothing without the debug layer: what it finds goes to
OutputDebugString otherwise, which nobody reads in a console."
  (let ((queue (device-info-queue device)))
    (if (null queue)
        0
        (let ((count (com:com-call queue +info-queue-get-num-stored-messages+ :uint64)))
          (dotimes (i count)
            (cffi:with-foreign-object (length :size)
              (com:com-call queue +info-queue-get-message+ :int32 :uint64 i :pointer (cffi:null-pointer)
                                                                  :pointer length)
              (let ((size (cffi:mem-ref length :size)))
                (cffi:with-foreign-pointer (message size)
                  (when (>= (com:com-call queue +info-queue-get-message+ :int32 :uint64 i :pointer message
                                                                          :pointer length)
                            0)
                    (format stream "~&Direct3D: ~a~%"
                            (cffi:foreign-string-to-lisp
                             (cffi:foreign-slot-value message '(:struct message) 'description))))))))
          (com:com-call queue +info-queue-clear-stored-messages+ :void)
          (finish-output stream)
          (incf (device-debug-count device) count)
          count))))

;;; --- a window's swap chain ---

(defstruct (swap-chain (:constructor %make-swap-chain))
  (object nil :read-only t)
  ;; The render target view of the back buffer, made again when the buffers are resized.
  (view nil)
  (width 0 :type fixnum)
  (height 0 :type fixnum))

(defun back-buffer-view (device object)
  "A render target view of the swap chain OBJECT's back buffer."
  (with-iid-texture-2d (iid)
    (com:with-out-pointer (texture)
      (com:check-hresult (com:com-call object +swap-chain-get-buffer+ :int32 :uint32 0 :pointer iid
                                                                      :pointer texture)
                         "IDXGISwapChain::GetBuffer")
      (let ((texture (cffi:mem-ref texture :pointer)))
        (unwind-protect (render-target-view device texture)
          (com:release texture))))))

(defun render-target-view (device texture)
  (com:with-out-pointer (view)
    (com:check-hresult (com:com-call (device-object device) +device-create-render-target-view+ :int32
                                     :pointer texture :pointer (cffi:null-pointer) :pointer view)
                       "ID3D11Device::CreateRenderTargetView")
    (cffi:mem-ref view :pointer)))

(defun make-swap-chain (device hwnd width height)
  "A swap chain of two BGRA buffers of WIDTH by HEIGHT pixels for the window HWND, flip model, that
leaves what it shows where it is while the window is resized rather than stretching it."
  (cffi:with-foreign-object (desc '(:struct swap-chain-desc-1))
    (flet ((field (name value) (setf (cffi:foreign-slot-value desc '(:struct swap-chain-desc-1) name) value)))
      (field 'width (max 1 width))
      (field 'height (max 1 height))
      (field 'format +format-b8g8r8a8-unorm+)
      (field 'stereo 0)
      (field 'sample-count 1)
      (field 'sample-quality 0)
      (field 'buffer-usage +usage-render-target-output+)
      (field 'buffer-count 2)
      (field 'scaling +scaling-none+)
      (field 'swap-effect +swap-effect-flip-discard+)
      (field 'alpha-mode +alpha-mode-unspecified+)
      (field 'flags 0))
    (com:with-out-pointer (out)
      (com:check-hresult (com:com-call (device-factory device) +factory-2-create-swap-chain-for-hwnd+
                                       :int32 :pointer (device-object device) :pointer hwnd :pointer desc
                                       :pointer (cffi:null-pointer) :pointer (cffi:null-pointer)
                                       :pointer out)
                         "IDXGIFactory2::CreateSwapChainForHwnd")
      (let ((object (cffi:mem-ref out :pointer)))
        ;; Alt-Enter is the app's to use; DXGI's full screen is not wanted.
        (com:com-call (device-factory device) +factory-make-window-association+ :int32
                      :pointer hwnd :uint32 +mwa-no-alt-enter+)
        ;; What was made is what was asked for.
        (cffi:with-foreign-object (made '(:struct swap-chain-desc-1))
          (com:check-hresult (com:com-call object +swap-chain-1-get-desc-1+ :int32 :pointer made)
                             "IDXGISwapChain1::GetDesc1")
          (let ((made-width (cffi:foreign-slot-value made '(:struct swap-chain-desc-1) 'width))
                (made-format (cffi:foreign-slot-value made '(:struct swap-chain-desc-1) 'format)))
            (unless (and (= made-width (max 1 width)) (= made-format +format-b8g8r8a8-unorm+))
              (error "The swap chain made is ~d pixels wide in format #x~x, not ~d in BGRA."
                     made-width made-format width))))
        (%make-swap-chain :object object :view (back-buffer-view device object)
                          :width (max 1 width) :height (max 1 height))))))

(defun resize-swap-chain (device swap-chain width height)
  "Make SWAP-CHAIN's buffers WIDTH by HEIGHT pixels, if they are not. The view of the old back buffer
is let go of first: the buffers cannot be resized while anything holds one."
  (let ((width (max 1 width)) (height (max 1 height)))
    (unless (and (= width (swap-chain-width swap-chain)) (= height (swap-chain-height swap-chain)))
      (com:release (swap-chain-view swap-chain))
      (setf (swap-chain-view swap-chain) nil)
      ;; The context may still hold the old view as its target.
      (com:com-call (device-context device) +context-om-set-render-targets+ :void
                    :uint32 0 :pointer (cffi:null-pointer) :pointer (cffi:null-pointer))
      (com:check-hresult (com:com-call (swap-chain-object swap-chain) +swap-chain-resize-buffers+ :int32
                                       :uint32 0 :uint32 width :uint32 height :uint32 0 :uint32 0)
                         "IDXGISwapChain::ResizeBuffers")
      (setf (swap-chain-view swap-chain) (back-buffer-view device (swap-chain-object swap-chain))
            (swap-chain-width swap-chain) width
            (swap-chain-height swap-chain) height))
    swap-chain))

(defun release-swap-chain (swap-chain)
  (com:release (swap-chain-view swap-chain))
  (setf (swap-chain-view swap-chain) nil)
  (com:release (swap-chain-object swap-chain))
  nil)

(defun present (swap-chain)
  "Show what was drawn into SWAP-CHAIN's back buffer, at the next refresh of the screen, waiting if
the frame before has not been shown yet."
  (com:check-hresult (com:com-call (swap-chain-object swap-chain) +swap-chain-present+ :int32
                                   :uint32 1 :uint32 0)
                     "IDXGISwapChain::Present"))

(defun begin-pass (device view width height red green blue alpha)
  "Draw into the render target VIEW, WIDTH by HEIGHT pixels, from here on, and clear it to the colour
RED, GREEN, BLUE, ALPHA (0 to 1)."
  (let ((context (device-context device)))
    (cffi:with-foreign-objects ((views :pointer) (port '(:struct viewport)) (color :float 4))
      (setf (cffi:mem-ref views :pointer) view)
      (com:com-call context +context-om-set-render-targets+ :void
                    :uint32 1 :pointer views :pointer (cffi:null-pointer))
      (setf (cffi:foreign-slot-value port '(:struct viewport) 'x) 0f0
            (cffi:foreign-slot-value port '(:struct viewport) 'y) 0f0
            (cffi:foreign-slot-value port '(:struct viewport) 'width) (float width 1f0)
            (cffi:foreign-slot-value port '(:struct viewport) 'height) (float height 1f0)
            (cffi:foreign-slot-value port '(:struct viewport) 'min-depth) 0f0
            (cffi:foreign-slot-value port '(:struct viewport) 'max-depth) 1f0)
      (com:com-call context +context-rs-set-viewports+ :void :uint32 1 :pointer port)
      (setf (cffi:mem-aref color :float 0) (float red 1f0)
            (cffi:mem-aref color :float 1) (float green 1f0)
            (cffi:mem-aref color :float 2) (float blue 1f0)
            (cffi:mem-aref color :float 3) (float alpha 1f0))
      (com:com-call context +context-clear-render-target-view+ :void :pointer view :pointer color))))

;;; --- a target nobody sees ---

(defstruct (offscreen-target (:constructor %make-offscreen-target))
  (texture nil :read-only t)
  (view nil :read-only t)
  ;; A texture the CPU can read, that the target is copied into.
  (staging nil :read-only t)
  (width 0 :type fixnum :read-only t)
  (height 0 :type fixnum :read-only t))

(defun make-texture (device width height usage bind-flags cpu-access
                     &key (format +format-b8g8r8a8-unorm+) (mip-levels 1) (misc 0))
  "A WIDTH by HEIGHT texture of FORMAT, with MIP-LEVELS mip levels (0 for all of them)."
  (cffi:with-foreign-object (desc '(:struct texture-2d-desc))
    (flet ((field (name value) (setf (cffi:foreign-slot-value desc '(:struct texture-2d-desc) name) value)))
      (field 'width width)
      (field 'height height)
      (field 'mip-levels mip-levels)
      (field 'array-size 1)
      (field 'format format)
      (field 'sample-count 1)
      (field 'sample-quality 0)
      (field 'usage usage)
      (field 'bind-flags bind-flags)
      (field 'cpu-access-flags cpu-access)
      (field 'misc-flags misc))
    (com:with-out-pointer (out)
      (com:check-hresult (com:com-call (device-object device) +device-create-texture-2d+ :int32
                                       :pointer desc :pointer (cffi:null-pointer) :pointer out)
                         "ID3D11Device::CreateTexture2D")
      (cffi:mem-ref out :pointer))))

(defconstant +misc-generate-mips+ #x1)
(defconstant +view-get-resource+ 7)
(defconstant +context-copy-subresource-region+ 46)
(defconstant +context-generate-mips+ 54)

(defun make-backdrop-texture (device width height)
  "A WIDTH by HEIGHT texture with all its mip levels, for a copy of the frame that a backdrop blur
reads."
  (make-texture device width height +usage-default+
                (logior +bind-shader-resource+ +bind-render-target+) 0
                :mip-levels 0 :misc +misc-generate-mips+))

(defun copy-to-backdrop (device view texture texture-view)
  "Copy what the render target VIEW holds into TEXTURE, the same size, and make its smaller copies
through TEXTURE-VIEW."
  (let ((context (device-context device)))
    (com:with-out-pointer (resource)
      (com:com-call view +view-get-resource+ :void :pointer resource)
      (let ((source (cffi:mem-ref resource :pointer)))
        (com:com-call context +context-copy-subresource-region+ :void
                      :pointer texture :uint32 0 :uint32 0 :uint32 0 :uint32 0
                      :pointer source :uint32 0 :pointer (cffi:null-pointer))
        (com:release source)))
    (com:com-call context +context-generate-mips+ :void :pointer texture-view)))

(defun make-buffer (device size usage bind-flags &key (cpu-access 0))
  "A buffer of SIZE bytes."
  (cffi:with-foreign-object (desc '(:struct buffer-desc))
    (flet ((field (name value) (setf (cffi:foreign-slot-value desc '(:struct buffer-desc) name) value)))
      (field 'byte-width size)
      (field 'usage usage)
      (field 'bind-flags bind-flags)
      (field 'cpu-access-flags cpu-access)
      (field 'misc-flags 0)
      (field 'structure-byte-stride 0))
    (com:with-out-pointer (out)
      (com:check-hresult (com:com-call (device-object device) +device-create-buffer+ :int32
                                       :pointer desc :pointer (cffi:null-pointer) :pointer out)
                         "ID3D11Device::CreateBuffer")
      (cffi:mem-ref out :pointer))))

(defun texture-view (device texture)
  "A view of all of TEXTURE that a shader reads."
  (com:with-out-pointer (out)
    (com:check-hresult (com:com-call (device-object device) +device-create-shader-resource-view+ :int32
                                     :pointer texture :pointer (cffi:null-pointer) :pointer out)
                       "ID3D11Device::CreateShaderResourceView")
    (cffi:mem-ref out :pointer)))

(defun buffer-view (device buffer format count)
  "A view of the first COUNT elements of BUFFER, each of FORMAT, that a shader reads as a Buffer."
  (cffi:with-foreign-object (desc '(:struct buffer-view-desc))
    (flet ((field (name value) (setf (cffi:foreign-slot-value desc '(:struct buffer-view-desc) name) value)))
      (field 'format format)
      (field 'view-dimension +srv-dimension-buffer+)
      (field 'first-element 0)
      (field 'element-count count)
      (field 'unused-1 0)
      (field 'unused-2 0))
    (com:with-out-pointer (out)
      (com:check-hresult (com:com-call (device-object device) +device-create-shader-resource-view+ :int32
                                       :pointer buffer :pointer desc :pointer out)
                         "ID3D11Device::CreateShaderResourceView")
      (cffi:mem-ref out :pointer))))

(defun update-box (device resource left top right bottom data row-pitch)
  (cffi:with-foreign-object (box '(:struct box))
    (setf (cffi:foreign-slot-value box '(:struct box) 'left) left
          (cffi:foreign-slot-value box '(:struct box) 'top) top
          (cffi:foreign-slot-value box '(:struct box) 'front) 0
          (cffi:foreign-slot-value box '(:struct box) 'right) right
          (cffi:foreign-slot-value box '(:struct box) 'bottom) bottom
          (cffi:foreign-slot-value box '(:struct box) 'back) 1)
    (com:com-call (device-context device) +context-update-subresource+ :void
                  :pointer resource :uint32 0 :pointer box :pointer data :uint32 row-pitch :uint32 0)))

(defun update-texture (device texture x y width height bytes-per-pixel pixels)
  "Copy the WIDTH by HEIGHT pixels in the octet vector PIXELS, BYTES-PER-PIXEL each, row by row, into
TEXTURE with their top left at X, Y."
  (sb-sys:with-pinned-objects (pixels)
    (update-box device texture x y (+ x width) (+ y height) (sb-sys:vector-sap pixels)
                (* width bytes-per-pixel))))

(defun update-buffer (device buffer offset data size)
  "Copy SIZE bytes from the foreign memory DATA into BUFFER at OFFSET bytes."
  (update-box device buffer offset 0 (+ offset size) 1 data size))

(defun make-offscreen-target (device width height)
  "A WIDTH by HEIGHT pixel BGRA texture to draw into, whose pixels READ-PIXELS gives back."
  (let ((texture (make-texture device width height +usage-default+ +bind-render-target+ 0)))
    (%make-offscreen-target :texture texture
                            :view (render-target-view device texture)
                            :staging (make-texture device width height +usage-staging+ 0 +cpu-access-read+)
                            :width width :height height)))

(defun read-pixels (device target)
  "What was drawn into TARGET, as a vector of four bytes a pixel (blue, green, red, alpha), row by row
from the top. Waits for the drawing to finish."
  (let* ((context (device-context device))
         (width (offscreen-target-width target))
         (height (offscreen-target-height target))
         (pixels (make-array (* width height 4) :element-type '(unsigned-byte 8)))
         (staging (offscreen-target-staging target)))
    (com:com-call context +context-copy-resource+ :void :pointer staging
                                                        :pointer (offscreen-target-texture target))
    (cffi:with-foreign-object (mapped '(:struct mapped-subresource))
      (com:check-hresult (com:com-call context +context-map+ :int32 :pointer staging :uint32 0
                                                                    :uint32 +map-read+ :uint32 0
                                                                    :pointer mapped)
                         "ID3D11DeviceContext::Map")
      (unwind-protect
           (let ((data (cffi:foreign-slot-value mapped '(:struct mapped-subresource) 'data))
                 (pitch (cffi:foreign-slot-value mapped '(:struct mapped-subresource) 'row-pitch)))
             ;; A row of the mapped texture may be longer than the pixels in it.
             (dotimes (row height)
               (let ((from (* row pitch)) (to (* row width 4)))
                 (dotimes (i (* width 4))
                   (setf (aref pixels (+ to i)) (cffi:mem-aref data :uint8 (+ from i)))))))
        (com:com-call context +context-unmap+ :void :pointer staging :uint32 0)))
    pixels))

(defun release-offscreen-target (target)
  (com:release (offscreen-target-view target))
  (com:release (offscreen-target-texture target))
  (com:release (offscreen-target-staging target))
  nil)
