(defpackage #:almighty-bolt/platform/windows/win32
  (:use #:cl)
  (:export #:hwnd-key
           #:null-pointer-p
           #:with-wide-string
           #:wide-string
           #:last-error
           #:check-win32
           ;; structures
           #:msg
           #:wndclassexw
           #:rect
           #:point
           #:trackmouseevent
           #:createstructw
           ;; functions
           #:module-handle
           #:register-class
           #:create-window
           #:destroy-window
           #:window-p
           #:def-window-proc
           #:show-window
           #:set-window-pos
           #:invalidate
           #:validate
           #:post-message
           #:post-quit-message
           #:get-message
           #:translate-message
           #:dispatch-message
           #:client-size
           #:window-rect
           #:rect-at
           #:screen-to-client
           #:client-to-screen
           #:adjust-window-rect
           #:window-dpi
           #:set-process-dpi-aware
           #:work-area
           #:set-capture
           #:release-capture
           #:track-mouse-leave
           #:key-down-p
           #:double-click-time
           #:system-metric
           #:arrow-cursor
           #:set-foreground-window
           #:keyboard-focus
           #:active-window
           #:foreground-window-ours-p
           #:screen-pixel
           ;; messages and constants
           #:+wm-destroy+
           #:+wm-size+
           #:+wm-setfocus+
           #:+wm-killfocus+
           #:+wm-paint+
           #:+wm-close+
           #:+wm-erasebkgnd+
           #:+wm-nccreate+
           #:+wm-mousemove+
           #:+wm-lbuttondown+
           #:+wm-lbuttonup+
           #:+wm-rbuttondown+
           #:+wm-rbuttonup+
           #:+wm-mbuttondown+
           #:+wm-mbuttonup+
           #:+wm-mousewheel+
           #:+wm-mousehwheel+
           #:+wm-mouseleave+
           #:+wm-dpichanged+
           #:+wm-app+
           #:+mk-lbutton+
           #:+mk-rbutton+
           #:+mk-shift+
           #:+mk-control+
           #:+mk-mbutton+
           #:+vk-menu+
           #:+vk-lwin+
           #:+vk-rwin+
           #:+vk-shift+
           #:+vk-control+
           #:+vk-back+
           #:+vk-tab+
           #:+vk-return+
           #:+vk-escape+
           #:+vk-space+
           #:+vk-prior+
           #:+vk-next+
           #:+vk-end+
           #:+vk-home+
           #:+vk-left+
           #:+vk-up+
           #:+vk-right+
           #:+vk-down+
           #:+vk-delete+
           #:+vk-insert+
           #:+vk-apps+
           #:+vk-f10+
           #:+wm-setcursor+
           #:+wm-getobject+
           #:+wm-command+
           #:+htclient+
           #:+wm-keydown+
           #:+wm-keyup+
           #:+wm-char+
           #:+wm-syskeydown+
           #:+wm-syskeyup+
           #:+wm-syschar+
           #:key-text
           #:+wheel-delta+
           #:+sm-cxdoubleclk+
           #:+sm-cydoubleclk+))

(in-package #:almighty-bolt/platform/windows/win32)

;;; The parts of user32 and kernel32 that a window and its message loop need, through CFFI. Windows
;;; on ARM64 and x64 have one calling convention each, which CFFI's default is. Handles and pointers
;;; are :POINTER; WPARAM and LPARAM, which are pointer-sized, are :UINT64 and :INT64; a BOOL is an
;;; :INT32 (a C long is 32 bits on Windows, so :LONG is never written here).

(cffi:define-foreign-library user32 (:windows "user32.dll"))
(cffi:define-foreign-library kernel32 (:windows "kernel32.dll"))
(cffi:use-foreign-library user32)
(cffi:use-foreign-library kernel32)
(cffi:define-foreign-library gdi32 (:windows "gdi32.dll"))
(cffi:use-foreign-library gdi32)

;;; --- structures (the layouts of winuser.h, which CFFI pads as C does) ---

(cffi:defcstruct point
  (x :int32)
  (y :int32))

(cffi:defcstruct rect
  (left :int32)
  (top :int32)
  (right :int32)
  (bottom :int32))

(cffi:defcstruct msg
  (hwnd :pointer)
  (message :uint32)
  (wparam :uint64)
  (lparam :int64)
  (time :uint32)
  (pt (:struct point))
  (private :uint32))

(cffi:defcstruct wndclassexw
  (size :uint32)
  (style :uint32)
  (wndproc :pointer)
  (class-extra :int32)
  (window-extra :int32)
  (instance :pointer)
  (icon :pointer)
  (cursor :pointer)
  (background :pointer)
  (menu-name :pointer)
  (class-name :pointer)
  (small-icon :pointer))

(cffi:defcstruct trackmouseevent
  (size :uint32)
  (flags :uint32)
  (hwnd :pointer)
  (hover-time :uint32))

(cffi:defcstruct createstructw
  (create-params :pointer))

;;; --- messages and constants ---

(defconstant +wm-destroy+ #x0002)
(defconstant +wm-size+ #x0005)
(defconstant +wm-setfocus+ #x0007)
(defconstant +wm-killfocus+ #x0008)
(defconstant +wm-paint+ #x000F)
(defconstant +wm-close+ #x0010)
(defconstant +wm-erasebkgnd+ #x0014)
(defconstant +wm-nccreate+ #x0081)
(defconstant +wm-mousemove+ #x0200)
(defconstant +wm-lbuttondown+ #x0201)
(defconstant +wm-lbuttonup+ #x0202)
(defconstant +wm-rbuttondown+ #x0204)
(defconstant +wm-rbuttonup+ #x0205)
(defconstant +wm-mbuttondown+ #x0207)
(defconstant +wm-mbuttonup+ #x0208)
(defconstant +wm-mousewheel+ #x020A)
(defconstant +wm-mousehwheel+ #x020E)
(defconstant +wm-mouseleave+ #x02A3)
(defconstant +wm-dpichanged+ #x02E0)
(defconstant +wm-app+ #x8000)

(defconstant +mk-lbutton+ #x0001)
(defconstant +mk-rbutton+ #x0002)
(defconstant +mk-shift+ #x0004)
(defconstant +mk-control+ #x0008)
(defconstant +mk-mbutton+ #x0010)

(defconstant +vk-menu+ #x12)
(defconstant +vk-lwin+ #x5B)
(defconstant +vk-rwin+ #x5C)
(defconstant +vk-shift+ #x10)
(defconstant +vk-control+ #x11)
(defconstant +vk-back+ #x08)
(defconstant +vk-tab+ #x09)
(defconstant +vk-return+ #x0D)
(defconstant +vk-escape+ #x1B)
(defconstant +vk-space+ #x20)
(defconstant +vk-prior+ #x21)
(defconstant +vk-next+ #x22)
(defconstant +vk-end+ #x23)
(defconstant +vk-home+ #x24)
(defconstant +vk-left+ #x25)
(defconstant +vk-up+ #x26)
(defconstant +vk-right+ #x27)
(defconstant +vk-down+ #x28)
(defconstant +vk-delete+ #x2E)
(defconstant +vk-insert+ #x2D)
(defconstant +vk-apps+ #x5D)
(defconstant +vk-f10+ #x79)

(defconstant +wm-setcursor+ #x0020)
(defconstant +wm-getobject+ #x003D)
(defconstant +wm-command+ #x0111)
(defconstant +htclient+ 1)
(defconstant +wm-keydown+ #x0100)
(defconstant +wm-keyup+ #x0101)
(defconstant +wm-char+ #x0102)
(defconstant +wm-syskeydown+ #x0104)
(defconstant +wm-syskeyup+ #x0105)
(defconstant +wm-syschar+ #x0106)

(defconstant +wheel-delta+ 120 "What one notch of a mouse wheel is worth in a wheel message.")

(defconstant +sm-cxdoubleclk+ 36)
(defconstant +sm-cydoubleclk+ 37)

(defconstant +ws-overlappedwindow+ #x00CF0000)
(defconstant +cs-hredraw+ #x0002)
(defconstant +cs-vredraw+ #x0001)
(defconstant +cw-usedefault+ (- #x80000000))
(defconstant +tme-leave+ #x00000002)
(defconstant +swp-nozorder+ #x0004)
(defconstant +swp-noactivate+ #x0010)
(defconstant +spi-getworkarea+ #x0030)

;;; --- helpers ---

(declaim (inline null-pointer-p))
(defun null-pointer-p (pointer)
  (cffi:null-pointer-p pointer))

(declaim (inline hwnd-key))
(defun hwnd-key (hwnd)
  "A window handle as an integer, to key a table with."
  (cffi:pointer-address hwnd))

(defmacro with-wide-string ((var string) &body body)
  "Bind VAR to STRING as a null-terminated UTF-16 string in foreign memory, for BODY."
  `(cffi:with-foreign-string (,var ,string :encoding :utf-16le)
     ,@body))

(defun wide-string (pointer)
  "The null-terminated UTF-16 string at POINTER, as a Lisp string."
  (cffi:foreign-string-to-lisp pointer :encoding :utf-16le))

(defun last-error ()
  (cffi:foreign-funcall "GetLastError" :uint32))

(defun check-win32 (result what)
  "RESULT, or an error naming WHAT and the thread's last error if RESULT is false (zero or a null
pointer)."
  (when (if (cffi:pointerp result) (cffi:null-pointer-p result) (eql result 0))
    (error "~a failed: Windows error ~d." what (last-error)))
  result)

;;; --- windows ---

(defun module-handle ()
  "The process's own module, which window classes are registered for."
  (cffi:foreign-funcall "GetModuleHandleW" :pointer (cffi:null-pointer) :pointer))

(defun arrow-cursor ()
  (cffi:foreign-funcall "LoadCursorW" :pointer (cffi:null-pointer)
                                      :pointer (cffi:make-pointer 32512) ; IDC_ARROW
                                      :pointer))

(defun app-icon ()
  "The icon the program's own file holds as resource 1, where a bundled app has its icon, or a null
pointer, which leaves Windows to show its plain one."
  (cffi:foreign-funcall "LoadIconW" :pointer (module-handle) :pointer (cffi:make-pointer 1)
                                    :pointer))

(defun register-class (name wndproc &key (cursor (arrow-cursor)))
  "Register a window class called NAME whose window procedure is the callback pointer WNDPROC.
Registering a name that is registered already (on a reload) is not an error."
  (cffi:with-foreign-object (class '(:struct wndclassexw))
    (with-wide-string (wide name)
      (setf (cffi:foreign-slot-value class '(:struct wndclassexw) 'size)
            (cffi:foreign-type-size '(:struct wndclassexw))
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'style) (logior +cs-hredraw+ +cs-vredraw+)
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'wndproc) wndproc
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'class-extra) 0
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'window-extra) 0
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'instance) (module-handle)
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'icon) (app-icon)
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'cursor) cursor
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'background) (cffi:null-pointer)
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'menu-name) (cffi:null-pointer)
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'class-name) wide
            (cffi:foreign-slot-value class '(:struct wndclassexw) 'small-icon) (cffi:null-pointer))
      (let ((atom (cffi:foreign-funcall "RegisterClassExW" :pointer class :uint16)))
        (when (and (zerop atom) (/= (last-error) 1410)) ; ERROR_CLASS_ALREADY_EXISTS
          (error "RegisterClassExW of ~s failed: Windows error ~d." name (last-error)))
        name))))

(defun create-window (class-name title &key (width +cw-usedefault+) (height +cw-usedefault+)
                                         (style +ws-overlappedwindow+) message-only)
  "A new window of the class CLASS-NAME, not shown, WIDTH by HEIGHT pixels with its frame; with
MESSAGE-ONLY, a window that is never shown and only takes messages posted to it."
  (with-wide-string (class class-name)
    (with-wide-string (wide-title title)
      (check-win32 (cffi:foreign-funcall "CreateWindowExW"
                                         :uint32 0 :pointer class :pointer wide-title
                                         :uint32 (if message-only 0 style)
                                         :int32 +cw-usedefault+ :int32 +cw-usedefault+
                                         :int32 width :int32 height
                                         :pointer (if message-only
                                                      (cffi:make-pointer (ldb (byte 64 0) -3)) ; HWND_MESSAGE
                                                      (cffi:null-pointer))
                                         :pointer (cffi:null-pointer)
                                         :pointer (module-handle) :pointer (cffi:null-pointer)
                                         :pointer)
                   "CreateWindowExW"))))

(defun destroy-window (hwnd)
  (cffi:foreign-funcall "DestroyWindow" :pointer hwnd :int32))

(defun window-p (hwnd)
  "True if HWND is a window that has not been destroyed."
  (/= 0 (cffi:foreign-funcall "IsWindow" :pointer hwnd :int32)))

(declaim (inline def-window-proc))
(defun def-window-proc (hwnd message wparam lparam)
  (cffi:foreign-funcall "DefWindowProcW" :pointer hwnd :uint32 message :uint64 wparam :int64 lparam
                                         :int64))

(defun show-window (hwnd)
  (cffi:foreign-funcall "ShowWindow" :pointer hwnd :int32 5 :int32)) ; SW_SHOW

(defun set-foreground-window (hwnd)
  (cffi:foreign-funcall "SetForegroundWindow" :pointer hwnd :int32))

(defun keyboard-focus ()
  "The window of this thread that has the keyboard, or a null pointer."
  (cffi:foreign-funcall "GetFocus" :pointer))

(defun active-window ()
  "The active window of this thread, or a null pointer."
  (cffi:foreign-funcall "GetActiveWindow" :pointer))

(defun foreground-window-ours-p ()
  "Whether the window in front belongs to this process."
  (let ((window (cffi:foreign-funcall "GetForegroundWindow" :pointer)))
    (and (not (cffi:null-pointer-p window))
         (cffi:with-foreign-object (process :uint32)
           (cffi:foreign-funcall "GetWindowThreadProcessId" :pointer window :pointer process :uint32)
           (= (cffi:mem-ref process :uint32)
              (cffi:foreign-funcall "GetCurrentProcessId" :uint32))))))

(defun set-window-pos (hwnd x y width height &key (activate t))
  "Move HWND to X, Y and make it WIDTH by HEIGHT, all in pixels of its frame."
  (cffi:foreign-funcall "SetWindowPos" :pointer hwnd :pointer (cffi:null-pointer)
                                       :int32 x :int32 y :int32 width :int32 height
                                       :uint32 (logior +swp-nozorder+ (if activate 0 +swp-noactivate+))
                                       :int32))

(declaim (inline invalidate))
(defun invalidate (hwnd)
  "Mark all of HWND as needing paint, so that its thread gets WM_PAINT when it has nothing else to do.
Safe from any thread."
  (cffi:foreign-funcall "InvalidateRect" :pointer hwnd :pointer (cffi:null-pointer) :int32 0 :int32))

(declaim (inline validate))
(defun validate (hwnd)
  "Mark all of HWND as painted. Without it Windows sends WM_PAINT again for ever."
  (cffi:foreign-funcall "ValidateRect" :pointer hwnd :pointer (cffi:null-pointer) :int32))

(defun post-message (hwnd message &optional (wparam 0) (lparam 0))
  "Post MESSAGE to HWND's thread's queue and return at once; true if it was posted. Safe from any
thread."
  (/= 0 (cffi:foreign-funcall "PostMessageW" :pointer hwnd :uint32 message :uint64 wparam
                                              :int64 lparam :int32)))

(defun post-quit-message ()
  (cffi:foreign-funcall "PostQuitMessage" :int32 0 :void))

(defun get-message (msg)
  "Wait for the next message of the calling thread's queue and put it in MSG: 1 for a message, 0 for
WM_QUIT, -1 for an error."
  (cffi:foreign-funcall "GetMessageW" :pointer msg :pointer (cffi:null-pointer) :uint32 0 :uint32 0
                                      :int32))

(defun translate-message (msg)
  (cffi:foreign-funcall "TranslateMessage" :pointer msg :int32))

(defun dispatch-message (msg)
  (cffi:foreign-funcall "DispatchMessageW" :pointer msg :int64))

(defun client-size (hwnd)
  "The width and height of HWND's client area, in pixels, as two values."
  (cffi:with-foreign-object (r '(:struct rect))
    (cffi:foreign-funcall "GetClientRect" :pointer hwnd :pointer r :int32)
    (cffi:with-foreign-slots ((left top right bottom) r (:struct rect))
      (values (- right left) (- bottom top)))))

(defun window-rect (hwnd)
  "HWND's frame on the screen, in pixels: left, top, width and height."
  (cffi:with-foreign-object (r '(:struct rect))
    (cffi:foreign-funcall "GetWindowRect" :pointer hwnd :pointer r :int32)
    (cffi:with-foreign-slots ((left top right bottom) r (:struct rect))
      (values left top (- right left) (- bottom top)))))

(defun rect-at (pointer)
  "The RECT at POINTER, as four values: left, top, width and height."
  (cffi:with-foreign-slots ((left top right bottom) pointer (:struct rect))
    (values left top (- right left) (- bottom top))))

(defun screen-to-client (hwnd x y)
  "The screen point X, Y in HWND's client area, as two values."
  (cffi:with-foreign-object (p '(:struct point))
    (setf (cffi:foreign-slot-value p '(:struct point) 'x) x
          (cffi:foreign-slot-value p '(:struct point) 'y) y)
    (cffi:foreign-funcall "ScreenToClient" :pointer hwnd :pointer p :int32)
    (values (cffi:foreign-slot-value p '(:struct point) 'x)
            (cffi:foreign-slot-value p '(:struct point) 'y))))

(defun client-to-screen (hwnd x y)
  "The point X, Y of HWND's client area on the screen, as two values."
  (cffi:with-foreign-object (p '(:struct point))
    (setf (cffi:foreign-slot-value p '(:struct point) 'x) x
          (cffi:foreign-slot-value p '(:struct point) 'y) y)
    (cffi:foreign-funcall "ClientToScreen" :pointer hwnd :pointer p :int32)
    (values (cffi:foreign-slot-value p '(:struct point) 'x)
            (cffi:foreign-slot-value p '(:struct point) 'y))))

(defun adjust-window-rect (width height dpi)
  "How wide and high a window of the usual style must be, frame and all, for a client area of WIDTH
by HEIGHT pixels on a screen of DPI."
  (cffi:with-foreign-object (r '(:struct rect))
    (setf (cffi:foreign-slot-value r '(:struct rect) 'left) 0
          (cffi:foreign-slot-value r '(:struct rect) 'top) 0
          (cffi:foreign-slot-value r '(:struct rect) 'right) width
          (cffi:foreign-slot-value r '(:struct rect) 'bottom) height)
    (cffi:foreign-funcall "AdjustWindowRectExForDpi" :pointer r :uint32 +ws-overlappedwindow+
                                                     :int32 0 :uint32 0 :uint32 dpi :int32)
    (cffi:with-foreign-slots ((left top right bottom) r (:struct rect))
      (values (- right left) (- bottom top)))))

(defun window-dpi (hwnd)
  "The dots per inch of the screen HWND is on: 96 at 100%, 192 at 200%."
  (cffi:foreign-funcall "GetDpiForWindow" :pointer hwnd :uint32))

(defun set-process-dpi-aware ()
  "Have Windows give this process real pixels on every screen, and tell its windows when their
screen's scale changes (per-monitor awareness, version 2), instead of stretching what they draw.
True if it did; false if the process's awareness was set already, which it can be only once."
  (/= 0 (cffi:foreign-funcall "SetProcessDpiAwarenessContext"
                              :pointer (cffi:make-pointer (ldb (byte 64 0) -4)) :int32)))

(defun work-area ()
  "The part of the primary screen that windows go in (without the taskbar), in pixels: left, top,
width and height."
  (cffi:with-foreign-object (r '(:struct rect))
    (cffi:foreign-funcall "SystemParametersInfoW" :uint32 +spi-getworkarea+ :uint32 0 :pointer r
                                                  :uint32 0 :int32)
    (cffi:with-foreign-slots ((left top right bottom) r (:struct rect))
      (values left top (- right left) (- bottom top)))))

(defun set-capture (hwnd)
  (cffi:foreign-funcall "SetCapture" :pointer hwnd :pointer))

(defun release-capture ()
  (cffi:foreign-funcall "ReleaseCapture" :int32))

(defun track-mouse-leave (hwnd)
  "Ask for WM_MOUSELEAVE when the pointer next leaves HWND."
  (cffi:with-foreign-object (track '(:struct trackmouseevent))
    (setf (cffi:foreign-slot-value track '(:struct trackmouseevent) 'size)
          (cffi:foreign-type-size '(:struct trackmouseevent))
          (cffi:foreign-slot-value track '(:struct trackmouseevent) 'flags) +tme-leave+
          (cffi:foreign-slot-value track '(:struct trackmouseevent) 'hwnd) hwnd
          (cffi:foreign-slot-value track '(:struct trackmouseevent) 'hover-time) 0)
    (cffi:foreign-funcall "TrackMouseEvent" :pointer track :int32)))

(defun key-down-p (virtual-key)
  "True if the key VIRTUAL-KEY was down when the message being handled was posted."
  (minusp (cffi:foreign-funcall "GetKeyState" :int32 virtual-key :int16)))

(defun double-click-time ()
  "The most milliseconds between the presses of a double click."
  (cffi:foreign-funcall "GetDoubleClickTime" :uint32))

(defun system-metric (index)
  (cffi:foreign-funcall "GetSystemMetrics" :int32 index :int32))

(defun screen-pixel (x y)
  "The colour on the screen at the pixel X, Y, as three values: red, green and blue, 0 to 255. What a
person sees there, with every window composed."
  (let ((dc (cffi:foreign-funcall "GetDC" :pointer (cffi:null-pointer) :pointer)))
    (unwind-protect
         (let ((color (cffi:foreign-funcall "GetPixel" :pointer dc :int32 x :int32 y :uint32)))
           (values (ldb (byte 8 0) color) (ldb (byte 8 8) color) (ldb (byte 8 16) color)))
      (cffi:foreign-funcall "ReleaseDC" :pointer (cffi:null-pointer) :pointer dc :int32))))

(defun key-text (virtual-key scan-code &key shift-only)
  "What the key VIRTUAL-KEY (at SCAN-CODE) types in the keyboard's layout, as a string, or NIL if it
types nothing: with the modifiers held now, or, if SHIFT-ONLY, with Shift alone if it is held (what
the key is, as a shortcut, whatever Control and Alt do to it). A dead key gives the character it
would put by itself. The keyboard's state, with a dead key pressed before, is left as it is (flag 4,
Windows 10 1607 and later), so the WM_CHAR that TranslateMessage makes of the key is not changed."
  (cffi:with-foreign-objects ((state :uint8 256) (buffer :uint16 8))
    (if shift-only
        (progn
          (dotimes (i 256) (setf (cffi:mem-aref state :uint8 i) 0))
          (when (key-down-p +vk-shift+)
            (setf (cffi:mem-aref state :uint8 +vk-shift+) #x80)))
        (cffi:foreign-funcall "GetKeyboardState" :pointer state :int32))
    (let ((count (cffi:foreign-funcall "ToUnicodeEx" :uint32 virtual-key :uint32 scan-code
                                       :pointer state :pointer buffer :int32 8 :uint32 4
                                       :pointer (cffi:foreign-funcall "GetKeyboardLayout" :uint32 0
                                                                      :pointer)
                                       :int32)))
      (when (/= count 0)
        (let ((units (loop :for i :below (min 8 (abs count))
                           :collect (cffi:mem-aref buffer :uint16 i))))
          (with-output-to-string (out)
            (loop :while units
                  :do (let ((unit (pop units)))
                        (if (and (<= #xD800 unit #xDBFF) units (<= #xDC00 (first units) #xDFFF))
                            (write-char (code-char (+ #x10000 (ash (- unit #xD800) 10)
                                                      (- (pop units) #xDC00)))
                                        out)
                            (write-char (code-char unit) out))))))))))
