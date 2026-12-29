(defpackage #:almighty-bolt/platform/linux/window
  (:use #:cl)
  (:local-nicknames (#:posix #:almighty-bolt/platform/linux/posix)
                    (#:ui-queue #:almighty-bolt/platform/linux/ui-queue)
                    (#:wayland #:almighty-bolt/platform/linux/wayland)
                    (#:xkb #:almighty-bolt/platform/linux/xkb)
                    (#:clipboard #:almighty-bolt/platform/linux/clipboard)
                    (#:ime #:almighty-bolt/platform/linux/ime)
                    (#:clock #:almighty-bolt/clock)
                    (#:event #:almighty-bolt/event)
                    (#:identity #:almighty-bolt/identity))
  (:export #:open-session
           #:close-session
           #:session
           #:current-session
           #:session-clipboard
           #:session-serial
           #:display-pointer
           #:dispatch
           #:wait-list
           #:handle-ready
           #:draw-windows
           #:draw-timeout
           #:window
           #:make-window
           #:window-surface
           #:window-egl-window
           #:window-scale
           #:window-size
           #:window-pixel-size
           #:window-focused-p
           #:window-configured-p
           #:request-redraw
           #:request-frame-callback
           #:set-window-cursor
           #:set-window-parent
           #:show-window
           #:close-window
           #:destroy-window-now
           #:update-input-method
           #:end-composition
           #:export-window
           #:release-export))

(in-package #:almighty-bolt/platform/linux/window)

;;; A window on Wayland, its input, and the connection they share. A window is a wl_surface given a
;;; frame by libdecor, which draws decorations where the compositor does not (GNOME) and asks for the
;;; compositor's own where it does (KDE, Sway), so that the client area is the app's and nothing else
;;; is, as a Mac's view and a Win32 window's client area are. Its size is in points (surface
;;; coordinates) and its buffer in pixels, points times its scale; with wp_fractional_scale_v1 and
;;; wp_viewporter the scale may be a fraction (1.25), and without them it is the whole one the
;;; compositor or its outputs say.
;;;
;;; A window is drawn when it asks to be (REQUEST-REDRAW) and the compositor has said that the last
;;; frame has been taken (a frame callback), so an idle window draws nothing; one that the compositor
;;; shows nowhere is drawn once a second while it asks. The loop (src/platform/linux/host.lisp) asks
;;; here for what to poll, what to dispatch and what to draw. Everything runs on the windows' thread.

;;; --- libdecor, libwayland-egl, libwayland-cursor ---

(cffi:define-foreign-library libdecor (:unix "libdecor-0.so.0"))
(cffi:use-foreign-library libdecor)
(cffi:define-foreign-library wayland-egl (:unix "libwayland-egl.so.1"))
(cffi:use-foreign-library wayland-egl)
(cffi:define-foreign-library wayland-cursor (:unix "libwayland-cursor.so.0"))
(cffi:use-foreign-library wayland-cursor)

(cffi:defcfun ("libdecor_new" decor-new) :pointer (display :pointer) (interface :pointer))
(cffi:defcfun ("libdecor_unref" decor-unref) :void (context :pointer))
(cffi:defcfun ("libdecor_get_fd" decor-get-fd) :int (context :pointer))
(cffi:defcfun ("libdecor_dispatch" decor-dispatch) :int (context :pointer) (timeout :int))
(cffi:defcfun ("libdecor_decorate" decor-decorate) :pointer
  (context :pointer) (surface :pointer) (interface :pointer) (data :pointer))
(cffi:defcfun ("libdecor_frame_unref" frame-unref) :void (frame :pointer))
(cffi:defcfun ("libdecor_frame_set_title" frame-set-title) :void (frame :pointer) (title :string))
(cffi:defcfun ("libdecor_frame_set_app_id" frame-set-app-id) :void (frame :pointer) (id :string))
(cffi:defcfun ("libdecor_frame_set_parent" frame-set-parent) :void (frame :pointer) (parent :pointer))
(cffi:defcfun ("libdecor_frame_map" frame-map) :void (frame :pointer))
(cffi:defcfun ("libdecor_frame_commit" frame-commit) :void
  (frame :pointer) (state :pointer) (configuration :pointer))
(cffi:defcfun ("libdecor_state_new" state-new) :pointer (width :int) (height :int))
(cffi:defcfun ("libdecor_state_free" state-free) :void (state :pointer))
(cffi:defcfun ("libdecor_configuration_get_content_size" configuration-content-size) :uint8
  (configuration :pointer) (frame :pointer) (width :pointer) (height :pointer))

(cffi:defcfun ("wl_egl_window_create" egl-window-create) :pointer (surface :pointer) (width :int) (height :int))
(cffi:defcfun ("wl_egl_window_resize" egl-window-resize) :void
  (window :pointer) (width :int) (height :int) (dx :int) (dy :int))
(cffi:defcfun ("wl_egl_window_destroy" egl-window-destroy) :void (window :pointer))

(cffi:defcfun ("wl_cursor_theme_load" cursor-theme-load) :pointer (name :pointer) (size :int) (shm :pointer))
(cffi:defcfun ("wl_cursor_theme_destroy" cursor-theme-destroy) :void (theme :pointer))
(cffi:defcfun ("wl_cursor_theme_get_cursor" cursor-theme-get) :pointer (theme :pointer) (name :string))
(cffi:defcfun ("wl_cursor_image_get_buffer" cursor-image-buffer) :pointer (image :pointer))

;;; --- the structures ---

(defconstant +callback-patience-ns+ 1000000000
  "How long a window waits for the compositor to say it may draw before it draws anyway: a window
shown nowhere is told nothing.")

(defstruct (window (:constructor %make-window))
  (id 0 :type fixnum :read-only t)
  (surface nil)
  (egl-window nil)
  (frame nil)
  (viewport nil)
  (fraction nil)
  ;; The size in points.
  (width 1 :type fixnum)
  (height 1 :type fixnum)
  ;; Pixels a point, and what each way of learning it has last said.
  (scale 1d0 :type double-float)
  (preferred-fraction nil)
  (preferred-integer nil)
  (entered '())
  ;; True once the compositor has configured the frame, and after it has been asked to show it.
  (configured nil)
  (mapped nil)
  (needs-draw nil)
  ;; The frame callback waited for, or NIL, and when it was asked.
  (callback nil)
  (callback-time 0 :type (unsigned-byte 62))
  (closed nil)
  (cursor :arrow :type keyword)
  (event-handler (constantly nil) :type function)
  (on-draw (constantly nil) :type function)
  (on-close (constantly nil) :type function)
  ;; Called with no arguments: true while the app takes text, when a key that types is given to it as
  ;; text and not as a key, and then the caret's x, y, width and height in points.
  (text-input (constantly nil) :type function))

(defstruct (session (:constructor %make-session (connection)))
  (connection nil :read-only t)
  (compositor nil)
  (shm nil)
  (seat nil)
  (seat-version 0)
  (pointer nil)
  (keyboard nil)
  (viewporter nil)
  (fraction-manager nil)
  (cursor-manager nil)
  (cursor-device nil)
  (data-manager nil)
  (ime-manager nil)
  (ime nil)
  (exporter nil)
  (xkb nil)
  (clipboard nil)
  (decor nil)
  ;; (proxy . scale) for each output.
  (outputs '())
  (windows '())
  (surfaces (make-hash-table))
  (ids (make-hash-table))
  (next-id 0)
  ;; The window the pointer is over, and the one with the keyboard.
  (pointer-window nil)
  (keyboard-window nil)
  ;; The serial of the latest key or press, and of the latest entry of the pointer.
  (serial 0)
  (enter-serial 0)
  ;; True while Alt is down and nothing else has been done since it went down: a tap of Alt.
  (alt-alone nil)
  ;; The pointer: where it is, in points, and what is held.
  (x 0d0 :type double-float)
  (y 0d0 :type double-float)
  (buttons 0 :type (unsigned-byte 8))
  ;; The last press, to count clicks.
  (press-time 0)
  (press-x 0d0)
  (press-y 0d0)
  (press-button nil)
  (clicks 0 :type (unsigned-byte 8))
  ;; The wheel, gathered until the pointer's frame.
  (axis-x 0d0)
  (axis-y 0d0)
  (steps-x 0d0)
  (steps-y 0d0)
  (axis-source nil)
  ;; Key repeat.
  (repeat-fd nil)
  (repeat-rate 25)
  (repeat-delay 600)
  (repeat-code nil)
  ;; The cursor theme, when the compositor has no wp_cursor_shape.
  (theme nil)
  (theme-scale 0)
  (cursor-surface nil))

(defvar *session* nil "The connection and its windows, while the loop runs.")

(defun current-session ()
  *session*)

(defun session-connection-display (session)
  (wayland:connection-display (session-connection session)))

(defun display-pointer ()
  "The wl_display the windows are on, which EGL draws to."
  (session-connection-display *session*))

;;; --- events ---

(defun deliver (window event)
  (funcall (window-event-handler window) event))

(defun modifiers (session)
  (xkb:modifiers (session-xkb session)))

(defun pointer-event (session window kind &key button (click-count 0))
  (deliver window (event:make-pointer-event :timestamp (clock:now-ns) :kind kind
                                            :x (session-x session) :y (session-y session)
                                            :button button :buttons (session-buttons session)
                                            :modifiers (modifiers session) :click-count click-count)))

;;; --- the pointer's shape ---

(defun shape-number (cursor)
  "wp_cursor_shape_device_v1's number for CURSOR, one of the context's +CURSORS+."
  (ecase cursor
    (:arrow 1)
    (:pointing-hand 4)
    (:crosshair 8)
    (:text 9)
    (:not-allowed 15)
    (:open-hand 16)
    (:closed-hand 17)
    (:resize-left-right 26)
    (:resize-up-down 27)))

(defun cursor-names (cursor)
  "The names a cursor theme may call CURSOR, the standard one first."
  (ecase cursor
    (:arrow '("default" "left_ptr"))
    (:pointing-hand '("pointer" "hand2"))
    (:crosshair '("crosshair" "cross"))
    (:text '("text" "xterm"))
    (:not-allowed '("not-allowed" "crossed_circle"))
    (:open-hand '("grab" "openhand" "fleur"))
    (:closed-hand '("grabbing" "closedhand" "fleur"))
    (:resize-left-right '("ew-resize" "sb_h_double_arrow"))
    (:resize-up-down '("ns-resize" "sb_v_double_arrow"))))

(defun load-theme (session scale)
  (unless (and (session-theme session) (= scale (session-theme-scale session)))
    (when (session-theme session)
      (cursor-theme-destroy (session-theme session)))
    (let ((name (sb-ext:posix-getenv "XCURSOR_THEME"))
          (size (or (parse-integer (or (sb-ext:posix-getenv "XCURSOR_SIZE") "") :junk-allowed t) 24)))
      (flet ((load-named (pointer)
               (cursor-theme-load pointer (* size scale) (wayland:proxy-pointer (session-shm session)))))
        (let ((theme (if name
                         (cffi:with-foreign-string (pointer name)
                           (load-named pointer))
                         (load-named (cffi:null-pointer)))))
          (setf (session-theme session) (and (not (cffi:null-pointer-p theme)) theme)
                (session-theme-scale session) scale)))))
  (session-theme session))

(defun themed-cursor (session window)
  "Give the pointer the window's cursor from the theme, when the compositor has no cursor shapes."
  (when (and (session-shm session) (session-compositor session))
    (let* ((scale (max 1 (ceiling (window-scale window))))
           (theme (load-theme session scale))
           (cursor (and theme
                        (loop :for name :in (cursor-names (window-cursor window))
                              :for found := (cursor-theme-get theme name)
                              :unless (cffi:null-pointer-p found)
                                :return found))))
      (when cursor
        ;; struct wl_cursor: image_count, images, name; wl_cursor_image: width, height, hotspot.
        (let* ((images (cffi:mem-ref cursor :pointer (cffi:foreign-type-size :pointer)))
               (image (cffi:mem-ref images :pointer))
               (width (cffi:mem-aref image :uint32 0))
               (height (cffi:mem-aref image :uint32 1))
               (hot-x (cffi:mem-aref image :uint32 2))
               (hot-y (cffi:mem-aref image :uint32 3))
               (surface (or (session-cursor-surface session)
                            (setf (session-cursor-surface session)
                                  (wayland:request (session-compositor session) 0)))))
          (wayland:request surface 1 (cursor-image-buffer image) 0 0) ; attach
          (wayland:request surface 8 scale)                           ; set_buffer_scale
          (wayland:request surface 2 0 0 width height)                ; damage
          (wayland:request surface 6)                                 ; commit
          ;; wl_pointer.set_cursor
          (wayland:request (session-pointer session) 0 (session-enter-serial session) surface
                           (floor hot-x scale) (floor hot-y scale)))))))

(defun apply-cursor (session window)
  (when (and (session-pointer session) (eq window (session-pointer-window session)))
    (if (session-cursor-device session)
        ;; set_shape
        (wayland:request (session-cursor-device session) 1 (session-enter-serial session)
                         (shape-number (window-cursor window)))
        (themed-cursor session window))))

(defun set-window-cursor (window cursor)
  "Give the pointer the shape CURSOR over WINDOW: at once if it is over it now, and whenever it comes
over it after."
  (unless (eq cursor (window-cursor window))
    (setf (window-cursor window) cursor)
    (apply-cursor *session* window)))

;;; --- clicks ---

(defun count-click (session button)
  "The click count of a press of BUTTON here and now: one more than the last press's if it was of the
same button, near enough and soon enough to make a double click, and otherwise 1."
  (let ((now (clock:now-ns)))
    (setf (session-clicks session)
          (if (and (eql button (session-press-button session))
                   (<= (- now (session-press-time session)) 400000000)
                   (<= (abs (- (session-x session) (session-press-x session))) 4)
                   (<= (abs (- (session-y session) (session-press-y session))) 4))
              (min 255 (1+ (session-clicks session)))
              1)
          (session-press-time session) now
          (session-press-x session) (session-x session)
          (session-press-y session) (session-y session)
          (session-press-button session) button)
    (session-clicks session)))

;;; --- the pointer ---

(defun surface-window (session surface)
  "The window whose surface is SURFACE, a proxy or a pointer, or NIL (a decoration's)."
  (and surface
       (gethash (cffi:pointer-address (if (wayland:proxy-p surface) (wayland:proxy-pointer surface) surface))
                (session-surfaces session))))

(defun press (session window button state)
  (setf (session-alt-alone session) nil)
  (let ((bit (ecase button (0 1) (1 2) (2 4))))
    (if (= state 1)
        (progn (setf (session-buttons session) (logior (session-buttons session) bit))
               (pointer-event session window :down :button button :click-count (count-click session button)))
        (progn (setf (session-buttons session) (logandc2 (session-buttons session) bit))
               (pointer-event session window :up :button button :click-count (session-clicks session))))))

(defun emit-wheel (session window)
  "The wheel event of what the pointer's frame gathered. Wayland counts down and right as positive; the
library's deltas are the way the content moves, the other way."
  (let ((steps (not (and (zerop (session-steps-x session)) (zerop (session-steps-y session)))))
        (points (not (and (zerop (session-axis-x session)) (zerop (session-axis-y session))))))
    (when (or steps points)
      ;; A wheel says its notches (value120, or discrete steps); a finger or a continuous source gives
      ;; points.
      (let ((precise (not (and steps (not (member (session-axis-source session) '(1 2))))))
            (dx 0d0)
            (dy 0d0))
        (cond ((not precise)
               (setf dx (- (session-steps-x session))
                     dy (- (session-steps-y session))))
              (t (setf dx (- (session-axis-x session))
                       dy (- (session-axis-y session)))))
        ;; A wheel on a compositor that says no steps: ten points a notch, as most send.
        (when (and precise (eql (session-axis-source session) 0))
          (setf precise nil
                dx (/ dx 10d0)
                dy (/ dy 10d0)))
        (deliver window (event:make-wheel-event :timestamp (clock:now-ns)
                                                :x (session-x session) :y (session-y session)
                                                :dx (float dx 1d0) :dy (float dy 1d0)
                                                :precise-p precise
                                                :modifiers (modifiers session))))))
  (setf (session-axis-x session) 0d0 (session-axis-y session) 0d0
        (session-steps-x session) 0d0 (session-steps-y session) 0d0
        (session-axis-source session) nil))

(defun pointer-handler (session)
  (lambda (pointer opcode arguments)
    (declare (ignore pointer))
    (let ((window (session-pointer-window session)))
      (case opcode
        ;; enter: serial, surface, x, y
        (0 (destructuring-bind (serial surface x y) arguments
             (let ((window (surface-window session surface)))
               (setf (session-pointer-window session) window
                     (session-enter-serial session) serial)
               (when window
                 (setf (session-x session) x
                       (session-y session) y)
                 (apply-cursor session window)
                 (pointer-event session window :enter)
                 (pointer-event session window :move)))))
        ;; leave
        (1 (when window
             (setf (session-buttons session) 0)
             (pointer-event session window :leave))
           (setf (session-pointer-window session) nil))
        ;; motion: time, x, y
        (2 (when window
             (setf (session-x session) (second arguments)
                   (session-y session) (third arguments))
             (pointer-event session window :move)))
        ;; button: serial, time, button, state
        (3 (destructuring-bind (serial time code state) arguments
             (declare (ignore time))
             (setf (session-serial session) serial)
             (let ((button (case code (#x110 0) (#x111 1) (#x112 2))))
               (when (and window button)
                 (press session window button state)))))
        ;; axis: time, axis (0 vertical, 1 horizontal), value
        (4 (destructuring-bind (time axis value) arguments
             (declare (ignore time))
             (if (= axis 0)
                 (incf (session-axis-y session) value)
                 (incf (session-axis-x session) value))
             (when (and window (< (session-seat-version session) 5))
               (emit-wheel session window))))
        ;; frame
        (5 (when window
             (emit-wheel session window)))
        ;; axis_source
        (6 (setf (session-axis-source session) (first arguments)))
        ;; axis_discrete, in steps, sent by compositors older than value120
        (8 (destructuring-bind (axis steps) arguments
             (if (= axis 0)
                 (incf (session-steps-y session) steps)
                 (incf (session-steps-x session) steps))))
        ;; axis_value120, in 120ths of a step
        (9 (destructuring-bind (axis value) arguments
             (if (= axis 0)
                 (incf (session-steps-y session) (/ value 120d0))
                 (incf (session-steps-x session) (/ value 120d0)))))))))

;;; --- the keyboard ---

(defun alt-tap (session window code state)
  "A press and release of Alt with nothing between, and no other modifier held, opens the menu bar,
as F10 does."
  (let ((alt (member (xkb:key-sym (session-xkb session) code) '(#xffe9 #xffea)))) ; Alt_L, Alt_R
    (cond ((= state 1)
           (setf (session-alt-alone session)
                 (and alt (zerop (logandc2 (modifiers session) event:+modifier-alt+)))))
          ((and alt (session-alt-alone session))
           (setf (session-alt-alone session) nil)
           (deliver window (event:make-key-event :timestamp (clock:now-ns) :kind :down
                                                 :physical-key 0 :logical-key event:+key-f10+
                                                 :modifiers 0))))))

(defun process-key (session window code kind &key repeat)
  "The key CODE (XKB's) going KIND, :down or :up. Its logical key is what the key types with Shift
alone, as on macOS with Command held. While the app takes text, a key that types with no Control, Alt
or Super held goes to it as the text it types (through the Compose sequences), and not as a key, as a
Mac's view gives it to the input method; a key that is a command (an arrow, Return, a shortcut) goes as
a key."
  (let ((xkb (session-xkb session)))
    (when (xkb:keyboard-keymap-loaded-p xkb)
      (let* ((sym (xkb:key-sym xkb code))
             (named (xkb:named-key sym))
             (modifiers (xkb:modifiers xkb))
             (command (event:command-modifiers-p modifiers))
             (logical (or named (xkb:logical-key xkb code
                                                 :shift (event:modifier-down-p modifiers event:+modifier-shift+)
                                                 :command command))))
        (flet ((key ()
                 (deliver window (event:make-key-event :timestamp (clock:now-ns) :kind kind
                                                       :physical-key (ldb (byte 16 0) (max 0 (- code 8)))
                                                       :logical-key logical
                                                       :modifiers modifiers
                                                       :repeat-p repeat)))
               (text (string)
                 (deliver window (event:make-text-input-event :timestamp (clock:now-ns) :text string))))
          (cond ((not (and (eq kind :down) (not command) (funcall (window-text-input window))))
                 (key))
                (named
                 (xkb:reset-compose xkb)
                 (key))
                (t
                 (let ((composed (xkb:compose-key xkb sym)))
                   (case composed
                     ((:composing :cancelled))
                     (:none (let ((string (xkb:key-text xkb code)))
                              (if string (text string) (key))))
                     (t (text composed)))))))))))

(defun stop-repeat (session)
  (setf (session-repeat-code session) nil)
  (posix:disarm-timerfd (session-repeat-fd session)))

(defun start-repeat (session code)
  (if (and (plusp (session-repeat-rate session))
           (xkb:key-repeats-p (session-xkb session) code))
      (progn (setf (session-repeat-code session) code)
             (posix:arm-timerfd (session-repeat-fd session)
                                (/ (session-repeat-delay session) 1000)
                                (/ 1 (session-repeat-rate session))))
      (stop-repeat session)))

(defun keyboard-handler (session)
  (lambda (keyboard opcode arguments)
    (declare (ignore keyboard))
    (case opcode
      ;; keymap: format (1 is XKB text), descriptor, size
      (0 (destructuring-bind (format fd size) arguments
           (if (= format 1)
               (xkb:load-keymap (session-xkb session) fd size)
               (posix:close-fd fd))))
      ;; enter: serial, surface, keys held
      (1 (destructuring-bind (serial surface keys) arguments
           (declare (ignore keys))
           (let ((window (surface-window session surface)))
             (setf (session-keyboard-window session) window
                   (session-serial session) serial)
             (when window
               (deliver window (event:make-focus-event :timestamp (clock:now-ns) :focused-p t))))))
      ;; leave
      (2 (let ((window (session-keyboard-window session)))
           (stop-repeat session)
           (xkb:reset-compose (session-xkb session))
           (setf (session-alt-alone session) nil
                 (session-keyboard-window session) nil)
           (when window
             (deliver window (event:make-focus-event :timestamp (clock:now-ns) :focused-p nil)))))
      ;; key: serial, time, evdev code, state (1 pressed)
      (3 (destructuring-bind (serial time key state) arguments
           (declare (ignore time))
           (let ((window (session-keyboard-window session))
                 (code (+ key 8)))
             (when (= state 1)
               (setf (session-serial session) serial))
             (when window
               (cond ((= state 1)
                      (start-repeat session code)
                      (process-key session window code :down))
                     (t (when (eql code (session-repeat-code session))
                          (stop-repeat session))
                        (process-key session window code :up)))
               (when (xkb:keyboard-keymap-loaded-p (session-xkb session))
                 (alt-tap session window code state))))))
      ;; modifiers: serial, depressed, latched, locked, group
      (4 (destructuring-bind (serial depressed latched locked group) arguments
           (declare (ignore serial))
           (xkb:update-modifiers (session-xkb session) depressed latched locked group)))
      ;; repeat_info: keys a second, milliseconds before the first
      (5 (destructuring-bind (rate delay) arguments
           (setf (session-repeat-rate session) rate
                 (session-repeat-delay session) delay))))))

(defun repeat-key (session)
  "The repeat timer has expired: the key held goes down again."
  (posix:drain-fd (session-repeat-fd session))
  (let ((window (session-keyboard-window session))
        (code (session-repeat-code session)))
    (when (and window code)
      (process-key session window code :down :repeat t))))

;;; --- size and scale ---

(defun window-size (window)
  "The width and height of WINDOW's client area, in points, as two values."
  (values (window-width window) (window-height window)))

(defun window-pixel-size (window)
  "The width and height of WINDOW's buffer, in pixels, as two values."
  (values (max 1 (round (* (window-width window) (window-scale window))))
          (max 1 (round (* (window-height window) (window-scale window))))))

(defun apply-size (session window)
  "Give the window's buffer and surface the size and scale it has."
  (multiple-value-bind (pixel-width pixel-height) (window-pixel-size window)
    (egl-window-resize (window-egl-window window) pixel-width pixel-height 0 0)
    (cond ((window-viewport window)
           ;; wp_viewport.set_destination: the size in points the buffer is shown at.
           (wayland:request (window-viewport window) 2 (window-width window) (window-height window)))
          (t (wayland:request (window-surface window) 8 (max 1 (round (window-scale window))))))
    ;; Everything is opaque, so the compositor need not draw what is behind.
    (let ((region (wayland:request (session-compositor session) 1))) ; create_region
      (wayland:request region 1 0 0 (window-width window) (window-height window)) ; add
      (wayland:request (window-surface window) 4 region)                          ; set_opaque_region
      (wayland:destroy region 0))))

(defun resize-event (window)
  (deliver window (event:make-resize-event :timestamp (clock:now-ns)
                                           :width (float (window-width window) 1d0)
                                           :height (float (window-height window) 1d0))))

(defun best-scale (session window)
  (or (and (window-fraction window) (window-preferred-fraction window))
      (window-preferred-integer window)
      (loop :for (output . scale) :in (session-outputs session)
            :when (member output (window-entered window))
              :maximize scale :into entered
            :maximize scale :into all
            :finally (return (float (if (plusp entered) entered (max 1 all)) 1d0)))))

(defun rescale (session window)
  (let ((scale (float (best-scale session window) 1d0)))
    (unless (= scale (window-scale window))
      (setf (window-scale window) scale)
      (apply-size session window)
      (deliver window (event:make-scale-event :timestamp (clock:now-ns) :scale scale))
      (setf (window-needs-draw window) t))))

;;; --- libdecor's frame ---

(defun window-of-data (data)
  (and *session* (gethash (cffi:pointer-address data) (session-ids *session*))))

(defmacro decor-callback (name ((window data) &rest arguments) &body body)
  "A callback of libdecor's frame interface, with WINDOW bound from its user data; an error must not
unwind into libdecor's frames."
  `(cffi:defcallback ,name :void ,arguments
     (declare (ignorable ,@(mapcar #'first arguments)))
     (handler-case
         (let ((,window (window-of-data ,data)))
           (declare (ignorable ,window))
           (when ,window
             ,@body))
       (serious-condition (condition)
         (let ((*print-pretty* nil))
           (format *error-output* "~&Error in ~a: ~a~%" ',name condition))
         (finish-output *error-output*)))))

(decor-callback on-configure ((window data) (frame :pointer) (configuration :pointer) (data :pointer))
  (let ((session *session*))
    (cffi:with-foreign-objects ((width :int) (height :int))
      ;; A configuration that names no size (the first) keeps the window's.
      (let ((named (/= 0 (configuration-content-size configuration frame width height))))
        (let ((new-width (max 1 (if named (cffi:mem-ref width :int) (window-width window))))
              (new-height (max 1 (if named (cffi:mem-ref height :int) (window-height window))))
              (first (not (window-configured window))))
          (let ((state (state-new new-width new-height)))
            (frame-commit frame state configuration)
            (state-free state))
          (setf (window-configured window) t)
          (when (or first (/= new-width (window-width window)) (/= new-height (window-height window)))
            (setf (window-width window) new-width
                  (window-height window) new-height)
            (apply-size session window)
            (resize-event window))
          ;; The configuration is acknowledged, and takes effect with the next commit of the surface.
          (setf (window-needs-draw window) t))))))

(decor-callback on-close-request ((window data) (frame :pointer) (data :pointer))
  (close-window window))

(decor-callback on-commit ((window data) (frame :pointer) (data :pointer))
  (wayland:request (window-surface window) 6)
  (setf (window-needs-draw window) t))

(decor-callback on-dismiss-popup ((window data) (frame :pointer) (seat :pointer) (data :pointer))
  nil)

(cffi:defcallback on-decor-error :void ((context :pointer) (error :int) (message :string))
  (declare (ignore context))
  (format *error-output* "~&libdecor error ~d: ~a~%" error message)
  (finish-output *error-output*))

(defun function-table (&rest functions)
  "A struct of FUNCTIONS, callbacks, with room after them for those libdecor has reserved."
  (let ((table (cffi:foreign-alloc :pointer :count 16 :initial-element (cffi:null-pointer))))
    (loop :for function :in functions
          :for i :from 0
          :do (setf (cffi:mem-aref table :pointer i) function))
    table))

(defvar *frame-interface* nil)
(defvar *decor-interface* nil)

(defun forget-interfaces ()
  (setf *frame-interface* nil
        *decor-interface* nil))

(pushnew 'forget-interfaces sb-ext:*save-hooks*)

;;; --- surfaces and outputs ---

(defun surface-handler (session window)
  (lambda (surface opcode arguments)
    (declare (ignore surface))
    (case opcode
      ;; enter, leave: an output
      (0 (pushnew (first arguments) (window-entered window))
         (rescale session window))
      (1 (setf (window-entered window) (remove (first arguments) (window-entered window)))
         (rescale session window))
      ;; preferred_buffer_scale
      (2 (setf (window-preferred-integer window) (float (first arguments) 1d0))
         (rescale session window)))))

(defun add-output (session entry)
  (let* ((output (wayland:bind (session-connection session) "wl_output" 3 entry))
         (record (cons output 1d0)))
    (push record (session-outputs session))
    (wayland:listen-to output
                       (lambda (output opcode arguments)
                         (declare (ignore output))
                         ;; scale
                         (when (= opcode 3)
                           (setf (cdr record) (float (first arguments) 1d0))
                           (dolist (window (session-windows session))
                             (rescale session window)))))))

;;; --- the input method, and dialogs ---

(defun sync-input-method (session window)
  (multiple-value-bind (wanted x y width height) (funcall (window-text-input window))
    (ime:ime-sync (session-ime session) wanted (or x 0) (or y 0) (or width 0) (or height 0))))

(defun make-input-method (session seat)
  (ime:make-ime (session-ime-manager session) seat
                (lambda (surface event)
                  (let ((window (surface-window session surface)))
                    (when window
                      (deliver window event))))
                (lambda (surface)
                  (let ((window (surface-window session surface)))
                    (when window
                      (sync-input-method session window))))))

(defun update-input-method (window)
  "Tell the input method, if it is on WINDOW, whether the app takes text there, and where."
  (let* ((session *session*)
         (input (and session (session-ime session))))
    (when (and input (eq window (surface-window session (ime:ime-surface input))))
      (sync-input-method session window))))

(defun end-composition (window)
  "Drop what the input method composes in WINDOW."
  (let* ((session *session*)
         (input (and session (session-ime session))))
    (when (and input (eq window (surface-window session (ime:ime-surface input))))
      (ime:ime-reset input))))

(defun export-window (window continue)
  "Name WINDOW to another program (the portal, for a dialog over it): CONTINUE is called with
\"wayland:HANDLE\", or \"\" where the compositor cannot, at once or when the compositor says. Returns
what RELEASE-EXPORT takes back, or NIL."
  (let ((exporter (and *session* (session-exporter *session*))))
    (if (and exporter (not (window-closed window)))
        (let ((exported (wayland:request exporter 1 (window-surface window)))) ; export_toplevel
          (wayland:listen-to exported (lambda (exported opcode arguments)
                                        (declare (ignore exported opcode))
                                        (funcall continue (format nil "wayland:~a" (first arguments)))))
          (wayland:flush (session-connection *session*))
          exported)
        (progn (funcall continue "")
               nil))))

(defun release-export (exported)
  (when (and exported *session*)
    (wayland:destroy exported 0)))

;;; --- a session ---

(defun seat-handler (session)
  (lambda (seat opcode arguments)
    (when (= opcode 0)                  ; capabilities
      (let ((capabilities (first arguments)))
        (when (and (logtest capabilities 1) (not (session-pointer session)))
          (let ((pointer (wayland:request seat 0)))
            (setf (session-pointer session) pointer)
            (wayland:listen-to pointer (pointer-handler session))
            (when (session-cursor-manager session)
              (setf (session-cursor-device session)
                    ;; get_pointer
                    (wayland:request (session-cursor-manager session) 1 pointer)))))
        (when (and (logtest capabilities 2) (not (session-keyboard session)))
          (let ((keyboard (wayland:request seat 1)))
            (setf (session-keyboard session) keyboard)
            (wayland:listen-to keyboard (keyboard-handler session))))
        ;; A device unplugged: let go of it, so that one plugged in again is taken up.
        (when (and (not (logtest capabilities 1)) (session-pointer session))
          (wayland:destroy (session-cursor-device session) 0)
          (wayland:destroy (session-pointer session) (and (>= (session-seat-version session) 3) 1))
          (setf (session-pointer session) nil
                (session-cursor-device session) nil
                (session-pointer-window session) nil))
        (when (and (not (logtest capabilities 2)) (session-keyboard session))
          (stop-repeat session)
          (wayland:destroy (session-keyboard session) (and (>= (session-seat-version session) 3) 0))
          (setf (session-keyboard session) nil
                (session-keyboard-window session) nil))))))

(defun open-session ()
  "Connect to the compositor and bind what windows need of it, on the windows' thread."
  (when *session*
    (error "The windows' session is open already."))
  (let* ((connection (wayland:connect))
         (session (%make-session connection))
         (ready nil))
    (unwind-protect
         (posix:with-traps-masked
           (flet ((bind (interface version)
                    (wayland:bind connection interface version)))
             (setf (session-compositor session) (bind "wl_compositor" 6)
                   (session-shm session) (bind "wl_shm" 1)
                   (session-viewporter session) (bind "wp_viewporter" 1)
                   (session-fraction-manager session) (bind "wp_fractional_scale_manager_v1" 1)
                   (session-cursor-manager session) (bind "wp_cursor_shape_manager_v1" 1)
                   (session-data-manager session) (bind "wl_data_device_manager" 3)
                   (session-ime-manager session) (bind "zwp_text_input_manager_v3" 1)
                   (session-exporter session) (bind "zxdg_exporter_v2" 1))
             (unless (session-compositor session)
               (error "The Wayland compositor offers no wl_compositor."))
             (loop :for entry :in (wayland:connection-globals connection)
                   :when (string= (second entry) "wl_output")
                     :do (add-output session entry))
             (setf (session-xkb session) (xkb:make-keyboard)
                   (session-repeat-fd session) (posix:make-timerfd))
             (let ((seat (bind "wl_seat" 9)))
               (when seat
                 (setf (session-seat session) seat
                       (session-seat-version session) (wayland:proxy-version seat))
                 (wayland:listen-to seat (seat-handler session))
                 (when (session-data-manager session)
                   (setf (session-clipboard session)
                         (clipboard:make-clipboard connection (session-data-manager session) seat)))
                 (when (session-ime-manager session)
                   (setf (session-ime session) (make-input-method session seat))))))
           (unless *frame-interface*
             (setf *frame-interface* (function-table (cffi:callback on-configure)
                                                     (cffi:callback on-close-request)
                                                     (cffi:callback on-commit)
                                                     (cffi:callback on-dismiss-popup))
                   *decor-interface* (function-table (cffi:callback on-decor-error))))
           (setf *session* session)
           ;; libdecor's GTK plugin, GNOME's title bar, brings GTK into the process, which would put
           ;; itself on the accessibility bus as a second application. Nothing runs GTK's loop, so
           ;; it would never answer, and a screen reader that asks it waits until it gives up.
           (posix:with-environment-variable ("NO_AT_BRIDGE" "1")
             (setf (session-decor session)
                   (decor-new (session-connection-display session) *decor-interface*)))
           ;; The seat's capabilities, the keymap and the outputs' scales.
           (wayland:roundtrip connection)
           (wayland:roundtrip connection)
           (setf ready t))
      (unless ready
        (setf *session* session)
        (close-session)))
    session))

(defun close-session ()
  "Destroy what the session holds and disconnect. The windows must be gone."
  (let ((session *session*))
    (when session
      (posix:with-traps-masked
        (dolist (window (copy-list (session-windows session)))
          (destroy-window-now window))
        (when (session-clipboard session)
          (clipboard:release-clipboard (session-clipboard session)))
        (ime:release-ime (session-ime session))
        (when (session-theme session)
          (cursor-theme-destroy (session-theme session)))
        (when (session-decor session)
          (decor-unref (session-decor session)))
        (when (session-xkb session)
          (xkb:release-keyboard (session-xkb session)))
        (posix:close-fd (session-repeat-fd session))
        (wayland:flush (session-connection session))
        (wayland:disconnect (session-connection session)))
      (setf *session* nil)))
  nil)

;;; --- the loop's side ---

(defun dispatch ()
  "Send what is queued and handle what has come from the compositor, without waiting. Signals an error
if the connection has failed."
  (let ((session *session*))
    (posix:with-traps-masked
      (when (minusp (decor-dispatch (session-decor session) 0))
        (let ((code (wayland:connection-error (session-connection session))))
          (when code
            (error "The Wayland connection failed (error ~d)." code))))
      (wayland:dispatch-pending (session-connection session))
      (wayland:flush (session-connection session)))))

(defun wait-list ()
  "What the loop polls for the windows: a list of (descriptor events)."
  (let* ((session *session*)
         (display (wayland:connection-fd (session-connection session)))
         (decor (decor-get-fd (session-decor session))))
    (append (list (list display posix:+pollin+)
                  (list (session-repeat-fd session) posix:+pollin+))
            (when (and (>= decor 0) (/= decor display))
              (list (list decor posix:+pollin+)))
            (when (session-clipboard session)
              (clipboard:clipboard-wait-list (session-clipboard session))))))

(defun handle-ready (fd)
  "FD of WAIT-LIST has something (the connection's is read by DISPATCH)."
  (let ((session *session*))
    (cond ((eql fd (session-repeat-fd session))
           (repeat-key session))
          ((and (session-clipboard session)
                (assoc fd (clipboard:clipboard-wait-list (session-clipboard session))))
           (clipboard:clipboard-handle (session-clipboard session))))))

(defun drawable-p (window now)
  (and (window-needs-draw window)
       (window-mapped window)
       (window-configured window)
       (or (null (window-callback window))
           (>= (- now (window-callback-time window)) +callback-patience-ns+))))

(defun draw-windows ()
  "Draw each window that asked for a frame and may be drawn."
  (let ((now (clock:real-time-source)))
    (dolist (window (copy-list (session-windows *session*)))
      (when (and (not (window-closed window)) (drawable-p window now))
        (setf (window-needs-draw window) nil)
        (funcall (window-on-draw window))))))

(defun draw-timeout ()
  "How long the loop may sleep before there is something to draw, in milliseconds: 0 if there is now,
-1 if nothing is waiting to be."
  (let ((now (clock:real-time-source))
        (timeout -1))
    (dolist (window (session-windows *session*) timeout)
      (when (and (window-needs-draw window) (window-mapped window) (window-configured window))
        (let ((left (if (drawable-p window now)
                        0
                        (ceiling (- (+ (window-callback-time window) +callback-patience-ns+) now) 1000000))))
          (setf timeout (if (minusp timeout) (max 0 left) (max 0 (min timeout left)))))))))

;;; --- making, showing and closing a window ---

(defun request-redraw (window)
  "Ask for WINDOW to be drawn by the loop, when the compositor will take a frame. On the windows'
thread; allocates nothing."
  (setf (window-needs-draw window) t)
  nil)

(defun request-frame-callback (window)
  "Ask the compositor to say when the next frame may be drawn. The request is sent with the surface's
next commit, which swapping the buffers makes."
  (when (window-callback window)
    (wayland:destroy (window-callback window)))
  (let ((callback (wayland:request (window-surface window) 3))) ; frame
    (setf (window-callback window) callback
          (window-callback-time window) (clock:real-time-source))
    (wayland:listen-to callback (lambda (callback opcode arguments)
                                  (declare (ignore opcode arguments))
                                  (wayland:destroy callback)
                                  (when (eq (window-callback window) callback)
                                    (setf (window-callback window) nil))))))

(defun window-focused-p (window)
  "True if WINDOW has the keyboard."
  (and *session* (eq window (session-keyboard-window *session*))))

(defun window-configured-p (window)
  (window-configured window))

(defun make-window (&key (title "almighty-bolt") (width 800) (height 600) event-handler on-draw on-close
                      text-input)
  "A window, not shown yet, whose client area is WIDTH by HEIGHT points, called TITLE. EVENT-HANDLER is
called with each of its events, ON-DRAW with no arguments when it is to be drawn, ON-CLOSE when it is
being destroyed, and TEXT-INPUT, with no arguments, to ask whether the app takes text. Call on the
windows' thread; it dispatches no events."
  (let* ((session *session*)
         (id (incf (session-next-id session)))
         (window (%make-window :id id
                               :width (max 1 (round width))
                               :height (max 1 (round height))
                               :event-handler (or event-handler (constantly nil))
                               :on-draw (or on-draw (constantly nil))
                               :on-close (or on-close (constantly nil))
                               :text-input (or text-input (constantly nil)))))
    (posix:with-traps-masked
      (let ((surface (wayland:request (session-compositor session) 0))) ; create_surface
        (setf (window-surface window) surface)
        (wayland:listen-to surface (surface-handler session window))
        (when (and (session-fraction-manager session) (session-viewporter session))
          (let ((fraction (wayland:request (session-fraction-manager session) 1 surface)))
            (setf (window-fraction window) fraction
                  (window-viewport window) (wayland:request (session-viewporter session) 1 surface))
            ;; preferred_scale, in 120ths.
            (wayland:listen-to fraction (lambda (fraction opcode arguments)
                                          (declare (ignore fraction opcode))
                                          (setf (window-preferred-fraction window) (/ (first arguments) 120d0))
                                          (rescale session window)))))
        ;; The scale of the outputs until the compositor says better, so that the glyph atlas is
        ;; likely right from the start.
        (setf (window-scale window) (float (best-scale session window) 1d0))
        (multiple-value-bind (pixel-width pixel-height) (window-pixel-size window)
          (setf (window-egl-window window)
                (egl-window-create (wayland:proxy-pointer surface) pixel-width pixel-height)))
        (setf (gethash (cffi:pointer-address (wayland:proxy-pointer surface)) (session-surfaces session)) window
              (gethash id (session-ids session)) window)
        (setf (session-windows session) (append (session-windows session) (list window)))
        (let ((frame (decor-decorate (session-decor session) (wayland:proxy-pointer surface) *frame-interface*
                                     (cffi:make-pointer id))))
          (setf (window-frame window) frame)
          ;; The compositor finds the window's .desktop file, and so its icon, by this.
          (frame-set-app-id frame (or (identity:app-id) "almighty-bolt"))
          (frame-set-title frame title))))
    window))

(defun set-window-parent (window parent)
  "Keep WINDOW above PARENT, as a tool's window is above the window it looks at."
  (when (and (window-frame window) (window-frame parent))
    (frame-set-parent (window-frame window) (window-frame parent))))

(defun show-window (window)
  "Show WINDOW: the compositor places it, and configures it before its first frame."
  (unless (window-closed window)
    (setf (window-mapped window) t
          (window-needs-draw window) t)
    (posix:with-traps-masked
      (frame-map (window-frame window)))))

(defun destroy-window-now (window)
  "Destroy WINDOW now, if it has not been. Call on the windows' thread, outside its callbacks."
  (unless (window-closed window)
    (setf (window-closed window) t)
    (let ((session *session*))
      (unwind-protect (funcall (window-on-close window))
        (posix:with-traps-masked
          (when (eq window (session-pointer-window session))
            (setf (session-pointer-window session) nil))
          (when (eq window (session-keyboard-window session))
            (setf (session-keyboard-window session) nil)
            (stop-repeat session))
          (when (window-callback window)
            (wayland:destroy (window-callback window)))
          (when (window-egl-window window)
            (egl-window-destroy (window-egl-window window)))
          (wayland:destroy (window-viewport window) 0)
          (wayland:destroy (window-fraction window) 0)
          (when (window-frame window)
            (frame-unref (window-frame window)))
          (remhash (cffi:pointer-address (wayland:proxy-pointer (window-surface window)))
                   (session-surfaces session))
          (remhash (window-id window) (session-ids session))
          (setf (session-windows session) (remove window (session-windows session)))
          (wayland:destroy (window-surface window) 0)
          (wayland:flush (session-connection session)))))))

(defun close-window (window)
  "Close WINDOW as its close button would. Safe from any thread."
  (when (ui-queue:queue-running-p)
    (ui-queue:run-on-ui-thread-later (lambda () (destroy-window-now window)))))
