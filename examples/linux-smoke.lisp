;;;; Check, in real windows under a real compositor, what the Linux platform gives the host: a window
;;;; of the size asked for, in points at the output's scale; a frame drawn into its surface, and the
;;;; screen showing it; no frames while nothing is asked for, and one when another thread asks; the
;;;; pointer's moves, presses, clicks, drags and wheel at the right points; keys in a text field, with
;;;; Control as the key of shortcuts and of moving by a word, a German layout's AltGr and dead key, a
;;;; Russian layout's shortcuts, and a key held repeating; copy and paste with other programs, short and
;;;; long; the pointer's shape over a field and off it; a resize, and the output's scale changed; a
;;;; window hidden; more windows, and the compositor asking one to close; work handed to the windows'
;;;; thread; the app made again when code is compiled; the loop stopping when the last window closes,
;;;; and starting again; an error when there is no compositor; no processor time taken while nothing
;;;; happens; and a program that is only its window ending when it is closed. Of the desktop: the
;;;; window dark or light as the desktop is; an input method composing and committing into a field, its
;;;; popup at the caret; the Open and Save dialogs of the desktop's portal; and the menu bar drawn in
;;;; the window, by the pointer and by its keys.
;;;;
;;;; It runs under sway, whose protocols it uses to stand for a person: a virtual pointer and keyboard,
;;;; with swaymsg, grim, wl-copy and wl-paste; the input method is the check's own, the portal is the
;;;; system's (xdg-desktop-portal with its GTK backend), and python3 with PyGObject changes the desktop's
;;;; setting. A screen reader's part is examples/atspi-client.py, with pyatspi. On a machine with no
;;;; screen, and to leave your own session alone, run it under a compositor of its own, from the
;;;; repository root:
;;;;   scripts/headless-sway.sh sbcl --non-interactive --no-sysinit --no-userinit --load examples/linux-smoke.lisp
;;;; Under any other compositor, which lets no program stand for a person, it checks what needs none:
;;;; the window and its frames, its rest, the screen reader, hot reload and the loop. So it runs on a
;;;; desktop, and under a headless Weston, a second compositor, which leaves a window's frame to the
;;;; app, so that libdecor is asked for one (and draws it where a libdecor plugin is installed):
;;;;   scripts/headless-weston.sh sbcl --non-interactive --no-sysinit --no-userinit --load examples/linux-smoke.lisp
;;;; It says "The Linux check passed" when every check holds, and exits with 1 when one does not.

(require :asdf)
(asdf:initialize-source-registry
 (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))
(asdf:load-system "almighty-bolt")
(asdf:load-system "almighty-bolt-almighty")
(asdf:load-system "almighty-bolt-examples")

(defpackage #:almighty-bolt-examples/linux-smoke
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:host #:almighty-bolt/host)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:event #:almighty-bolt/event)
                    (#:ring #:almighty-bolt/ring)
                    (#:dl #:almighty-bolt/display-list)
                    (#:image #:almighty-bolt/image)
                    (#:semantics #:almighty-bolt/ui/semantics)
                    (#:wayland #:almighty-bolt/platform/linux/wayland)
                    (#:window #:almighty-bolt/platform/linux/window)
                    (#:linux-host #:almighty-bolt/platform/linux/host)
                    (#:device #:almighty-bolt/render/gl/device)
                    (#:renderer #:almighty-bolt/render/gl/renderer)
                    (#:atlas #:almighty-bolt/render/gl/glyph-atlas)))

(in-package #:almighty-bolt-examples/linux-smoke)

(defvar *failures* 0)

(defvar *sway* nil
  "True under a headless sway of the check's own, whose protocols stand for a person.")

(defun check (what ok &optional detail)
  (unless ok (incf *failures*))
  (format t "~&~:[FAIL~;ok  ~] ~a~@[ (~a)~]~%" ok what detail)
  (finish-output)
  ok)

(defun wait-for (predicate &optional (seconds 5))
  (let ((end (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop
      (when (funcall predicate) (return t))
      (when (> (get-internal-real-time) end) (return nil))
      (sleep 0.01))))

(defun sh (&rest command)
  "Run COMMAND, a program and its arguments: what it wrote, and its status."
  (multiple-value-bind (output error-output status)
      (uiop:run-program command :output :string :error-output :string :ignore-error-status t
                                :external-format :utf-8)
    (declare (ignore error-output))
    (values output status)))

(defun swaymsg (control &rest arguments)
  (sh "swaymsg" (apply #'format nil control arguments)))

(defun place (title &optional (x 100) (y 100))
  "Put the window TITLE at X, Y of the output, where the pointer can be sent to its points."
  (wait-for (lambda () (zerop (nth-value 1 (swaymsg "[title=\"^~a$\"] floating enable, border none, ~
                                                     move absolute position ~d ~d" title x y)))))
  (sleep 0.2))

;;; --- a person: a virtual pointer and a virtual keyboard, on a connection of the check's own ---

(wayland:define-interface "zwlr_virtual_pointer_manager_v1" 1
  :requests (("create_virtual_pointer" "?on" "wl_seat" "zwlr_virtual_pointer_v1") ("destroy" "")))

(wayland:define-interface "zwlr_virtual_pointer_v1" 1
  :requests (("motion" "uff") ("motion_absolute" "uuuuu") ("button" "uuu") ("axis" "uuf") ("frame" "")
             ("axis_source" "u") ("axis_stop" "uu") ("axis_discrete" "uufi") ("destroy" "")))

(wayland:define-interface "zwp_virtual_keyboard_manager_v1" 1
  :requests (("create_virtual_keyboard" "on" "wl_seat" "zwp_virtual_keyboard_v1")))

(wayland:define-interface "zwp_virtual_keyboard_v1" 1
  :requests (("keymap" "uhu") ("key" "uuu") ("modifiers" "uuuu") ("destroy" "")))

(defvar *connection* nil)
(defvar *seat* nil)
(defvar *pointer* nil)
(defvar *keyboard* nil)

(defvar *output-scale* 1
  "The scale of the output, whose 1200 by 900 pixels are that many points by it.")

(defun now-ms ()
  (ldb (byte 32 0) (floor (get-internal-real-time) (/ internal-time-units-per-second 1000))))

(defun sync ()
  (wayland:roundtrip *connection*))

(defun keymap-string (layouts)
  "An XKB keymap, as text, with LAYOUTS (as \"us,de\")."
  (let ((context (cffi:foreign-funcall "xkb_context_new" :int 0 :pointer)))
    (cffi:with-foreign-string (layout layouts)
      (cffi:with-foreign-object (names :pointer 5)
        ;; struct xkb_rule_names: rules, model, layout, variant, options.
        (dotimes (i 5) (setf (cffi:mem-aref names :pointer i) (cffi:null-pointer)))
        (setf (cffi:mem-aref names :pointer 2) layout)
        (let ((keymap (cffi:foreign-funcall "xkb_keymap_new_from_names" :pointer context :pointer names
                                                                        :int 0 :pointer)))
          (prog1 (cffi:foreign-funcall "xkb_keymap_get_as_string" :pointer keymap :int 1 :string)
            (cffi:foreign-funcall "xkb_keymap_unref" :pointer keymap :void)
            (cffi:foreign-funcall "xkb_context_unref" :pointer context :void)))))))

(defun give-keymap (keyboard string)
  (let ((fd (cffi:foreign-funcall "memfd_create" :string "keymap" :unsigned-int 0 :int)))
    (cffi:with-foreign-string ((text size) string)
      (cffi:foreign-funcall "write" :int fd :pointer text :unsigned-long size :long)
      ;; keymap: format XKB_V1, the file, its size. The request takes a copy of the descriptor.
      (wayland:request keyboard 0 1 fd size))
    (cffi:foreign-funcall "close" :int fd :int)))

(defun become-a-person ()
  (setf *connection* (wayland:connect))
  (let ((seat (wayland:bind *connection* "wl_seat" 1))
        (pointers (wayland:bind *connection* "zwlr_virtual_pointer_manager_v1" 1))
        (keyboards (wayland:bind *connection* "zwp_virtual_keyboard_manager_v1" 1)))
    (unless (and seat pointers keyboards)
      (error "This compositor has no virtual pointer or keyboard: run the check under sway."))
    (setf *seat* seat
          *pointer* (wayland:request pointers 0 seat)
          *keyboard* (wayland:request keyboards 0 seat))
    (give-keymap *keyboard* (keymap-string "us,de,ru"))
    (sync)
    (sleep 0.3)))

(defun move (x y)
  "The pointer to X, Y, in the output's points."
  (let ((width (/ 1200 *output-scale*))
        (height (/ 900 *output-scale*)))
    ;; motion_absolute: a place in a box of the size given, which is the output.
    (wayland:request *pointer* 1 (now-ms) (round (* 100 x)) (round (* 100 y))
                     (round (* 100 width)) (round (* 100 height)))
    (wayland:request *pointer* 4)
    (sync)
    (sleep 0.03)))

(defun button (code down)
  (wayland:request *pointer* 2 (now-ms) code (if down 1 0))
  (wayland:request *pointer* 4)
  (sync)
  (sleep 0.03))

(defun click (x y &optional (code #x110))
  (move x y)
  (button code t)
  (button code nil))

(defun notch (axis direction)
  "One notch of a wheel: AXIS 0 is up and down, 1 across; DIRECTION 1 is down or right."
  (wayland:request *pointer* 7 (now-ms) axis (* 15 direction) direction)
  ;; The source is said after the value, which the compositor puts it on: a wheel.
  (wayland:request *pointer* 5 0)
  (wayland:request *pointer* 4)
  (sync)
  (sleep 0.05))

(defun finger-scroll (points)
  (wayland:request *pointer* 3 (now-ms) 0 points)
  (wayland:request *pointer* 5 1)       ; a finger
  (wayland:request *pointer* 4)
  (sync)
  (sleep 0.05))

;; Keys by the code the kernel gives their place.
(defparameter *codes*
  '((:escape . 1) (:backspace . 14) (:tab . 15) (#\q . 16) (#\w . 17) (#\e . 18) (#\r . 19) (#\t . 20)
    (#\y . 21) (#\u . 22) (#\i . 23) (#\o . 24) (#\p . 25) (:return . 28) (:control . 29) (#\a . 30)
    (#\s . 31) (#\d . 32) (#\f . 33) (#\g . 34) (#\h . 35) (#\j . 36) (#\k . 37) (#\l . 38) (:shift . 42)
    (#\z . 44) (#\x . 45) (#\c . 46) (#\v . 47) (#\b . 48) (#\n . 49) (#\m . 50) (:alt . 56)
    (#\Space . 57) (:alt-gr . 100) (:left . 105) (:right . 106)
    ;; The key left of Backspace, a German layout's dead acute accent.
    (:dead-acute . 13)
    (#\. . 52) (#\/ . 53) (#\- . 12) (#\1 . 2) (:f10 . 68) (:up . 103) (:down . 108)))

;; Shift, Control, Mod1 (Alt) and Mod5 (AltGr), as XKB numbers them.
(defparameter *modifier-bits* '((:shift . 1) (:control . 4) (:alt . 8) (:alt-gr . 128)))

(defvar *held* 0)
(defvar *layout* 0)

(defun tell-modifiers ()
  ;; A virtual keyboard says which modifiers are held: the compositor does not work them out.
  (wayland:request *keyboard* 2 *held* 0 0 *layout*))

(defun key (name down)
  (let ((code (or (cdr (assoc name *codes*)) (error "No key ~s." name)))
        (bit (cdr (assoc name *modifier-bits*))))
    (wayland:request *keyboard* 1 (now-ms) code (if down 1 0))
    (when bit
      (setf *held* (if down (logior *held* bit) (logandc2 *held* bit)))
      (tell-modifiers))
    (sync)
    (sleep 0.01)))

(defun stroke (&rest names)
  "Press the keys NAMES in order, and let go of them in the opposite order."
  (dolist (name names) (key name t))
  (dolist (name (reverse names)) (key name nil))
  (sleep 0.02))

(defun type-keys (string)
  (loop :for c :across string
        :do (stroke c)))

(defun layout (number)
  "Change the keyboard's layout: 0 is US, 1 German, 2 Russian."
  (setf *layout* number)
  (tell-modifiers)
  (sync)
  (sleep 0.1))

;;; --- the screen ---

(defun capture (x y width height &key pointer)
  "What the output shows of the box X, Y, WIDTH, HEIGHT, in its points, with the pointer drawn on it
if POINTER: its width and height in pixels and its bytes (red, green, blue)."
  (let ((path (namestring (merge-pathnames "bolt-smoke.ppm" (uiop:temporary-directory)))))
    (apply #'sh "grim" "-t" "ppm" "-g" (format nil "~d,~d ~dx~d" x y width height)
           (append (when pointer (list "-c")) (list path)))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (flet ((word ()
               (let ((characters (loop :for byte := (read-byte in)
                                       :until (member byte '(10 32))
                                       :collect (code-char byte))))
                 (coerce characters 'string))))
        (unless (equal (word) "P6")
          (error "grim wrote no picture."))
        (let* ((pixel-width (parse-integer (word)))
               (pixel-height (parse-integer (word))))
          (word)
          (let ((bytes (make-array (* 3 pixel-width pixel-height) :element-type '(unsigned-byte 8))))
            (read-sequence bytes in)
            (values pixel-width pixel-height bytes)))))))

(defun rgb-at (pixels width x y)
  "The red, green and blue of the pixel at X, Y of PIXELS (blue, green, red, alpha), as a list."
  (let ((i (* 4 (+ x (* y width)))))
    (list (aref pixels (+ i 2)) (aref pixels (+ i 1)) (aref pixels i))))

(defun screen-differences (host x y &key (edge 0) (tolerance 0))
  "How many pixels the screen at X, Y differs in from HOST's frame by more than TOLERANCE in red,
green or blue, leaving out those within EDGE of its edges: 0, or a list of how many, the box they are
in and what the first is on the screen and in the frame."
  (multiple-value-bind (width height pixels) (host:frame-pixels host)
    (let ((scale (app-instance:context-scale (host:host-context host))))
      (multiple-value-bind (screen-width screen-height screen)
          (capture x y (round width scale) (round height scale))
        (if (not (and (= width screen-width) (= height screen-height)))
            (list :sizes width height screen-width screen-height)
            (let ((count 0) (first nil) (left width) (top height) (right 0) (bottom 0))
              (dotimes (i (* width height))
                (let ((shown (list (aref screen (* 3 i)) (aref screen (+ 1 (* 3 i))) (aref screen (+ 2 (* 3 i)))))
                      (drawn (rgb-at pixels width (mod i width) (floor i width))))
                  (unless (or (every (lambda (a b) (<= (abs (- a b)) tolerance)) shown drawn)
                              (< (mod i width) edge) (>= (mod i width) (- width edge))
                              (< (floor i width) edge) (>= (floor i width) (- height edge)))
                    (incf count)
                    (unless first (setf first (list shown drawn)))
                    (setf left (min left (mod i width)) right (max right (mod i width))
                          top (min top (floor i width)) bottom (max bottom (floor i width))))))
              (if (zerop count)
                  0
                  (list count :box left top right bottom :screen-and-frame first))))))))

;;; --- the app: it keeps the events it is given ---

(defclass probe (app-instance:app-instance)
  ((generation :initarg :generation :reader generation)
   (events :initform '() :accessor events)))

(defmethod app-instance:handle-event ((probe probe) event)
  (push event (events probe))
  nil)

(defvar *green* (image:make-image 4 4 (let ((pixels (make-array 64 :element-type '(unsigned-byte 8))))
                                         (dotimes (i 16 pixels)
                                           (replace pixels '(0 200 0 255) :start1 (* 4 i)))))
  "An image of four by four green pixels, at one pixel a point.")

(defparameter *label* "Hello, Linux"
  "The words the app draws, in white in the system's font at 20 points, from 10 points in and with
their baseline 70 points down.")

(defmethod app-instance:frame ((probe probe) context display-list)
  ;; A rectangle from 10, 10 to 50, 30 and the image from 60, 10 to 80, 30, in points, on the clear
  ;; colour, and the label under them.
  (dl:push-rect display-list 10 10 40 20 (dl:pack-color 200 40 90))
  (app-instance:context-push-image context display-list *green* 60 10 20 20)
  (app-instance:context-push-text context display-list (app-instance:context-font context "System" 20)
                                  *label* 10 70 (dl:pack-color 255 255 255))
  nil)

(defun frames (host)
  (ring:frame-ring-total (host:host-ring host)))

(defun latest (host type &optional (test (constantly t)))
  (find-if (lambda (event) (and (typep event type) (funcall test event)))
           (events (host:host-app host))))

(defun pointer-event (host kind &rest properties)
  "The latest pointer event of HOST of KIND whose :X, :Y, :BUTTON, :BUTTONS and :CLICKS are as
PROPERTIES say."
  (latest host 'event:pointer-event
          (lambda (e)
            (and (eq (event:pointer-event-kind e) kind)
                 (loop :for (name value) :on properties :by #'cddr
                       :always (eql value (case name
                                            (:x (round (event:pointer-event-x e)))
                                            (:y (round (event:pointer-event-y e)))
                                            (:button (event:pointer-event-button e))
                                            (:buttons (event:pointer-event-buttons e))
                                            (:clicks (event:pointer-event-click-count e)))))))))

(defun forget-events (host)
  (setf (events (host:host-app host)) '()))

(defun at-rest-p (host)
  "True if HOST makes no frame for a second and a half with nothing asked of it."
  (host:wait-for-idle host)
  (let ((before (frames host)))
    (sleep 1.5)
    (= before (frames host))))

(defun ui (function)
  (host:call-on-ui-thread host:*platform* function))

(defun pixel-size (host)
  (ui (lambda () (multiple-value-list (window:window-pixel-size (linux-host:linux-host-window host))))))

(defun atlas-scale (host)
  (atlas:glyph-atlas-scale (renderer:renderer-atlas (host:host-renderer host))))

;;; --- the checks ---

(defun check-frame (host scale)
  "What the probe draws, read back from the renderer and from the screen, at SCALE."
  (flet ((at (points) (floor (* points scale))))
    (multiple-value-bind (width height pixels) (host:frame-pixels host)
      (check "frame-pixels gives the window's pixels"
             (and (= width (round (* 400 scale))) (= height (round (* 300 scale)))
                  (= (length pixels) (* width height 4)))
             (format nil "~dx~d at ~a" width height scale))
      (check "the frame is the clear colour, in blue, green, red, alpha"
             (and (equalp (subseq pixels 0 4) #(153 102 51 255))
                  (equalp (subseq pixels (- (length pixels) 4)) #(153 102 51 255)))
             (format nil "~a" (subseq pixels 0 4)))
      (check "with the app's rectangle drawn on it, in pixels at the scale"
             (and (equal (rgb-at pixels width (at 20) (at 20)) '(200 40 90))
                  (equal (rgb-at pixels width (at 8) (at 20)) '(51 102 153))
                  (equal (rgb-at pixels width (at 52) (at 20)) '(51 102 153))))
      (check "and the app's image, through the context's atlas"
             (equal (rgb-at pixels width (at 70) (at 20)) '(0 200 0)))
      (let ((lit (loop :for y :from (at 52) :below (at 78)
                       :sum (loop :for x :from (at 10) :below (at 140)
                                  :count (equal (rgb-at pixels width x y) '(255 255 255))))))
        (check "and the app's label, whose stems are its colour" (> lit 50) (format nil "~d white" lit))))
    (check "the glyph atlas is rasterized at the window's scale" (= (atlas-scale host) scale)
           (atlas-scale host))
    (when *sway*
      (sleep 0.2)
      ;; At a scale that is not a whole number, this compositor resamples what it shows: values are one
      ;; or two off, and the window's outermost pixels are blended with what is behind it.
      (let ((differ (if (= scale (round scale))
                        (screen-differences host 100 100)
                        (screen-differences host 100 100 :edge 1 :tolerance 3))))
        (check "the screen shows that frame where the window is, pixel for pixel" (eql differ 0) differ)))))

(defun check-pointer (host)
  (move 20 20)
  (sleep 0.2)
  (forget-events host)
  (move 150 130)
  (check "the pointer entering and moving arrive at its point, in the window's points"
         (wait-for (lambda () (and (pointer-event host :enter :x 50 :y 30)
                                   (pointer-event host :move :x 50 :y 30))))
         (reverse (events (host:host-app host))))
  (button #x110 t)
  (check "a press arrives, the button down, counted once"
         (wait-for (lambda () (pointer-event host :down :x 50 :y 30 :button 0 :buttons 1 :clicks 1))))
  (button #x110 nil)
  (check "and its release" (wait-for (lambda () (pointer-event host :up :button 0 :buttons 0))))
  (button #x110 t)
  (button #x110 nil)
  (check "a second press soon after is a double click"
         (wait-for (lambda () (pointer-event host :down :button 0 :clicks 2))))
  (sleep 0.6)
  (forget-events host)
  (button #x110 t)
  (check "and one later is a single click again"
         (wait-for (lambda () (pointer-event host :down :clicks 1))))
  (button #x110 nil)
  (click 150 130 #x111)
  (check "the second button is button 1" (wait-for (lambda () (pointer-event host :down :button 1 :buttons 2))))
  (click 150 130 #x112)
  (check "and the middle one button 2" (wait-for (lambda () (pointer-event host :down :button 2 :buttons 4))))
  (move 150 130)
  (button #x110 t)
  (move 170 150)
  (check "a drag is a move with the button down"
         (wait-for (lambda () (pointer-event host :move :x 70 :y 50 :buttons 1))))
  (move 60 60)
  (check "which goes on outside the window"
         (wait-for (lambda () (pointer-event host :move :x -40 :y -40 :buttons 1))))
  (button #x110 nil)
  (check "and ends there" (wait-for (lambda () (pointer-event host :up :button 0))))
  (check "and then the pointer has left" (wait-for (lambda () (pointer-event host :leave))))
  (move 200 150)
  (forget-events host)
  (flet ((wheel (dx dy precise)
           (wait-for (lambda ()
                       (latest host 'event:wheel-event
                               (lambda (e) (and (= (event:wheel-event-x e) 100)
                                                (= (event:wheel-event-y e) 50)
                                                (= (event:wheel-event-dx e) dx)
                                                (= (event:wheel-event-dy e) dy)
                                                (eq (event:wheel-event-precise-p e) precise))))))))
    ;; Each turn is checked on its own events, so that one does not answer for another.
    (notch 0 1)
    (check "a notch of the wheel down moves the content up a line, where the pointer is"
           (wheel 0 -1 nil) (latest host 'event:wheel-event))
    (forget-events host)
    (notch 0 -1)
    (check "and one up moves it down" (wheel 0 1 nil) (latest host 'event:wheel-event))
    (forget-events host)
    (notch 1 1)
    (check "one across moves it across" (wheel -1 0 nil) (latest host 'event:wheel-event))
    (forget-events host)
    (finger-scroll 12)
    (check "a finger's scroll is in points" (wheel 0 -12 t) (latest host 'event:wheel-event))))

(defun check-resize (host)
  (forget-events host)
  (swaymsg "[title=\"^Linux check$\"] resize set 600 400")
  (check "a resize is an event with the size in points"
         (wait-for (lambda () (latest host 'event:resize-event
                                      (lambda (e) (= (event:resize-event-width e) 600))))))
  (check "and the next frame has the new size"
         (wait-for (lambda () (and (host:host-idle-p host)
                                   (= (app-instance:context-width (host:host-context host)) 600)
                                   (= (app-instance:context-height (host:host-context host)) 400)))))
  (swaymsg "[title=\"^Linux check$\"] resize set 400 300")
  (wait-for (lambda () (= (app-instance:context-width (host:host-context host)) 400)))
  (place "Linux check"))

(defun check-scales (host scale)
  "The output's scale changed under the window, to 1.5 and to 2, and back."
  (dolist (new (remove scale '(1.5 2 1.25 1) :test #'=))
    (forget-events host)
    (swaymsg "output HEADLESS-1 scale ~a" new)
    (setf *output-scale* new)
    (check (format nil "a change of the output's scale to ~a is told to the window" new)
           (wait-for (lambda () (latest host 'event:scale-event
                                        (lambda (e) (= (event:scale-event-scale e) new))))))
    (check "and the window has that many pixels a point"
           (wait-for (lambda () (equal (pixel-size host) (list (round (* 400 new)) (round (* 300 new))))))
           (pixel-size host))
    (place "Linux check")
    (host:wait-for-idle host)
    (check-frame host new))
  (swaymsg "output HEADLESS-1 scale ~a" scale)
  (setf *output-scale* scale)
  (wait-for (lambda () (= (atlas-scale host) scale)))
  (place "Linux check"))

(defun check-hidden (host)
  "A window nobody sees: the compositor sends it no frame callbacks."
  (swaymsg "[title=\"^Linux check$\"] move scratchpad")
  (sleep 0.3)
  (let ((before (frames host))
        (start (get-internal-real-time)))
    (loop :repeat 20 :do (host:request-host-frame host) (sleep 0.02))
    (check "a hidden window's frames do not hold up the windows' thread"
           (and (ui (lambda () t))
                (< (- (get-internal-real-time) start) (* 3 internal-time-units-per-second))))
    (check "and are few" (<= (- (frames host) before) 3) (- (frames host) before)))
  (swaymsg "[title=\"^Linux check$\"] scratchpad show")
  (place "Linux check")
  (let ((before (frames host)))
    (host:request-host-frame host)
    (check "shown again, it draws" (wait-for (lambda () (> (frames host) before))))))

;;; The keyboard, in a text field.

(defvar *field-text* "" "What the text field of the typing app holds, as of its last frame.")
(defvar *saves* 0 "How many times the typing app's Control-S shortcut was pressed.")

(defun make-typing-app ()
  (let ((text ""))
    (lambda ()
      (bolt:column (:gap 8)
        (setf text (bolt:text-field text :id :field :width 300))
        (setf *field-text* text)
        (when (bolt:shortcut #\s :shortcut)
          (incf *saves*))))))

(defun holds (text)
  (wait-for (lambda () (string= *field-text* text)) 3))

(defun copy-outside (text)
  "Put TEXT on the clipboard as another program does (wl-copy, which stays to give it)."
  (let ((process (uiop:launch-program '("wl-copy" "--foreground" "--type" "text/plain;charset=utf-8")
                                      :input :stream :output nil :external-format :utf-8)))
    (write-string text (uiop:process-info-input process))
    (close (uiop:process-info-input process))
    (sleep 0.3)
    process))

(defun pasted-outside ()
  "The clipboard's text as another program reads it."
  (values (sh "wl-paste" "--no-newline")))

(defun check-keyboard ()
  (let* ((host (bolt:open-window #'make-typing-app :title "Linux keys" :width 400 :height 120))
         (context (host:host-context host)))
    (check "the typing window opens" (host:wait-for-first-frame host))
    (place "Linux keys")
    (check "and has the keyboard" (wait-for (lambda () (host:host-keyboard-state host))))
    (check "nothing takes text before a field has the keyboard"
           (not (app-instance:context-text-input-p context)))
    (click 140 114)
    (check "a press in the field gives it the keyboard, and the window takes text"
           (wait-for (lambda () (app-instance:context-text-input-p context))))
    (type-keys "hello world")
    (check "letters typed go into the field once each" (holds "hello world") *field-text*)
    (stroke :control :left)
    (type-keys "big ")
    (check "Control-Left moves back a word" (holds "hello big world") *field-text*)
    (stroke :control :backspace)
    (check "Control-Backspace deletes back a word" (holds "hello world") *field-text*)
    (stroke :control #\a)
    (type-keys "x")
    (check "Control-A selects all, and types nothing" (holds "x") *field-text*)
    (stroke :shift #\y)
    (check "Shift and a letter type the capital" (holds "xY") *field-text*)
    (stroke :control #\z)
    (check "Control-Z undoes" (wait-for (lambda () (string/= *field-text* "xY")) 3) *field-text*)
    (stroke :control #\y)
    (check "and Control-Y redoes" (holds "xY") *field-text*)
    (let ((before *saves*))
      (stroke :control #\s)
      (check "Control-S is the app's shortcut, though the field has the keyboard, and types nothing"
             (and (wait-for (lambda () (= *saves* (1+ before))) 3) (string= *field-text* "xY"))
             (format nil "~d, ~s" *saves* *field-text*)))
    (stroke :control #\Space)
    (type-keys "z")
    (check "Control-Space types nothing" (holds "xYz") *field-text*)
    (layout 1)
    (stroke :alt-gr #\q)
    (check "AltGr types the character it makes (a German keyboard's AltGr-Q)" (holds "xYz@") *field-text*)
    (stroke :dead-acute)
    (stroke #\e)
    (check "a dead key and the letter after it type one character"
           (holds (format nil "xYz@~c" (code-char #xE9))) *field-text*)
    (layout 2)
    (stroke #\q)
    (check "another layout types its own letters"
           (holds (format nil "xYz@~c~c" (code-char #xE9) (code-char #x439))) *field-text*)
    (let ((before *saves*))
      (stroke :control #\s)
      (check "and Control with a key of it is still the shortcut of the Latin letter there"
             (wait-for (lambda () (= *saves* (1+ before))) 3) (format nil "~d after ~d" *saves* before)))
    (layout 0)
    (stroke :control #\a)
    (stroke :backspace)
    (key #\j t)
    (sleep 1.2)
    (key #\j nil)
    (check "a key held down repeats"
           (wait-for (lambda () (and (> (length *field-text*) 5) (every (lambda (c) (char= c #\j)) *field-text*))))
           *field-text*)
    (let ((held (length *field-text*)))
      (sleep 0.5)
      (check "and stops when it is let go" (= held (length *field-text*)) (list held (length *field-text*))))
    ;; The clipboard.
    (stroke :control #\a)
    (type-keys "copied")
    (stroke :control #\a)
    (stroke :control #\c)
    (check "Control-C puts the selection on the clipboard, for other programs"
           (wait-for (lambda () (equal (pasted-outside) "copied")) 3) (pasted-outside))
    (check "and the app reads its own without asking the compositor"
           (equal (ui (lambda () (app-instance:context-clipboard-text context))) "copied"))
    (let ((other (copy-outside (format nil "one~%two ~a" (code-char #x1F600)))))
      (check "what another program copies is read"
             (equal (ui (lambda () (app-instance:context-clipboard-text context)))
                    (format nil "one~%two ~a" (code-char #x1F600)))
             (ui (lambda () (app-instance:context-clipboard-text context))))
      (stroke :control #\a)
      (stroke :control #\v)
      (check "and Control-V pastes it, a line break as a space"
             (holds (format nil "one two ~a" (code-char #x1F600))) *field-text*)
      (uiop:terminate-process other))
    (let* ((long (let ((string (make-string 300000 :initial-element #\a)))
                   (replace string "start")
                   (replace string (string (code-char #xE9)) :start1 299999)
                   string))
           (other (copy-outside long)))
      (check "a long text from another program is read whole"
             (equal (ui (lambda () (app-instance:context-clipboard-text context))) long)
             (length (ui (lambda () (app-instance:context-clipboard-text context)))))
      (uiop:terminate-process other)
      (sleep 0.3)
      (ui (lambda () (app-instance:context-set-clipboard-text context long)))
      (check "and a long one of the app's is given whole" (wait-for (lambda () (equal (pasted-outside) long)) 5)
             (length (pasted-outside))))
    ;; The pointer's shape: what is drawn at the pointer, over the field and below it.
    (flet ((cursor-box (x y)
             ;; The width and height of what drawing the pointer changes around X, Y.
             (move x y)
             (sleep 0.3)
             (multiple-value-bind (width height without) (capture (- x 30) (- y 30) 60 60)
               (let ((with (nth-value 2 (capture (- x 30) (- y 30) 60 60 :pointer t))))
                 (loop :with left := width :and top := height :and right := -1 :and bottom := -1
                       :for i :from 0 :below (* width height)
                       :for column := (mod i width)
                       :for row := (floor i width)
                       :unless (loop :for k :below 3 :always (= (aref with (+ k (* 3 i))) (aref without (+ k (* 3 i)))))
                         :do (setf left (min left column) right (max right column)
                                   top (min top row) bottom (max bottom row))
                       :finally (return (and (>= right 0) (list (- right left -1) (- bottom top -1)))))))))
      (let ((over (cursor-box 240 114))
            (off (cursor-box 240 180))
            (again (cursor-box 250 116)))
        (check "the pointer over the field is another shape than off it" (and over off (not (equal over off)))
               (list :over over :off off))
        (check "and the same shape back over it"
               (and over again (every (lambda (a b) (<= (abs (- a b)) 1)) over again))
               (list over again))))
    (bolt:close-window host)
    (check "the typing window closes" (wait-for (lambda () (not (host:host-open-p host)))))))

;;; The desktop: dark or light.

(defun set-color-scheme (value)
  "Set the desktop's color scheme as its settings would, in the run's own settings."
  (sh "python3" "-I" "-c"
      (format nil "from gi.repository import Gio~%~
                   s = Gio.Settings.new('org.gnome.desktop.interface')~%~
                   s.set_string('color-scheme', '~a')~%~
                   Gio.Settings.sync()" value)))

(defun corner (host)
  "The color of the frame near its bottom right, which is the background's."
  (multiple-value-bind (width height pixels) (host:frame-pixels host)
    (rgb-at pixels width (- width 3) (- height 3))))

(defun check-appearance ()
  (let* ((host (bolt:open-window #'make-typing-app :title "Linux dark" :width 300 :height 100))
         (context (host:host-context host)))
    (host:wait-for-first-frame host)
    (check "a window is light where the desktop says nothing" (eq (app-instance:context-appearance context) :light)
           (app-instance:context-appearance context))
    (host:wait-for-idle host)
    (let ((light (corner host)))
      (set-color-scheme "prefer-dark")
      (check "the desktop going dark is told to the window"
             (wait-for (lambda () (eq (app-instance:context-appearance context) :dark)) 10))
      (check "which draws itself dark" (wait-for (lambda () (< (reduce #'+ (corner host)) (reduce #'+ light))) 5)
             (list :light light :now (corner host)))
      (let ((second (bolt:open-window #'make-typing-app :title "Linux dark, again" :width 200 :height 80)))
        (host:wait-for-first-frame second)
        (check "and one opened then is dark from the start"
               (eq (app-instance:context-appearance (host:host-context second)) :dark))
        (bolt:close-window second))
      (set-color-scheme "default")
      (check "and light again when the desktop is"
             (wait-for (lambda () (and (eq (app-instance:context-appearance context) :light)
                                       (equal (corner host) light)))
                       10)
             (corner host)))
    (bolt:close-window host)
    (wait-for (lambda () (not (host:host-open-p host))))))

;;; The input method: the check is the compositor's input method, as fcitx5 or IBus would be.

(defvar *second-text* "" "What the second field of the two holds, as of its last frame.")

(defun make-two-fields-app ()
  (let ((first "") (second ""))
    (lambda ()
      (bolt:column (:gap 30)
        (setf first (bolt:text-field first :id :first :width 300))
        (setf second (bolt:text-field second :id :second :width 300))
        (setf *field-text* first
              *second-text* second)))))

(defun check-input-method-moving ()
  "A composition is left behind: the field keeps it, the input method is made to stop, and what it
commits all the same, as IBus does, goes nowhere."
  (let ((host (bolt:open-window #'make-two-fields-app :title "Linux fields" :width 400 :height 200))
        (nihon (format nil "~c~c" (code-char #x65E5) (code-char #x672C))))
    (setf *field-text* "" *second-text* "")
    (host:wait-for-first-frame host)
    (place "Linux fields")
    (click 140 114)
    (wait-for (lambda () (sync) *method-active*))
    (method-says :preedit nihon)
    (host:wait-for-idle host)
    (click 140 180)
    (host:wait-for-idle host)
    (method-says :commit nihon)
    (host:wait-for-idle host)
    (method-says :commit "a")
    (check "a composition left for another field stays in its own, once, and what comes next goes in the other"
           (wait-for (lambda () (and (string= *field-text* nihon) (string= *second-text* "a"))) 3)
           (list *field-text* *second-text*))
    (method-says :commit nihon)
    (check "nor is the same text taken for it later"
           (wait-for (lambda () (string= *second-text* (format nil "a~a" nihon))) 3)
           *second-text*)
    (bolt:close-window host)
    (wait-for (lambda () (not (host:host-open-p host))))))

(wayland:define-interface "zwp_input_method_manager_v2" 1
  :requests (("get_input_method" "on" "wl_seat" "zwp_input_method_v2") ("destroy" "")))

(wayland:define-interface "zwp_input_method_v2" 1
  :requests (("commit_string" "s") ("set_preedit_string" "sii") ("delete_surrounding_text" "uu")
             ("commit" "u") ("get_input_popup_surface" "no" "zwp_input_popup_surface_v2" "wl_surface")
             ("grab_keyboard" "n") ("destroy" ""))
  :events (("activate" "") ("deactivate" "") ("surrounding_text" "suu") ("text_change_cause" "u")
           ("content_type" "uu") ("done" "") ("unavailable" "")))

(wayland:define-interface "zwp_input_popup_surface_v2" 1
  :requests (("destroy" ""))
  :events (("text_input_rectangle" "iiii")))

(defvar *method* nil)
(defvar *method-active* nil "True while a text field takes the input method's text.")
(defvar *method-next* nil)
(defvar *method-dones* 0)

(defun become-an-input-method ()
  (let ((manager (wayland:bind *connection* "zwp_input_method_manager_v2" 1)))
    (setf *method* (wayland:request manager 0 *seat*))
    (wayland:listen-to *method* (lambda (method opcode arguments)
                                  (declare (ignore method arguments))
                                  (case opcode
                                    (0 (setf *method-next* t))
                                    (1 (setf *method-next* nil))
                                    (5 (incf *method-dones*)
                                       (setf *method-active* *method-next*)))))
    (sync)))

(defun method-says (&key preedit commit)
  "Commit COMMIT, then show PREEDIT being composed, with the cursor at its end."
  ;; A commit counts the DONEs seen: the compositor drops one that has missed any.
  (sync)
  (when commit
    (wayland:request *method* 0 commit))
  (when preedit
    (let ((octets (length (sb-ext:string-to-octets preedit :external-format :utf-8))))
      (wayland:request *method* 1 preedit octets octets)))
  (wayland:request *method* 3 *method-dones*)
  (sync)
  (sleep 0.1))

(defun method-popup ()
  "The input method's popup, a magenta square, which the compositor puts by the caret."
  (let* ((compositor (wayland:bind *connection* "wl_compositor" 4))
         (shm (wayland:bind *connection* "wl_shm" 1))
         (surface (wayland:request compositor 0))
         (popup (wayland:request *method* 4 surface))
         (size (* 4 8 8))
         (fd (cffi:foreign-funcall "memfd_create" :string "popup" :unsigned-int 0 :int)))
    (cffi:with-foreign-object (pixels :uint32 64)
      (dotimes (i 64) (setf (cffi:mem-aref pixels :uint32 i) #xFFFF00FF))
      (cffi:foreign-funcall "write" :int fd :pointer pixels :unsigned-long size :long))
    (let* ((pool (wayland:request shm 0 fd size))
           (buffer (wayland:request pool 0 0 8 8 32 0)))
      (wayland:request surface 1 buffer 0 0)   ; attach
      (wayland:request surface 2 0 0 8 8)      ; damage
      (wayland:request surface 6))             ; commit
    (cffi:foreign-funcall "close" :int fd :int)
    (sync)
    (sleep 0.3)
    (list popup surface)))

(defun magenta (x y width height)
  "Where the popup's color first shows in that part of the screen, as (x y) from its top left, or NIL."
  (multiple-value-bind (pixel-width pixel-height pixels) (capture x y width height)
    (dotimes (i (* pixel-width pixel-height))
      (when (and (= (aref pixels (* 3 i)) 255) (= (aref pixels (+ 1 (* 3 i))) 0) (= (aref pixels (+ 2 (* 3 i))) 255))
        (return (list (/ (mod i pixel-width) *output-scale*) (/ (floor i pixel-width) *output-scale*)))))))

(defun check-input-method ()
  (become-an-input-method)
  ;; Before the popup below: sway 1.11 has crashed on a window opened after one.
  (check-input-method-moving)
  (let* ((host (bolt:open-window #'make-typing-app :title "Linux input" :width 400 :height 200))
         (context (host:host-context host)))
    (host:wait-for-first-frame host)
    (place "Linux input")
    (check "no input method is asked for while nothing takes text"
           (progn (sync) (sleep 0.3) (sync) (not *method-active*)))
    (click 140 114)
    (check "a field taking the keyboard takes the input method"
           (wait-for (lambda () (sync) *method-active*)))
    (let ((popup (method-popup)))
      (host:wait-for-idle host)
      (let ((empty (nth-value 2 (host:frame-pixels host))))
        (method-says :preedit (format nil "~c~c~c" (code-char #x306B) (code-char #x307B) (code-char #x3093)))
        (host:wait-for-idle host)
        (check "what is composed is shown in the field, and is not its text yet"
               (and (not (equalp empty (nth-value 2 (host:frame-pixels host))))
                    (string= *field-text* ""))
               *field-text*))
      ;; The field is from 10, 6 to 310, about 36, in the window at 100, 100.
      (let ((at (magenta 100 100 400 200)))
        (check "the input method's popup is below the caret, after what is composed"
               (and at (< 30 (first at) 110) (< 20 (second at) 50))
               at))
      (method-says :commit (format nil "~c~c" (code-char #x65E5) (code-char #x672C)))
      (check "what is committed goes into the field"
             (holds (format nil "~c~c" (code-char #x65E5) (code-char #x672C))) *field-text*)
      (method-says :commit "a b")
      (check "and what is committed with nothing composed goes in too"
             (holds (format nil "~c~ca b" (code-char #x65E5) (code-char #x672C))) *field-text*)
      (stroke :control #\a)
      (type-keys "keys")
      (check "keys the input method does not take come as keys" (holds "keys") *field-text*)
      (click 450 250)
      (check "nothing taking text lets the input method go"
             (wait-for (lambda () (sync) (not *method-active*)))
             (app-instance:context-text-input-p context))
      (wayland:destroy (first popup) 0)
      (wayland:destroy (second popup) 0))
    (bolt:close-window host)
    (wait-for (lambda () (not (host:host-open-p host))))
    (wayland:destroy *method* 6)
    (sync)))

;;; The portal's file dialogs.

(defvar *chosen* nil "A list of what a file dialog answered with, when it has.")

(defun choose (host kind types name)
  (setf *chosen* nil)
  (ui (lambda ()
        (app-instance:context-choose-file (host:host-context host) kind types name
                                          (lambda (path) (setf *chosen* (list path)))))))

(defun dialog-shown (title)
  (and (wait-for (lambda () (search (format nil "\"name\": \"~a\"" title) (sh "swaymsg" "-t" "get_tree"))) 30)
       (progn (sleep 1) t)))

(defun check-dialogs ()
  (let* ((directory (merge-pathnames "bolt-smoke-files/" (uiop:temporary-directory)))
         (file (namestring (merge-pathnames "note 1.txt" directory)))
         (host (bolt:open-window #'make-typing-app :title "Linux files" :width 300 :height 100)))
    (ensure-directories-exist directory)
    (with-open-file (out file :direction :output :if-exists :supersede)
      (write-line "note" out))
    (host:wait-for-first-frame host)
    (choose host :open '("txt") nil)
    (check "the portal's Open dialog is shown" (dialog-shown "Open File"))
    (check "and the app goes on behind it" (at-rest-p host))
    (type-keys (string-downcase file))
    (sleep 0.5)
    (stroke :return)
    (check "a file chosen in it comes back as its path"
           (wait-for (lambda () (equal *chosen* (list file))) 10) *chosen*)
    (choose host :save '("txt") "draft.txt")
    (check "the Save dialog is shown" (dialog-shown "Save File"))
    (stroke :return)
    (check "and offers the name asked for"
           (wait-for (lambda () (and (first *chosen*) (string= "draft.txt" (file-namestring (first *chosen*))))) 10)
           *chosen*)
    (choose host :open nil nil)
    (dialog-shown "Open File")
    (stroke :escape)
    (check "a dialog cancelled answers with no path" (wait-for (lambda () (equal *chosen* '(nil))) 10) *chosen*)
    (bolt:close-window host)
    (wait-for (lambda () (not (host:host-open-p host))))))

;;; The menu bar, drawn in the window.

(defvar *picked* "" "The item the menus' app was last given.")

(defun make-menus-app ()
  (lambda ()
    (bolt:column (:gap 8)
      (let ((chosen (bolt:app-menu "File" '("Open" ("Save" :key #\s) :separator "Close"))))
        (when chosen (setf *picked* chosen)))
      (let ((chosen (bolt:app-menu "Edit" '("Undo"))))
        (when chosen (setf *picked* chosen)))
      (bolt:label "Menus" :id :words))))

(defun node (host role name)
  "The middle of the node of HOST's window with ROLE and NAME, on the screen, or NIL."
  (let ((found (ui (lambda ()
                     (first (semantics:find-nodes (app-instance:accessibility-tree (host:host-app host))
                                                  :role role :name name))))))
    (when found
      (destructuring-bind (x y width height) (semantics:node-bounds found)
        (list (+ 100 (round (+ x (/ width 2)))) (+ 100 (round (+ y (/ height 2)))))))))

(defun check-menus ()
  (let ((host (bolt:open-window #'make-menus-app :title "Linux menus" :width 360 :height 240)))
    (host:wait-for-first-frame host)
    (place "Linux menus")
    (host:wait-for-idle host)
    (flet ((picked (item)
             (wait-for (lambda () (string= *picked* item)) 3))
           (open-p ()
             (ui (lambda () (semantics:find-nodes (app-instance:accessibility-tree (host:host-app host)) :role :menu)))))
      (let ((file (node host :menu-button "File")))
        (check "the window has a bar of the app's menus" file)
        (when file
          (apply #'click file)
          (check "a press on a title opens its menu" (wait-for #'open-p))
          (let ((item (node host :menu-item "Open")))
            (when item (apply #'click item)))
          (check "and one on an item chooses it, closing the menu"
                 (and (picked "Open") (wait-for (lambda () (not (open-p))))) *picked*)))
      (stroke :control #\s)
      (check "a menu's shortcut chooses its item" (picked "Save") *picked*)
      (stroke :f10)
      (check "F10 opens the first menu" (wait-for #'open-p))
      (stroke :return)
      (check "and Return chooses the item it is on" (picked "Open") *picked*)
      (stroke :alt)
      (check "a tap of Alt opens it too" (wait-for #'open-p))
      (stroke :down)
      (stroke :down)
      (stroke :return)
      (check "and the arrows move in it, past the separator" (picked "Close") *picked*)
      (stroke :alt #\q)
      (sleep 0.3)
      (check "Alt with another key opens nothing" (not (open-p)))
      (stroke :control :alt)
      (sleep 0.3)
      (check "nor does a tap of Alt with Control held" (not (open-p)))
      (stroke :escape)
      ;; Control let go first, so that it is not held when Alt comes up.
      (key :control t)
      (key :alt t)
      (key :control nil)
      (key :alt nil)
      (sleep 0.3)
      (check "though Control is let go before Alt is" (not (open-p)))
      (stroke :alt)
      (stroke :escape)
      (check "and Escape closes what is open" (wait-for (lambda () (not (open-p))))))
    (bolt:close-window host)
    (wait-for (lambda () (not (host:host-open-p host))))))

;;; What a screen reader gets, over the accessibility bus.

(defvar *read-name* "" "What the field of the reading app holds, as of its last frame.")

(defun make-reading-app ()
  (let ((presses 0) (name ""))
    (lambda ()
      (bolt:column (:gap 8)
        (bolt:label (format nil "~d presses" presses) :id :presses)
        (when (bolt:button "Press" :id :press)
          (incf presses))
        (setf name (bolt:text-field name :id :name :width 200))
        (setf *read-name* name)))))

(defun check-screen-reader ()
  "examples/atspi-client.py reads the window and works it, as Orca would."
  (let ((host (bolt:open-window #'make-reading-app :title "Read aloud" :width 360 :height 200)))
    (host:wait-for-first-frame host)
    (when *sway* (place "Read aloud"))
    (host:wait-for-idle host)
    (let* ((output (sh "timeout" "60" "python3"
                       (namestring (asdf:system-relative-pathname "almighty-bolt" "examples/atspi-client.py"))
                       "Linux check" "Read aloud"))
           (lines (uiop:split-string output :separator '(#\Newline))))
      (flet ((said (word)
               (let* ((start (format nil "~a " word))
                      (line (find-if (lambda (line) (uiop:string-prefix-p start line)) lines)))
                 (and line (subseq line (length start)))))
             (button-place ()
               (ui (lambda ()
                     (let ((button (first (semantics:find-nodes
                                           (app-instance:accessibility-tree (host:host-app host))
                                           :role :button :name "Press"))))
                       (format nil "~{~d~^ ~}" (mapcar #'round (semantics:node-bounds button))))))))
        ;; Under sway the new window has the keyboard; another desktop gives it as it pleases.
        (check "a screen reader finds the window, and which has the keyboard"
               (member (said "window") (if *sway* '("True True") '("True True" "True False")) :test #'equal)
               output)
        (check "and reads its label" (equal (said "label") "0 presses") (said "label"))
        (check "and where its button is" (equal (said "button") (button-place))
               (list (said "button") (button-place)))
        (check "and is told a press of it was done" (equal (said "action") "click True") (said "action"))
        (check "and it hears what the label says after" (equal (said "heard") "1 presses") (said "heard"))
        (check "what it types goes into the field"
               (and (equal (said "field") "Ada Lovelace") (equal *read-name* "Ada Lovelace"))
               (list (said "field") *read-name*))))
    (bolt:close-window host)
    (wait-for (lambda () (not (host:host-open-p host))))))

(defun redefined ()
  "Compiled again by the check of hot reload."
  1)

(defun check-windows (host)
  "More windows, opened from this thread while the loop runs."
  (let ((second (host:open-host (make-instance 'probe :generation 1) :title "Second" :width 200
                                                                     :height 150 :main nil)))
    (check "a second window opens while the first is open" (host:wait-for-first-frame second))
    (check "and takes the keyboard from it"
           (wait-for (lambda () (and (host:host-keyboard-state second) (not (host:host-keyboard-state host))))))
    (check "which the first is told"
           (latest host 'event:focus-event (lambda (e) (not (event:focus-event-focused-p e)))))
    (let ((owned (host:open-host (make-instance 'probe :generation 1) :title "Owned" :width 160
                                                                      :height 100 :main nil :owner second)))
      (check "a window that belongs to another opens" (host:wait-for-first-frame owned))
      (host:close-host :host second)
      (check "closing a window closes the windows that belong to it"
             (wait-for (lambda () (not (host:host-open-p owned))))))
    (check "and leaves the loop running while a window is open"
           (and (eq (host:event-loop-state) :running) (host:host-open-p host)))
    (let ((third (host:open-host (make-instance 'probe :generation 1) :title "Third" :width 200
                                                                       :height 150 :main nil)))
      (host:wait-for-first-frame third)
      (swaymsg "[title=\"^Third$\"] kill")
      (check "a window the compositor asks to close closes"
             (wait-for (lambda () (not (host:host-open-p third))))))))

(defun check-no-compositor ()
  "With no compositor to connect to, the caller is told, and a later window opens."
  (let ((display (uiop:getenv "WAYLAND_DISPLAY")))
    (flet ((open-one ()
             (host:open-host (make-instance 'probe :generation 1) :title "No compositor" :width 100
                                                                  :height 100)))
      (unwind-protect
           (progn
             (setf (uiop:getenv "WAYLAND_DISPLAY") "no-such-compositor")
             (let ((said (handler-case (progn (open-one) nil)
                           (error (condition) (princ-to-string condition)))))
               (check "with no compositor, opening a window is an error that says so"
                      (search "no Wayland compositor" said) said)))
        (setf (uiop:getenv "WAYLAND_DISPLAY") display))
      (let ((host (open-one)))
        (check "and a window opens once there is one again" (host:wait-for-first-frame host))
        (host:close-host :host host)
        (wait-for (lambda () (null (host:event-loop-state))) 10)))))

(defun check-run-app ()
  "A program that is only its window: RUN-APP on its main thread, ended by closing the window."
  (let* ((script (namestring (merge-pathnames "bolt-smoke-run-app.lisp" (uiop:temporary-directory)))))
    (with-open-file (out script :direction :output :if-exists :supersede)
      (format out "(require :asdf)~%~
                   (asdf:initialize-source-registry (list :source-registry (list :tree ~s) ~
                     :ignore-inherited-configuration))~%~
                   (asdf:load-system \"almighty-bolt-examples\")~%~
                   (uiop:symbol-call :almighty-bolt :run-app ~
                     (uiop:find-symbol* :make-counter :almighty-bolt-examples/counter) ~
                     :title \"Only a window\" :width 360 :height 160)~%~
                   (sb-ext:exit :code 3)~%"
              (namestring (uiop:getcwd))))
    (let ((process (uiop:launch-program (list (first sb-ext:*posix-argv*) "--non-interactive" "--no-sysinit"
                                              "--no-userinit" "--load" script)
                                        :output nil :error-output nil)))
      (check "a program that calls RUN-APP opens its window"
             (wait-for (lambda () (search "Only a window" (sh "swaymsg" "-t" "get_tree"))) 120))
      (sleep 0.5)
      ;; The loop is on this program's main thread, where the GNOME title bar's GTK loads.
      (let ((count (string-trim
                    '(#\Space #\Newline)
                    (sh "timeout" "40" "python3" "-c"
                        (format nil "import pyatspi, sys; print(sum(1 for a in pyatspi.Registry.getDesktop(0) ~
                                     if a is not None and a.get_process_id() == int(sys.argv[1])))")
                        (princ-to-string (uiop:process-info-pid process))))))
        (check "which is one application on the accessibility bus" (equal count "1") count))
      (swaymsg "[title=\"^Only a window$\"] kill")
      (check "and ends when the window is closed"
             (wait-for (lambda () (not (uiop:process-alive-p process))) 20))
      (when (uiop:process-alive-p process)
        (uiop:terminate-process process :urgent t))
      (check "with status 0" (eql (uiop:wait-process process) 0)))))

(defun exits-from-another-thread-p ()
  "A Lisp whose main thread runs the windows' loop, as under an editor, exits when another thread
asks it to, and does not hang. SBCL would kill one that did after ten seconds, so it is told to wait."
  (let ((script (namestring (merge-pathnames "bolt-smoke-exit.lisp" (uiop:temporary-directory)))))
    (with-open-file (out script :direction :output :if-exists :supersede)
      (format out "(require :asdf)~%~
                   (asdf:initialize-source-registry (list :source-registry (list :tree ~s) ~
                     :ignore-inherited-configuration))~%~
                   (asdf:load-system \"almighty-bolt-examples\")~%~
                   (setf sb-ext:*exit-timeout* nil)~%~
                   (sb-thread:make-thread~%~
                     (lambda ()~%~
                       (uiop:symbol-call :almighty-bolt :open-window ~
                         (uiop:find-symbol* :make-counter :almighty-bolt-examples/counter) ~
                         :title \"About to exit\" :width 360 :height 160)~%~
                       (sb-ext:exit :code 3)))~%~
                   (sleep 600)~%"
              (namestring (uiop:getcwd))))
    (let ((process (uiop:launch-program (list (first sb-ext:*posix-argv*) "--non-interactive" "--no-sysinit"
                                              "--no-userinit" "--load" script)
                                        :output nil :error-output nil)))
      (wait-for (lambda () (not (uiop:process-alive-p process))) 120)
      (when (uiop:process-alive-p process)
        (uiop:terminate-process process :urgent t))
      (eql (uiop:wait-process process) 3))))

(defun check-another-thread ()
  "A window opened from a thread that is not the main one, as an editor's REPL is: the loop takes the
main thread, which GNOME's own title bars need."
  (let* ((on-main :not-opened)
         (opener (sb-thread:make-thread
                  (lambda ()
                    (handler-case
                        (let ((host (host:open-host (make-instance 'probe :generation 1) :title "From a thread"
                                                                                       :width 300 :height 200)))
                          (setf on-main (ui (lambda () (sb-thread:main-thread-p))))
                          (host:close-host :host host))
                      (error (condition) (setf on-main (princ-to-string condition)))))
                  :name "editor")))
    ;; The loop interrupts this wait, and gives the thread back when the window has closed.
    (sb-thread:join-thread opener :default nil :timeout 60)
    (check "a window opened from another thread has the loop on the main thread" (eq on-main t) on-main)
    (check "and closing it gives the main thread back" (null (host:event-loop-state)) (host:event-loop-state))
    (check "a Lisp with such a window open can exit" (exits-from-another-thread-p))))

(defun run ()
  (setf *sway* (and (uiop:getenv "SWAYSOCK") (search "HEADLESS-1" (sh "swaymsg" "-t" "get_outputs")) t))
  (setf device:*debug-layer* t
        linux-host:*clear-color* '(0.2 0.4 0.6 1))
  (if *sway*
      (become-a-person)
      (format t "~&     This is not a headless sway of the check's own, so what a person does (the ~
                 pointer, the keys, resizing, the desktop's dialogs) is left out.~%"))
  (let ((scale (let ((set (uiop:getenv "SCALE")))
                 (if set (let ((*read-eval* nil)) (read-from-string set)) 1))))
    (setf *output-scale* scale)
    (let* ((generation 1)
           (host (host:open-host (make-instance 'probe :generation 1)
                                 :title "Linux check" :width 400 :height 300
                                 :rebuild (lambda () (make-instance 'probe :generation (incf generation)))))
           (device (renderer:renderer-device (host:host-renderer host))))
      (check "the window draws a frame" (host:wait-for-first-frame host))
      (format t "~&     OpenGL: ~a, debug ~:[off~;on~]~%" (device:device-renderer-name device)
              (device:device-debug-p device))
      (when *sway* (place "Linux check"))
      (host:wait-for-idle host)
      (let ((context (host:host-context host)))
        ;; A desktop's scale is its own.
        (unless *sway* (setf scale (app-instance:context-scale context)))
        (check "the window has the output's scale" (wait-for (lambda () (= (app-instance:context-scale context) scale)))
               (app-instance:context-scale context))
        (check "its pixels are the size asked for, at that scale"
               (equal (pixel-size host) (list (round (* 400 scale)) (round (* 300 scale))))
               (pixel-size host))
        (check "and the frame has the size in points" (and (= (app-instance:context-width context) 400)
                                                          (= (app-instance:context-height context) 300))))
      (check-frame host scale)
      ;; A desktop may give the window the keyboard, and then say the pointer is on it, a moment after
      ;; its first frame, each of which draws another: they are waited for first.
      (wait-for (lambda () (host:host-keyboard-state host)) 2)
      (sleep 0.5)
      (check "the window makes no frames when nothing is asked" (at-rest-p host))
      (let ((before (get-internal-run-time)))
        (sleep 1.5)
        (let ((used (/ (- (get-internal-run-time) before) internal-time-units-per-second)))
          (check "and the windows' thread sleeps: the process takes almost no processor time" (< used 0.1)
                 (format nil "~,3f s of 1.5" used))))
      (let ((before (frames host)))
        (host:request-host-frame host)
        (check "a frame asked for from another thread is made" (wait-for (lambda () (> (frames host) before))))
        (check "and then the window rests again" (at-rest-p host)))
      (check "call-on-ui-thread runs on the windows' thread and returns its values"
             (equal (multiple-value-list
                     (ui (lambda () (values (host:ui-thread-p host:*platform*) 42))))
                    '(t 42)))
      (check "an error there is signalled in the caller"
             (handler-case (progn (ui (lambda () (error "inside"))) nil)
               (error (condition) (search "inside" (princ-to-string condition)))))
      (when *sway*
        (check-pointer host)
        (check-resize host)
        (check-scales host scale)
        (check-hidden host)
        (check-keyboard)
        (check-appearance)
        (check-input-method)
        (check-dialogs)
        (check-menus)
        (check-windows host))
      (check-screen-reader)
      (let ((read (bolt:load-image (asdf:system-relative-pathname "almighty-bolt"
                                                                  "t/fixtures/images/test-image@2x.png"))))
        (check "load-image reads a PNG, at the scale its name gives"
               (and (= (image:image-pixel-width read) 4) (= (image:image-scale read) 2))
               read))
      (compile 'redefined '(lambda () 2))
      (check "compiling a definition makes the app again"
             (wait-for (lambda () (= (generation (host:host-app host)) 2)) 10))
      (check "and the window rests after it" (at-rest-p host))
      (ui (lambda () (device:report-debug-messages device)))
      (check "OpenGL found nothing wrong in any frame" (zerop (device:device-debug-count device))
             (device:device-debug-count device))
      (host:close-host :host host)
      (check "the window closes" (wait-for (lambda () (not (host:host-open-p host)))))
      (check "and the loop stops" (wait-for (lambda () (null (host:event-loop-state))) 10))
      (let ((again (host:open-host (make-instance 'probe :generation 1) :title "Linux check, again"
                                                                        :width 300 :height 200)))
        (check "a window opened after the loop stopped starts it again" (host:wait-for-first-frame again))
        (host:close-host :host again)
        (check "and it closes too" (wait-for (lambda () (null (host:event-loop-state))) 10)))
      (check-no-compositor)
      (check-another-thread)
      (when *sway* (check-run-app)))))

(handler-case (run)
  (error (condition)
    (check "the check ran to the end" nil (princ-to-string condition))))
(format t "~&~:[The Linux check FAILED (~d)~;The Linux check passed~]~%" (zerop *failures*) *failures*)
(finish-output)
(uiop:quit (if (zerop *failures*) 0 1))
