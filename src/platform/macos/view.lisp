(defpackage #:almighty-bolt/platform/macos/view
  (:use #:cl)
  (:local-nicknames (#:objc #:almighty-bolt/platform/macos/objc)
                    (#:a11y #:almighty-bolt/platform/macos/accessibility)
                    (#:clock #:almighty-bolt/clock)
                    (#:event #:almighty-bolt/event)
                    (#:main-queue #:almighty-bolt/platform/macos/main-queue)
                    (#:ns-event #:almighty-bolt/platform/macos/ns-event))
  (:export #:make-metal-view
           #:metal-view-object
           #:metal-view-bridge
           #:metal-view-device
           #:request-draw
           #:view-appearance
           #:set-view-cursor
           #:metal-view-cursor
           #:cursor-object
           #:end-composition))

(in-package #:almighty-bolt/platform/macos/view)

;;; A Metal view: an MTKView that draws only when asked, and tells Lisp about
;;; drawing, resizing and input. The class is made at run time as a subclass of
;;; MTKView that is its own delegate, so that no C is needed. Each method finds
;;; the Lisp side of its object through an integer kept in an instance variable.

(defstruct (metal-view (:constructor %make-metal-view))
  (object 0 :type (unsigned-byte 64))
  (device 0 :type (unsigned-byte 64))
  (index 0 :type fixnum)
  (on-draw #'identity :type function)
  (on-resize (lambda (view width height) (declare (ignore view width height)))
   :type function)
  (event-handler #'identity :type function)
  ;; Called when the input method asks where the caret is, or whether text is wanted. Returns
  ;; whether the app takes text input and the caret's x, y, width and height in the view.
  (text-input (lambda () (values nil 0f0 0f0 0f0 0f0)) :type function)
  ;; Text input: whether an input method composition is going on, what the text of it is, and the
  ;; key that is being interpreted, which a command is given to the app as.
  (marked nil)
  (marked-text "" :type string)
  (pending-key nil)
  ;; What a screen reader reads (the accessibility bridge), or NIL for a view that has none.
  (bridge nil)
  ;; Called with the view when the system goes from dark to light or back.
  (on-appearance #'identity :type function)
  ;; The shape the pointer has over the view (SET-VIEW-CURSOR), and whether the pointer is in it.
  (cursor :arrow :type keyword)
  (pointer-inside nil))

(defvar *view-slot-offset* 0
  "Offset of the instance variable that holds a view's index.")

(declaim (inline view-of))
(defun view-of (object)
  (objc:registered-object (objc:instance-slot object *view-slot-offset*)))

;;; Drawing and resizing (MTKViewDelegate)

(objc:define-callback view-draw sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (sender sb-alien:unsigned-long))
  (let ((view (view-of self)))
    (funcall (metal-view-on-draw view) view)))

(objc:define-callback view-drawable-size-will-change sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (sender sb-alien:unsigned-long)
     (width sb-alien:double) (height sb-alien:double))
  ;; The CGSize argument arrives in the registers of two doubles.
  (let ((view (view-of self)))
    (funcall (metal-view-on-resize view) view width height)))

;;; Dark or light

(defun view-appearance (object)
  "Whether the view OBJECT is shown dark or light now, as the system is: :dark or :light. (The
high-contrast dark appearance is dark too.)"
  (let ((name (objc:lisp-string (objc:msg-send :id (objc:msg-send :id object "effectiveAppearance") "name"))))
    (if (search "Dark" name) :dark :light)))

(objc:define-callback view-appearance-changed sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
  (let ((view (view-of self)))
    (funcall (metal-view-on-appearance view) view)))

;;; The shape of the pointer. The app says it each frame; the view shows it while the pointer is in it,
;;; and AppKit asks again (cursorUpdate:) when the pointer comes in.

(defun cursor-object (shape)
  "The NSCursor for SHAPE, one of the context's cursors."
  (objc:msg-send :id (objc:objc-class "NSCursor")
                 (ecase shape
                   (:arrow "arrowCursor")
                   (:text "IBeamCursor")
                   (:pointing-hand "pointingHandCursor")
                   (:crosshair "crosshairCursor")
                   (:open-hand "openHandCursor")
                   (:closed-hand "closedHandCursor")
                   (:not-allowed "operationNotAllowedCursor")
                   (:resize-left-right "resizeLeftRightCursor")
                   (:resize-up-down "resizeUpDownCursor"))))

(defun set-view-cursor (view shape)
  "Give the pointer SHAPE while it is over VIEW. Call on the main thread."
  (unless (eq shape (metal-view-cursor view))
    (setf (metal-view-cursor view) shape)
    (when (metal-view-pointer-inside view)
      (objc:msg-send :void (cursor-object shape) "set"))))

(objc:define-callback view-cursor-update sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (event sb-alien:unsigned-long))
  (let ((view (view-of self)))
    (setf (metal-view-pointer-inside view) t)
    (objc:msg-send :void (cursor-object (metal-view-cursor view)) "set")))

;;; The Edit menu's commands. A menu item's shortcut is taken by the menu before the view sees the
;;; key, and its command is sent to the view (the first responder); a command chosen with the pointer
;;; comes the same way. Either way the app is given the key that the command's shortcut is, so that
;;; Edit > Copy does what Command-C does in whatever has the keyboard.

(defmacro define-edit-command (name character physical-key &rest modifiers)
  `(objc:define-callback ,name sb-alien:void
       ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (sender sb-alien:unsigned-long))
     (let ((view (view-of self)))
       (funcall (metal-view-event-handler view)
                (event:make-key-event :timestamp (clock:now-ns) :kind :down :logical-key ,character
                                      :physical-key ,physical-key
                                      :modifiers (logior event:+modifier-super+ ,@modifiers))))))

(objc:define-callback view-app-menu-item sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (sender sb-alien:unsigned-long))
  "An item of the app's own menus was chosen: the app is told which, by the menu's title and its."
  (let ((view (view-of self)))
    (funcall (metal-view-event-handler view)
             (event:make-menu-event :timestamp (clock:now-ns)
                                    :menu (objc:lisp-string (objc:msg-send :id (objc:msg-send :id sender "menu") "title"))
                                    :item (objc:lisp-string (objc:msg-send :id sender "title"))))))

(define-edit-command view-undo #\z 6)
(define-edit-command view-redo #\z 6 event:+modifier-shift+)
(define-edit-command view-cut #\x 7)
(define-edit-command view-copy #\c 8)
(define-edit-command view-paste #\v 9)
(define-edit-command view-select-all #\a 0)

(objc:define-callback view-delete sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (sender sb-alien:unsigned-long))
  "Edit > Delete: the app is given the Delete key (Backspace, 51), with nothing held."
  (let ((view (view-of self)))
    (funcall (metal-view-event-handler view)
             (event:make-key-event :timestamp (clock:now-ns) :kind :down :logical-key #\Backspace
                                   :physical-key 51 :modifiers 0))))

;;; Answers to AppKit's questions about the view

(objc:define-callback view-yes sb-alien:unsigned-char
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
  1)

(objc:define-callback view-yes-for-event sb-alien:unsigned-char
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (event sb-alien:unsigned-long))
  1)

;;; Input

(defmacro define-pointer-callback (name kind)
  `(objc:define-callback ,name sb-alien:void
       ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (event sb-alien:unsigned-long))
     (let ((view (view-of self)))
       ,@(case kind
           ((:enter :move) '((setf (metal-view-pointer-inside view) t)))
           (:leave '((setf (metal-view-pointer-inside view) nil))))
       (funcall (metal-view-event-handler view)
                (ns-event:pointer-event-from-ns-event event self ,kind)))))

(define-pointer-callback view-mouse-down :down)
(define-pointer-callback view-mouse-up :up)
(define-pointer-callback view-mouse-moved :move)
(define-pointer-callback view-mouse-entered :enter)
(define-pointer-callback view-mouse-exited :leave)

(objc:define-callback view-scroll-wheel sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (event sb-alien:unsigned-long))
  (funcall (metal-view-event-handler (view-of self))
           (ns-event:wheel-event-from-ns-event event self)))

(objc:define-callback view-key-down sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (event sb-alien:unsigned-long))
  (let* ((view (view-of self))
         (key (ns-event:key-event-from-ns-event event :down)))
    (if (and (funcall (metal-view-text-input view))
             (not (event:modifier-down-p (event:key-event-modifiers key) event:+modifier-super+))
             ;; A Control chord is a command of the text's, or the app's, except while something is
             ;; being composed: then it is the input method's first (Control-K makes katakana).
             (not (and (event:modifier-down-p (event:key-event-modifiers key) event:+modifier-control+)
                       (not (metal-view-marked view))))
             ;; Option-Tab types nothing: with Shift AppKit's key bindings have no command for it and
             ;; insert U+0019 as text. It is the app's as a key, unless a composition is going on,
             ;; which is the input method's to end.
             (not (and (eql (event:key-event-logical-key key) #\Tab)
                       (event:modifier-down-p (event:key-event-modifiers key) event:+modifier-alt+)
                       (not (metal-view-marked view)))))
        ;; The app takes text. The key goes to the input method, which answers by inserting text,
        ;; composing, or, for a key that is a command (an arrow, Return), by calling
        ;; DOCOMMANDBYSELECTOR:, which gives the app the key as it is.
        (progn
          (setf (metal-view-pending-key view) key)
          (unwind-protect
               (objc:msg-send :void self "interpretKeyEvents:"
                              (:id (objc:msg-send :id (objc:objc-class "NSArray") "arrayWithObject:" (:id event))))
            (setf (metal-view-pending-key view) nil)))
        (funcall (metal-view-event-handler view) key))))

;;; AppKit keeps two chords from KEYDOWN: that are the app's here: Command-period, which cancels what
;;; is asked, and Control-Tab, which it would use to walk its own views. Both are first offered as key
;;; equivalents, which is where the view takes them.

(objc:define-callback view-perform-key-equivalent sb-alien:unsigned-char
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (event sb-alien:unsigned-long))
  (let* ((key (ns-event:key-event-from-ns-event event :down))
         (modifiers (event:key-event-modifiers key)))
    (cond ((or (and (eql (event:key-event-logical-key key) #\.)
                    (eql modifiers event:+modifier-super+))
               (and (eql (event:key-event-logical-key key) #\Tab)
                    (eql (logandc2 modifiers event:+modifier-shift+) event:+modifier-control+)))
           (funcall (metal-view-event-handler (view-of self)) key)
           1)
          (t 0))))

(objc:define-callback view-key-up sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (event sb-alien:unsigned-long))
  (funcall (metal-view-event-handler (view-of self))
           (ns-event:key-event-from-ns-event event :up)))

;;; Text input (NSTextInputClient). While the app takes text (its context says so), a key goes to the
;;; input method, and what comes back is a TEXT-INPUT-EVENT for text that is to be inserted as it is
;;; and COMPOSITION-EVENTs for text that is being composed (an input method's preedit, with a
;;; selection in it) and that was then committed; keys that are commands are given as key events.
;;; Ranges are in UTF-16 units, as Cocoa has them, and the views of the app do not use them: a
;;; replacement range is ignored, since the app has its own caret and selection.

(defconstant +not-found+ (1- (expt 2 63)) "NSNotFound.")

(defun plain-string (object)
  "The Lisp string of OBJECT, an NSString or an NSAttributedString."
  (let ((string (if (objc:msg-send :bool object "isKindOfClass:" (:id (objc:objc-class "NSAttributedString")))
                    (objc:msg-send :id object "string")
                    object)))
    (objc:lisp-string string)))

(defun utf-16-length (text &optional (end (length text)))
  "How many UTF-16 units the first END characters of TEXT take."
  (loop :for i :below end
        :sum (if (> (char-code (char text i)) #xFFFF) 2 1)))

(defun characters-in (text units)
  "How many characters of TEXT are in its first UNITS UTF-16 units."
  (let ((count 0) (taken 0))
    (loop :for character :across text
          :while (< taken units)
          :do (incf taken (if (> (char-code character) #xFFFF) 2 1))
              (incf count))
    count))

(defvar *range-result* nil
  "Where the methods that return an NSRange put it. A callback returns a structure by value, and
this is a place for it that is not allocated again for each call.")
(defvar *rect-result* nil
  "The same for the methods that return an NSRect.")

(objc:define-startup text-input-results
  (setf *range-result* (sb-alien:make-alien (sb-alien:struct almighty-bolt/platform/macos/objc::ns-range))
        *rect-result* (sb-alien:make-alien (sb-alien:struct almighty-bolt/platform/macos/objc::cg-rect))))

(defun range-result (location length)
  (setf (sb-alien:slot *range-result* 'almighty-bolt/platform/macos/objc::location) location
        (sb-alien:slot *range-result* 'almighty-bolt/platform/macos/objc::length) length)
  (sb-alien:deref *range-result*))

(defun rect-result (x y width height)
  (let ((origin (sb-alien:slot *rect-result* 'almighty-bolt/platform/macos/objc::origin))
        (size (sb-alien:slot *rect-result* 'almighty-bolt/platform/macos/objc::size)))
    (setf (sb-alien:slot origin 'almighty-bolt/platform/macos/objc::x) x
          (sb-alien:slot origin 'almighty-bolt/platform/macos/objc::y) y
          (sb-alien:slot size 'almighty-bolt/platform/macos/objc::width) width
          (sb-alien:slot size 'almighty-bolt/platform/macos/objc::height) height))
  (sb-alien:deref *rect-result*))

(objc:define-callback view-insert-text sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (string sb-alien:unsigned-long)
     (location sb-alien:unsigned-long) (length sb-alien:unsigned-long))
  (let* ((view (view-of self))
         (text (plain-string string)))
    (cond ((metal-view-marked view)
           ;; The composition ends with this text.
           (setf (metal-view-marked view) nil
                 (metal-view-marked-text view) "")
           (funcall (metal-view-event-handler view)
                    (event:make-composition-event :timestamp (clock:now-ns) :kind :committed :text text)))
          (t
           (funcall (metal-view-event-handler view)
                    (event:make-text-input-event :timestamp (clock:now-ns) :text text))))))

(objc:define-callback view-set-marked-text sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (string sb-alien:unsigned-long)
     (selected-location sb-alien:unsigned-long) (selected-length sb-alien:unsigned-long)
     (replacement-location sb-alien:unsigned-long) (replacement-length sb-alien:unsigned-long))
  (let* ((view (view-of self))
         (text (plain-string string))
         (started (not (metal-view-marked view))))
    (cond ((zerop (length text))
           ;; The composition was emptied: it is over, with nothing in it.
           (when (metal-view-marked view)
             (setf (metal-view-marked view) nil
                   (metal-view-marked-text view) "")
             (funcall (metal-view-event-handler view)
                      (event:make-composition-event :timestamp (clock:now-ns) :kind :committed :text ""))))
          (t
           (setf (metal-view-marked view) t
                 (metal-view-marked-text view) text)
           (let* ((start (min (length text) (characters-in text selected-location)))
                  (end (min (length text) (characters-in text (+ selected-location selected-length)))))
             (funcall (metal-view-event-handler view)
                      (event:make-composition-event :timestamp (clock:now-ns)
                                                    :kind (if started :started :changed)
                                                    :text text :selection-start start
                                                    :selection-length (- end start))))))))

(objc:define-callback view-unmark-text sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
  (let ((view (view-of self)))
    (when (metal-view-marked view)
      ;; Unmarking keeps the text as it was typed: it is committed.
      (let ((text (metal-view-marked-text view)))
        (setf (metal-view-marked view) nil
              (metal-view-marked-text view) "")
        (funcall (metal-view-event-handler view)
                 (event:make-composition-event :timestamp (clock:now-ns) :kind :committed :text text))))))

;;; When the app stops taking text with a composition going on (what had the keyboard lost it), the
;;; input method is told to drop what it was composing, at once: otherwise it goes on showing its
;;; candidates, and what it commits later goes to whatever takes text then.

(defun end-composition (view)
  "Drop the input method's composition in VIEW, if there is one. The host calls it after a frame in
which nothing takes text."
  (when (metal-view-marked view)
    (setf (metal-view-marked view) nil
          (metal-view-marked-text view) "")
    (let ((input (objc:msg-send :id (metal-view-object view) "inputContext")))
      (unless (zerop input)
        (objc:msg-send :void input "discardMarkedText"))))
  nil)

(objc:define-callback view-has-marked-text sb-alien:unsigned-char
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
  (if (metal-view-marked (view-of self)) 1 0))

(sb-alien:define-alien-callable view-marked-range (sb-alien:struct almighty-bolt/platform/macos/objc::ns-range)
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
  cmd
  (let ((view (view-of self)))
    (if (metal-view-marked view)
        (range-result 0 (utf-16-length (metal-view-marked-text view)))
        (range-result +not-found+ 0))))

(sb-alien:define-alien-callable view-selected-range (sb-alien:struct almighty-bolt/platform/macos/objc::ns-range)
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
  self cmd
  ;; The app has its own selection, which the input method is not told of.
  (range-result +not-found+ 0))

(objc:define-callback view-valid-attributes sb-alien:unsigned-long
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
  (objc:msg-send :id (objc:objc-class "NSArray") "array"))

(objc:define-callback view-substring sb-alien:unsigned-long
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long)
     (location sb-alien:unsigned-long) (length sb-alien:unsigned-long)
     (actual sb-alien:unsigned-long))
  ;; The app's text is not given to the input method (no reconversion).
  0)

(objc:define-callback view-character-index sb-alien:unsigned-long
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long)
     (x sb-alien:double) (y sb-alien:double))
  0)

(defun view-screen-rect (object x y width height)
  "The rectangle X, Y, WIDTH by HEIGHT of the view OBJECT (points, from its top left, as the view is
flipped) on the screen, as four values, in the screen's own coordinates (from the bottom left). Worked
out when it is asked, so that a window that was moved is where it is."
  (multiple-value-bind (wx wy ww wh)
      (objc:msg-send :rect object "convertRect:toView:" (:rect x y width height) (:id 0))
    (let ((window (objc:msg-send :id object "window")))
      (if (zerop window)
          (values wx wy ww wh)
          (objc:msg-send :rect window "convertRectToScreen:" (:rect wx wy ww wh))))))

(sb-alien:define-alien-callable view-first-rect (sb-alien:struct almighty-bolt/platform/macos/objc::cg-rect)
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long)
     (location sb-alien:unsigned-long) (length sb-alien:unsigned-long)
     (actual sb-alien:unsigned-long))
  cmd location length actual
  (handler-case
      (multiple-value-bind (active x y width height) (funcall (metal-view-text-input (view-of self)))
        (declare (ignore active))
        ;; The caret is in the view's own coordinates (the view is flipped, with its origin at
        ;; the top left); the input method wants the place on the screen.
        (multiple-value-bind (sx sy sw sh) (view-screen-rect self x y width height)
          (rect-result sx sy sw sh)))
    (error (condition)
      (format *error-output* "~&Error in the callback view-first-rect: ~a~%" condition)
      (rect-result 0d0 0d0 0d0 0d0))))

(objc:define-callback view-do-command sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (selector sb-alien:unsigned-long))
  ;; A key that the input method did not take as text, such as an arrow or Return, is a key.
  (let* ((view (view-of self))
         (key (metal-view-pending-key view)))
    (when key
      (setf (metal-view-pending-key view) nil)
      (funcall (metal-view-event-handler view) key))))

;;; Accessibility. The view is not an element itself: what a screen reader reads is the elements that
;;; the bridge makes from the semantic tree, which the view hands out as its children, finds under a
;;; point and names as the one that has the keyboard.

(objc:define-callback view-ax-children sb-alien:unsigned-long
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
  (let ((bridge (metal-view-bridge (view-of self))))
    (if bridge (a11y:bridge-children bridge) 0)))

(objc:define-callback view-ax-hit-test sb-alien:unsigned-long
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long)
     (x sb-alien:double) (y sb-alien:double))
  (let* ((bridge (metal-view-bridge (view-of self)))
         (hit (if bridge (a11y:bridge-hit-test bridge x y) 0)))
    (if (zerop hit) self hit)))

;;; With no widget holding the keyboard it answers nothing, not the view: the view is not an element,
;;; and VoiceOver, put on it when the window came to the front, called it "unknown" and could not go
;;; from it to the widgets. Answered nothing, VoiceOver goes to the first widget of the window.
(objc:define-callback view-ax-focused sb-alien:unsigned-long
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
  (let ((bridge (metal-view-bridge (view-of self))))
    (if bridge (a11y:bridge-focused-element bridge) 0)))

;;; The class. Dragging and the right and other buttons are reported as the
;;; same pointer events (a drag is a move with buttons down), so their methods
;;; use the same callbacks.

(objc:define-runtime-class *view-class* "AlmightyBoltView" "MTKView"
  :ivars '(("lispSlot" 8 3 "Q"))
  :methods '(("drawInMTKView:" "v@:@" view-draw)
             ("mtkView:drawableSizeWillChange:" "v@:@{CGSize=dd}"
              view-drawable-size-will-change)
             ("isFlipped" "B@:" view-yes)
             ("viewDidChangeEffectiveAppearance" "v@:" view-appearance-changed)
             ("acceptsFirstResponder" "B@:" view-yes)
             ("acceptsFirstMouse:" "B@:@" view-yes-for-event)
             ("mouseDown:" "v@:@" view-mouse-down)
             ("rightMouseDown:" "v@:@" view-mouse-down)
             ("otherMouseDown:" "v@:@" view-mouse-down)
             ("mouseUp:" "v@:@" view-mouse-up)
             ("rightMouseUp:" "v@:@" view-mouse-up)
             ("otherMouseUp:" "v@:@" view-mouse-up)
             ("mouseDragged:" "v@:@" view-mouse-moved)
             ("rightMouseDragged:" "v@:@" view-mouse-moved)
             ("otherMouseDragged:" "v@:@" view-mouse-moved)
             ("mouseMoved:" "v@:@" view-mouse-moved)
             ("mouseEntered:" "v@:@" view-mouse-entered)
             ("mouseExited:" "v@:@" view-mouse-exited)
             ("cursorUpdate:" "v@:@" view-cursor-update)
             ("scrollWheel:" "v@:@" view-scroll-wheel)
             ("keyDown:" "v@:@" view-key-down)
             ("keyUp:" "v@:@" view-key-up)
             ;; The Edit menu
             ("appMenuItem:" "v@:@" view-app-menu-item)
             ("undo:" "v@:@" view-undo)
             ("redo:" "v@:@" view-redo)
             ("cut:" "v@:@" view-cut)
             ("copy:" "v@:@" view-copy)
             ("paste:" "v@:@" view-paste)
             ("delete:" "v@:@" view-delete)
             ("selectAll:" "v@:@" view-select-all)
             ;; NSTextInputClient
             ("insertText:replacementRange:" "v@:@{_NSRange=QQ}" view-insert-text)
             ("setMarkedText:selectedRange:replacementRange:" "v@:@{_NSRange=QQ}{_NSRange=QQ}"
              view-set-marked-text)
             ("unmarkText" "v@:" view-unmark-text)
             ("hasMarkedText" "B@:" view-has-marked-text)
             ("markedRange" "{_NSRange=QQ}@:" view-marked-range)
             ("selectedRange" "{_NSRange=QQ}@:" view-selected-range)
             ("validAttributesForMarkedText" "@@:" view-valid-attributes)
             ("attributedSubstringForProposedRange:actualRange:" "@@:{_NSRange=QQ}^{_NSRange=QQ}"
              view-substring)
             ("characterIndexForPoint:" "Q@:{CGPoint=dd}" view-character-index)
             ("firstRectForCharacterRange:actualRange:"
              "{CGRect={CGPoint=dd}{CGSize=dd}}@:{_NSRange=QQ}^{_NSRange=QQ}" view-first-rect)
             ("performKeyEquivalent:" "c@:@" view-perform-key-equivalent)
             ("doCommandBySelector:" "v@::" view-do-command)
             ;; Accessibility
             ("accessibilityChildren" "@@:" view-ax-children)
             ("accessibilityHitTest:" "@@:{CGPoint=dd}" view-ax-hit-test)
             ("accessibilityFocusedUIElement" "@@:" view-ax-focused))
  :protocols '("NSTextInputClient"))

(objc:define-startup view-slot-offset
  (setf *view-slot-offset* (objc:ivar-offset *view-class* "lispSlot")))

(defconstant +tracking-options+
  (logior 1       ; NSTrackingMouseEnteredAndExited
          2       ; NSTrackingMouseMoved
          4       ; NSTrackingCursorUpdate, so that the view sets the cursor when the pointer comes in
          #x80    ; NSTrackingActiveAlways
          #x200)  ; NSTrackingInVisibleRect, so the area follows the view's size
  "Options for the tracking area that delivers mouse moves.")

(defun make-metal-view (&key device (width 480) (height 320) on-draw on-resize event-handler
                          text-input accessibility-tree accessibility-press
                          accessibility-secondary-press on-appearance)
  "A Metal view WIDTH by HEIGHT points that draws only when REQUEST-DRAW is called.
DEVICE is the Metal device to draw with (the system default if not given). ON-DRAW
is called with the view when it is to draw, ON-RESIZE with the view and its new
drawable size in pixels, and EVENT-HANDLER with each pointer, wheel and key event, and the
text and composition events of the input method. TEXT-INPUT is a function that says whether
the app takes text and where its caret is: it returns true or false and then the x, y, width and
height of the caret in the view. ACCESSIBILITY-TREE returns the semantic tree of the window (a node,
or NIL if there is none) and ACCESSIBILITY-PRESS is called with a point in the view to press it: with
them a screen reader can read the view and press what is in it. ACCESSIBILITY-SECONDARY-PRESS, if
given, presses there with the secondary button, which opens a context menu. ON-APPEARANCE is called with the
view when the system goes dark or light (VIEW-APPEARANCE says which). Call on the main thread."
  (let* ((device (or device
                     (sb-alien:alien-funcall
                      (sb-alien:extern-alien "MTLCreateSystemDefaultDevice"
                                             (function sb-alien:unsigned-long)))))
         (object (objc:msg-send :id (objc:msg-send :id *view-class* "alloc")
                                "initWithFrame:device:"
                                (:rect 0 0 width height) (:id device)))
         (view (%make-metal-view :object object :device device)))
    (when on-draw (setf (metal-view-on-draw view) on-draw))
    (when on-resize (setf (metal-view-on-resize view) on-resize))
    (when event-handler (setf (metal-view-event-handler view) event-handler))
    (when text-input (setf (metal-view-text-input view) text-input))
    (when on-appearance (setf (metal-view-on-appearance view) on-appearance))
    (when accessibility-tree
      (setf (metal-view-bridge view)
            (a11y:make-bridge :view object :tree accessibility-tree
                              :press (or accessibility-press (lambda (x y) (declare (ignore x y)) nil))
                              :secondary-press accessibility-secondary-press
                              :convert (lambda (x y width height)
                                         (view-screen-rect object x y width height)))))
    (setf (metal-view-index view) (objc:register-object view)
          (objc:instance-slot object *view-slot-offset*) (metal-view-index view))
    (objc:msg-send :void object "setDelegate:" (:id object))
    ;; Paused, with setNeedsDisplay enabled, a view draws only when asked.
    (objc:msg-send :void object "setPaused:" (:bool t))
    (objc:msg-send :void object "setEnableSetNeedsDisplay:" (:bool t))
    ;; The drawable can be copied from, which a backdrop blur does.
    (objc:msg-send :void object "setFramebufferOnly:" (:bool nil))
    (let ((area (objc:msg-send :id (objc:msg-send :id (objc:objc-class "NSTrackingArea") "alloc")
                               "initWithRect:options:owner:userInfo:"
                               (:rect 0 0 0 0) (:ulong +tracking-options+) (:id object) (:id 0))))
      (objc:msg-send :void object "addTrackingArea:" (:id area)))
    view))

(defun request-draw (view)
  "Ask VIEW to draw one frame. Safe from any thread."
  (main-queue:run-on-main (lambda ()
                            (objc:msg-send :void (metal-view-object view) "setNeedsDisplay:" (:bool t)))))
