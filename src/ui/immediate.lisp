(defpackage #:almighty-bolt/ui/immediate
  (:use #:cl)
  (:local-nicknames (#:compat #:almighty-bolt/compat)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:hash #:almighty-bolt/ui/hash)
                    (#:box #:almighty-bolt/ui/box)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:text-widgets #:almighty-bolt/ui/text-widgets)
                    (#:overlays #:almighty-bolt/ui/overlays)
                    (#:menu-bar #:almighty-bolt/ui/menu-bar)
                    (#:inspection #:almighty-bolt/ui/inspection)
                    (#:layout #:almighty-bolt/ui/layout)
                    (#:style #:almighty-bolt/ui/style)
                    (#:paint #:almighty-bolt/ui/paint))
  (:export #:immediate-app
           #:make-immediate-app
           #:immediate-app-ui
           #:immediate-app-failure
           #:immediate-app-tree
           #:immediate-app-tree-frame
           #:now
           #:current-context
           #:push-nine-slice
           #:this-window
           #:ask-for-frame
           #:safe-area-insets
           #:keyboard-inset
           #:font-scale
           #:reduced-motion-p
           #:high-contrast-p
           #:haptic
           #:back-gesture
           #:back-pressed))

(in-package #:almighty-bolt/ui/immediate)

;;; The immediate app. Every build of every frame calls the application's function, which
;;; describes the whole interface again with the widgets, taking from the frame's input what
;;; is for them. Then the boxes it made are given hashes, and if the hash of what decides the
;;; layout is what it was in the last frame presented, the places of the boxes are taken from
;;; that frame; if the hash of what decides the look is too, the commands are copied from it;
;;; and otherwise each box draws itself unless it is the same as it was (paint.lisp). A build
;;; that took anything from the input is followed by another, because it may have changed
;;; what the application holds, and only the last build is laid out and drawn.

(defclass immediate-app (core:app-instance)
  ((ui :initform (ui:make-ui) :accessor immediate-app-ui)
   (app :initarg :app :reader app)
   ;; What the context's font scale and keyboard inset were in the last frame.
   (font-scale :initform 1f0 :accessor immediate-app-font-scale)
   (keyboard-inset :initform 0f0 :accessor immediate-app-keyboard-inset)
   ;; True if events were left in the queue by the last frame.
   (more-input :initform nil :accessor more-input)
   ;; What the last frame's error said, while frames fail, so that it is reported once.
   (failure :initform nil :accessor immediate-app-failure)
   ;; The semantic tree last asked for in a frame that did not fail, and what that frame was (its
   ;; hashes and size), for while frames fail: the tree of the frame that is shown.
   (tree :initform nil :accessor immediate-app-tree)
   (tree-frame :initform nil :accessor immediate-app-tree-frame)
   ;; Bumped whenever a presented frame's semantic tree, focus, or hot box may have changed.
   (accessibility-stamp :initform 0 :type fixnum :accessor immediate-app-accessibility-stamp)
   (last-focus :initform 0 :type fixnum :accessor immediate-app-last-focus)
   (last-hot :initform 0 :type fixnum :accessor immediate-app-last-hot))
  (:documentation "An app whose interface is a function that is called every frame."))

(defun make-immediate-app (app)
  "An app that shows what APP, a function of no arguments that calls the widgets, describes."
  (make-instance 'immediate-app :app app))

(defun now ()
  "The time in nanoseconds, for an interface that changes as time passes."
  (core:context-now-ns (ui:ui-context ui:*ui*)))

(defun current-context ()
  "The context of the frame being built, which measures text: for the code that handles what a
canvas returned, to turn a point into a place in text."
  (ui:ui-context ui:*ui*))

(defun push-nine-slice (canvas nine-slice x y width height &key tint (opacity 1))
  "Draw NINE-SLICE into CANVAS at X, Y, WIDTH by HEIGHT using the active frame's context."
  (core:context-push-nine-slice (current-context) canvas nine-slice x y width height
                                :tint tint :opacity opacity))

(defun this-window ()
  "The window whose frame is being built, as OPEN-WINDOW returns it: for CLOSE-WINDOW, or for
OPEN-WINDOW's :BESIDE, from the app's own function. NIL outside a frame, and in a frame with no
window (a test's)."
  (and ui:*ui* (core:context-window (ui:ui-context ui:*ui*))))

(defun safe-area-insets ()
  "How far in from the top, right, bottom and left of the window the system's parts reach, in points,
as four values: a phone's status bar, rounded corners and home indicator. 0 on a desktop. SAFE-AREA
keeps an interface clear of them."
  (let ((safe (core:context-safe-area (ui:ui-context ui:*ui*))))
    (values (aref safe 0) (aref safe 1) (aref safe 2) (aref safe 3))))

(defun keyboard-inset ()
  "How much of the bottom of the window the software keyboard covers, in points."
  (core:context-keyboard-inset (ui:ui-context ui:*ui*)))

(defun font-scale ()
  "How large the person has set text to be, as times the usual size (Dynamic Type on an iPhone, the
font size on Android). The themes' fonts are that much larger already; a canvas that asks for fonts
of its own multiplies their sizes by it."
  (core:context-font-scale (ui:ui-context ui:*ui*)))

(defun reduced-motion-p ()
  "True if the person has asked the system for less motion. SPRING and TWEEN go to where they are
going at once then."
  (core:context-reduced-motion-p (ui:ui-context ui:*ui*)))

(defun high-contrast-p ()
  "True if the person has asked the system for more contrast."
  (core:context-high-contrast-p (ui:ui-context ui:*ui*)))

(defun haptic (kind)
  "Play the haptic KIND, on a device that has them: :selection, :light, :medium, :heavy, :success,
:warning or :error."
  (core:context-haptic (ui:ui-context ui:*ui*) kind))

(defun back-gesture ()
  "What the system's back gesture did in this frame, as three values: its phase (:began, :changed,
:committed or :cancelled), how far it has come (0 to 1) and the edge it came from (:left or :right);
NIL if nothing. For an interface that moves with the finger. Asking takes the gesture, as for
BACK-PRESSED."
  (setf (core:context-takes-back-p (ui:ui-context ui:*ui*)) t)
  (let ((event (ui:ui-back ui:*ui*)))
    (when event
      (values (core:back-gesture-event-phase event)
              (float (core:back-gesture-event-progress event) 1f0)
              (core:back-gesture-event-edge event)))))

(defun back-pressed ()
  "True once, in the frame the system's back gesture or button goes through: go back a screen. While
something floats (a menu, a dialog) that takes it instead, as it takes Escape.

Asking says that the app takes back, so ask only where there is somewhere to go back to, as in
(when (and (cdr screens) (back-pressed)) (pop screens)): where a frame does not ask, Android leaves
the app as it does any other."
  (setf (core:context-takes-back-p (ui:ui-context ui:*ui*)) t)
  (ui:take-back ui:*ui*))

(defun ask-for-frame ()
  "Ask for another frame, which an interface that is animating does from its function."
  (core:request-frame (ui:ui-context ui:*ui*)))

;;; --- hashes ---

(defmacro hash-numbers (hash &rest numbers)
  "HASH with each of NUMBERS folded into it, in order. A macro, so that it makes no list."
  (let ((h (gensym "HASH")))
    `(let ((,h ,hash))
       ,@(loop :for number :in numbers
               :collect `(setf ,h (hash:mix ,h (hash:hash-of ,number))))
       ,h)))

(declaim (inline kind-tag align-tag))
(defun kind-tag (kind)
  (case kind
    (:label 1) (:paragraph 2) (:button 3) (:text-field 4) (:combo-box 5)
    (:text-area 6) (:slider 7) (:progress 8) (:image 9) (:choice 10)
    (:checkbox 11) (:switch 12) (:spinner 13) (:list-box 14) (:dropdown 15)
    (:menu-button 16) (:menu-item 17) (:menu-bar 50) (:menu-bar-item 51) (:tooltip 18) (:toast 19) (:splitter 20)
    (:canvas 21) (:scrim 22) (:catcher 23) (:spacer 24) (:toasts 25)
    (:popover 26) (:dialog 27) (:menu 28) (:pane 29) (:stage 30)
    (:scroll 31) (:lazy-list 32) (:outline 33) (:panel 34) (:tree 35)
    (:tree-row 36) (:pressable 37) (:column 38) (:row 39) (:padding 40)
    (:center 41) (:stack 42) (:context-area 43) (:grid 44) (:surface 45)
    (:drag-source 46) (:split 47) (:sized 48) (:divider 49)
    (t (hash:hash-of kind))))

(defun align-tag (align)
  (case align
    (:start 1) (:center 2) (:end 3) (:stretch 4)
    (:space-between 5) (:space-around 6) (:space-evenly 7)
    (:segmented 8) (:tabs 9) (:vertical 10)
    (t (hash:hash-of align))))

(defun marks-hash (hash marks)
  "HASH with the marks of a code view folded in: the lines and their colours."
  (dolist (mark marks hash)
    (setf hash (hash-numbers hash (first mark) (second mark) (third mark)))))

(defun hash-options (options)
  (let ((hash hash:+seed+))
    (dolist (option options hash)
      (setf hash (hash:mix hash (hash:hash-of option))))))

(defun visible-items-hash (items top rows)
  (let ((hash hash:+seed+))
    (loop :for item :in (nthcdr top items)
          :repeat rows
          :do (setf hash (hash:mix hash (hash:hash-of item))))
    hash))

(defun own-hashes (box)
  "The hash of what decides BOX's size and of what decides how it looks, as two values, not
counting its children."
  (declare (type box:box box) (optimize (speed 3) (safety 0)))
  (let* ((kind (box:box-kind box))
         (theme-id (the fixnum (theme:theme-id (box:box-theme box))))
         (h (hash:mix (hash:mix hash:+seed+ theme-id) (the fixnum (style:style-revision)))))
    (declare (type compat:hash h))
    (setf h (hash:mix h (kind-tag kind)))
    ;; Fast path for pure compositional layout wrappers (zero text/font/border/shadow hashing).
    (when (or (eq kind :padding) (eq kind :sized) (eq kind :center) (eq kind :stack) (eq kind :spacer))
      (let ((layout (hash-numbers h
                                  (box:box-flex box)
                                  (box:box-id box)
                                  (box:box-pad-left box) (box:box-pad-top box)
                                  (box:box-pad-right box) (box:box-pad-bottom box)
                                  (box:box-min-w box) (box:box-max-w box)
                                  (box:box-min-h box) (box:box-max-h box)
                                  (box:box-pref-w box) (box:box-pref-h box))))
        (return-from own-hashes (values layout layout))))
    (when (eq kind :divider)
      (let* ((layout (hash-numbers h (box:box-flex box) (box:box-id box)
                                   (box:box-n1 box) (box:box-n3 box)))
             (color (box:box-color box))
             (dash (box:box-border-dash box))
             (paint (hash:mix (hash:mix layout (if color (1+ (the fixnum color)) 0))
                              (if dash (hash:mix (hash:hash-of (car dash)) (hash:hash-of (cdr dash))) 0))))
        (return-from own-hashes (values layout paint))))
    (when (or (eq kind :column) (eq kind :row))
      (let ((layout (hash-numbers h
                                  (box:box-flex box) (box:box-gap box)
                                  (align-tag (box:box-main-align box))
                                  (align-tag (box:box-cross-align box))
                                  (box:box-fill box) (box:box-id box)
                                  (box:box-min-w box) (box:box-max-w box)
                                  (box:box-min-h box) (box:box-max-h box)
                                  (box:box-n3 box))))
        (return-from own-hashes (values layout layout))))
    (let* ((text (box:box-text box))
           (text-h (if (zerop (length text)) 0 (sxhash text)))
           (font (box:box-font box))
           (font-h (if (theme:face-p font) (the fixnum (theme:face-id font)) (hash:hash-of font)))
           (layout (hash-numbers h
                                 text-h
                                 (box:box-flex box) (box:box-gap box)
                                 (align-tag (box:box-main-align box))
                                 (align-tag (box:box-cross-align box))
                                 (box:box-fill box) (box:box-id box)
                                 (box:box-interactive box) (box:box-focusable box)
                                 (box:box-moves box) (box:box-tooltip box)
                                 (box:box-pad-left box) (box:box-pad-top box)
                                 (box:box-pad-right box) (box:box-pad-bottom box)
                                 (box:box-pref-w box) (box:box-pref-h box)
                                 (box:box-min-w box) (box:box-max-w box)
                                 (box:box-min-h box) (box:box-max-h box)
                                 font-h))
           (layout (case kind
                     (:button (let ((icon (box:box-data box)))
                                (if icon (hash:mix layout (core:image-id icon)) layout)))
                     (:choice (hash:mix layout (hash-options (car (box:box-data box)))))
                     (:tab-bar (hash-numbers (hash:mix layout (hash-options (car (box:box-data box))))
                                             (box:box-n2 box)))
                     (:page (hash-numbers layout (box:box-n1 box)))
                     (:bar layout)
                     (:list-box (hash:mix layout (box:box-n3 box)))
                     (:text-area (hash:mix (hash:mix layout (box:box-n3 box)) (hash:hash-of (box:box-n2 box))))
                     (:label (hash:mix layout (hash:hash-of (box:box-n1 box))))
                     (:menu-item (let ((hint (box:box-data box)))
                                   (if hint (hash:mix layout (sxhash hint)) layout)))
                     (:image (hash:mix layout (core:image-id (box:box-data box))))
                     (:scroll (hash-numbers layout (box:box-n1 box)
                                            (widgets:scroll-state-over (box:box-data box))))
                     (:split (hash:mix layout (box:box-n3 box)))
                     (:lazy-list (hash-numbers layout
                                               (ldb (byte 32 0) (round (* 16d0 (widgets:scroll-state-offset (box:box-data box)))))
                                               (box:box-n1 box) (box:box-n2 box) (box:box-n3 box)
                                               (widgets:scroll-state-over (box:box-data box))))
                     (:grid (hash-numbers layout (box:box-n3 box) (box:box-n1 box)
                                          (car (box:box-data box)) (cdr (box:box-data box))))
                     ((:menu :catcher :tooltip :popover :dialog :toasts :outline :sheet :text-handle :menu-bar)
                      (let* ((spec (box:box-data box))
                             (anchor (ui:float-spec-anchor spec)))
                        (hash-numbers layout (ui:float-spec-placement spec)
                                      (ui:float-spec-x spec) (ui:float-spec-y spec)
                                      (ui:float-spec-min-width spec)
                                      (if anchor (box:box-key anchor) 0))))
                     (t layout)))
           (color (box:box-color box))
           (bcolor (box:box-border-color box))
           (dash (box:box-border-dash box))
           (paint (hash-numbers layout
                                (if color (1+ (the fixnum color)) 0)
                                (box:box-look box)
                                (if bcolor (1+ (the fixnum bcolor)) 0)
                                (box:box-border-width box)
                                (widgets:shadows-hash (box:box-shadows box))
                                (if dash (hash:mix (hash:hash-of (car dash)) (hash:hash-of (cdr dash))) 0)
                                (box:box-n1 box) (box:box-n2 box) (box:box-n3 box)
                                (box:box-enabled box))))
      (setf paint
            (case kind
              ((:scroll :lazy-list)
               (let ((state (box:box-data box)))
                 (hash-numbers paint (widgets:scroll-state-stretch state)
                               ;; What says it is refreshing turns eight times in 800 ms.
                               (if (widgets:scroll-state-refreshing state)
                                   (1+ (mod (floor (core:now-ns) 100000000) widgets:+spinner-steps+))
                                   0))))
              (:tab-bar
               (let ((badges (widgets:choice-state-badges (cdr (box:box-data box)))))
                 (dolist (badge badges paint)
                   (setf paint (hash:mix paint (hash:hash-of badge))))))
              ((:text-field :combo-box)
               (let ((state (box:box-data box)))
                 (hash-numbers paint
                               (core:text-state-caret (text-widgets:field-state-state state))
                               (core:text-state-anchor (text-widgets:field-state-state state))
                               (text-widgets:field-state-view-start state)
                               (text-widgets:editable-marked-selection state)
                               (text-widgets:editable-marked-selection-length state)
                               (sxhash (text-widgets:field-state-placeholder state))
                               (text-widgets:editable-caret-shown state)
                               (if (eq (text-widgets:field-state-align state) :center) 1 0))))
              (:text-area
               (let* ((area (box:box-data box))
                      (state (text-widgets:area-state-state area)))
                 (hash-numbers (marks-hash paint (text-widgets:area-state-marks area))
                               (core:text-state-caret state) (core:text-state-anchor state)
                               (if (core:text-state-upstream state) 1 0)
                               (text-widgets:editable-marked-selection area)
                               (text-widgets:editable-marked-selection-length area)
                               (sxhash (text-widgets:area-state-placeholder area))
                               (text-widgets:editable-caret-shown area)
                               (text-widgets:area-state-read-only area))))
              ((:label :paragraph)
               (let ((selection (box:box-data box)))
                 (if (widgets:selection-state-p selection)
                     (let ((state (widgets:selection-state-state selection)))
                       (hash-numbers paint (core:text-state-caret state) (core:text-state-anchor state)))
                     paint)))
              (:list-box
               (destructuring-bind (items . state) (box:box-data box)
                 (hash-numbers paint (length items) (widgets:list-state-top state)
                               (visible-items-hash items (widgets:list-state-top state)
                                                   (box:box-n3 box)))))
              (t paint)))
      (values layout paint))))

(defun compute-hashes (ui)
  "Give every box of the frame a hash of what decides its size and of what decides its look,
each folded with those of its children, which come later in the order the boxes are in."
  (declare (type ui:ui ui) (optimize (speed 3) (safety 0)))
  (let ((boxes (ui:ui-boxes ui))
        (count (ui:ui-count ui)))
    (declare (type simple-vector boxes) (type fixnum count))
    (loop :for i :of-type fixnum :from (1- count) :downto 0
          :do (let ((box (svref boxes i)))
                (declare (type box:box box))
                (multiple-value-bind (layout paint) (own-hashes box)
                  (declare (type compat:hash layout paint))
                  (let* ((children (box:box-children box))
                         (child-count (length children)))
                    (declare (type fixnum child-count))
                    (dotimes (c child-count)
                      (let ((child (aref children c)))
                        (declare (type box:box child))
                        (setf layout (hash:mix layout (box:box-layout-hash child))
                              paint (hash:mix paint (box:box-paint-hash child))))))
                  (setf (box:box-layout-hash box) layout
                        (box:box-paint-hash box) paint))))
    (let ((root (ui:ui-root ui)))
      (when root
        (let ((layout (box:box-layout-hash root))
              (paint (box:box-paint-hash root)))
          (declare (type compat:hash layout paint))
          ;; What floats above the screen is part of the frame too.
          (loop :for float :across (ui:ui-floats ui)
                :do (setf layout (hash:mix layout (box:box-layout-hash float))
                          paint (hash:mix paint (box:box-paint-hash float))))
          (setf (ui:ui-frame-layout-hash ui) layout
                (ui:ui-frame-paint-hash ui) paint))))))

;;; --- remembering where things are ---

(defun next-rect (ui)
  "A record for a place, from the pool."
  (let ((pool (ui:ui-rect-pool ui))
        (index (ui:ui-rect-count ui)))
    (when (>= index (length pool))
      (vector-push-extend (ui:make-rect) pool))
    (incf (ui:ui-rect-count ui))
    (aref pool index)))

(defun remember-geometry (ui)
  "Note where each box that has an id or takes the pointer is in the window, and which of
them take it, in the order they are drawn, for the next frame; and save every box's place. A box
inside a scroll container shows only where the container's window is: the pointer finds it only
there, and a box wholly out of the window has no place by its id (LOOKUP-TARGET); its place by its
key (RECT-OF, which a widget measures from) is the whole of it, wherever it is."
  (clrhash (ui:ui-rects ui))
  (clrhash (ui:ui-id-rects ui))
  (setf (ui:ui-hit-count ui) 0
        (ui:ui-rect-count ui) 0)
  (let ((boxes (ui:ui-boxes ui))
        (count (ui:ui-count ui)))
    (setf (ui:ui-modal-layer ui) 0)
    ;; INERT is true inside a design surface: what is there is drawn, and has a place, but the
    ;; pointer finds only the surface.
    (labels ((walk (box x y left top right bottom layer &optional inert)
               (declare (type single-float x y left top right bottom)
                        (type fixnum layer))
               (let* ((x (+ x (box:box-x box)))
                      (y (+ y (box:box-y box)))
                      ;; The part of the box that shows.
                      (shown-left (max x left))
                      (shown-top (max y top))
                      (shown-w (max 0f0 (- (min (+ x (box:box-w box)) right) shown-left)))
                      (shown-h (max 0f0 (- (min (+ y (box:box-h box)) bottom) shown-top))))
                 (when (or (box:box-id box) (box:box-interactive box) (box:box-tooltip box))
                   (let ((rect (next-rect ui)))
                     (setf (ui:rect-x rect) x (ui:rect-y rect) y
                           (ui:rect-w rect) (box:box-w box) (ui:rect-h rect) (box:box-h box))
                     (setf (gethash (box:box-key box) (ui:ui-rects ui)) rect)
                     ;; Out of the window is a box with an area of which none shows; one with no
                     ;; area (an empty label) is where it is.
                     (when (and (box:box-id box)
                                (or (zerop (box:box-w box)) (zerop (box:box-h box))
                                    (and (plusp shown-w) (plusp shown-h))))
                       (setf (gethash (box:box-id box) (ui:ui-id-rects ui)) rect))))
                 ;; A box with a tooltip takes the pointer too, so that the pointer can rest on it.
                 (when (and (not inert) (or (box:box-interactive box) (box:box-tooltip box)))
                   (let ((index (ui:ui-hit-count ui))
                         (hits (ui:ui-hits ui)))
                     (when (>= index (length hits))
                       (vector-push-extend (ui:make-hit) hits))
                     (let ((hit (aref hits index)))
                       (setf (ui:hit-key hit) (box:box-key box) (ui:hit-id hit) (box:box-id box)
                             (ui:hit-x hit) shown-left (ui:hit-y hit) shown-top (ui:hit-w hit) shown-w
                             (ui:hit-h hit) shown-h (ui:hit-focusable hit) (box:box-focusable box)
                             (ui:hit-moves hit) (box:box-moves box)
                             (ui:hit-layer hit) layer
                             (ui:hit-keeps-drag hit) (member (box:box-kind box) '(:canvas :splitter))
                             (ui:hit-reaches hit)
                             (and (box:box-interactive box)
                                  (not (member (box:box-kind box)
                                               '(:scroll :lazy-list :canvas :scrim :catcher))))))
                     (incf (ui:ui-hit-count ui))))
                 (let ((inert (or inert (eq (box:box-kind box) :surface))))
                   (if (box:box-clips-p box)
                       (loop :for child :across (box:box-children box)
                             :do (walk child x y shown-left shown-top (+ shown-left shown-w)
                                       (+ shown-top shown-h) layer inert))
                       (loop :for child :across (box:box-children box)
                             :do (walk child x y left top right bottom layer inert)))))))
      (when (ui:ui-root ui)
        (walk (ui:ui-root ui) 0f0 0f0 -1f30 -1f30 1f30 1f30 0))
      ;; The floats after the screen, so that the pointer finds them first; each is at its place in
      ;; the window (its X and Y), with nothing over it.
      (loop :for float :across (ui:ui-floats ui)
            :do (walk float 0f0 0f0 -1f30 -1f30 1f30 1f30 (box:box-key float) (box:box-inert float))
                ;; A dialog opened in a design surface does not keep the keyboard.
                (when (and (ui:float-spec-modal (box:box-data float)) (not (box:box-inert float)))
                  (setf (ui:ui-modal-layer ui) (box:box-key float)))))
    (let ((saved (ui:ui-saved-geometry ui)))
      (unless (= (length saved) (* 4 count))
        (setf saved (make-array (* 4 count) :element-type 'single-float)
              (ui:ui-saved-geometry ui) saved))
      (dotimes (i count)
        (let ((box (aref boxes i)))
          (setf (aref saved (* 4 i)) (box:box-x box)
                (aref saved (+ (* 4 i) 1)) (box:box-y box)
                (aref saved (+ (* 4 i) 2)) (box:box-w box)
                (aref saved (+ (* 4 i) 3)) (box:box-h box)))))))

(defun restore-geometry (ui)
  "Put back the places the last presented frame had, for a frame that is laid out the same."
  (let ((saved (ui:ui-saved-geometry ui))
        (boxes (ui:ui-boxes ui)))
    (dotimes (i (ui:ui-count ui))
      (let ((box (aref boxes i)))
        (setf (box:box-x box) (aref saved (* 4 i))
              (box:box-y box) (aref saved (+ (* 4 i) 1))
              (box:box-w box) (aref saved (+ (* 4 i) 2))
              (box:box-h box) (aref saved (+ (* 4 i) 3)))))))

;;; --- the keyboard focus by Tab ---

(defun move-focus (ui)
  "Move the keyboard to the next (or, with Shift, the previous) box that can have it in the last
frame presented, round. While a modal float (a dialog) shows, only what is in it can have the
keyboard: it goes there when the dialog comes, and Tab goes round inside it."
  (let ((direction (ui:ui-tab-pending ui))
        (modal (ui:ui-modal-layer ui))
        (keys '()))
    ;; Only when there is something to do: a frame with no Tab and no dialog allocates nothing here.
    (when (or direction (/= modal 0))
      (loop :for i :below (ui:ui-hit-count ui)
            :do (let ((hit (aref (ui:ui-hits ui) i)))
                  (when (and (ui:hit-focusable hit) (or (zerop modal) (= (ui:hit-layer hit) modal)))
                    (push (ui:hit-key hit) keys))))
      (setf keys (nreverse keys)))
    ;; Text that can be selected has the keyboard from a press only (it is not in the order); in the
    ;; dialog, it keeps it.
    (when (and (/= modal 0) keys (not (member (ui:ui-focus ui) keys))
               (not (and (ui:ui-click-focused ui)
                         (loop :for i :below (ui:ui-hit-count ui)
                               :thereis (let ((hit (aref (ui:ui-hits ui) i)))
                                          (and (= (ui:hit-key hit) (ui:ui-focus ui))
                                               (= (ui:hit-layer hit) modal)))))))
      (setf (ui:ui-focus ui) (first keys)
            (ui:ui-click-focused ui) nil))
    (when direction
      (setf (ui:ui-tab-pending ui) nil
            (ui:ui-click-focused ui) nil)
      (when keys
        (let ((position (position (ui:ui-focus ui) keys)))
          (setf (ui:ui-focus ui)
                (if (eq direction :forward)
                    (if position (nth (mod (1+ position) (length keys)) keys) (first keys))
                    (if position (nth (mod (1- position) (length keys)) keys) (car (last keys)))))
          (setf (ui:ui-tabbed-to ui) (ui:ui-focus ui)))))))

;;; --- what floats above the screen ---

(defun window-position (box)
  "Where BOX is in the window, as laid out this frame: its place in its parent, and its parent's, up
to a root (the screen, or a float, whose place is in the window)."
  (let ((x 0f0) (y 0f0))
    (loop :for b = box :then (box:box-parent b)
          :while b
          :do (incf x (box:box-x b))
              (incf y (box:box-y b)))
    (values x y)))

(defun lay-out-floats (ui context width height)
  "Lay out each float of the frame against the window, in the order they were opened, and put it
where its spec says: against its anchor where that is in this frame (so a submenu can be put by a
menu), turned to the other side or moved in where it would go out of the window."
  (loop :for float :across (ui:ui-floats ui)
        :do (let ((spec (box:box-data float)))
              ;; Over its anchor, it is the anchor's size (an outline round it).
              (when (eq (ui:float-spec-placement spec) :over)
                (let ((anchor (ui:float-spec-anchor spec)))
                  (setf (box:box-pref-w float) (box:box-w anchor)
                        (box:box-pref-h float) (box:box-h anchor))))
              (multiple-value-bind (w h)
                  (case (ui:float-spec-placement spec)
                    (:fill (layout:layout-box float context width width height height))
                    ;; A sheet is as tall as it says (SPEC-X), and no wider than a phone's screen on
                    ;; its side.
                    (:sheet (let ((w (min width 640f0))
                                  (h (ui:float-spec-x spec)))
                              (setf (box:box-pad-bottom float)
                                    (aref (core:context-safe-area context) 2))
                              (layout:layout-box float context w w h h)))
                    (:sheet-menu (layout:layout-box float context width width 0f0 height))
                    (t (layout:layout-box float context (min width (ui:float-spec-min-width spec)) width
                                          0f0 height)))
                (multiple-value-bind (x y)
                    (ecase (ui:float-spec-placement spec)
                      (:fill (values 0f0 0f0))
                      (:sheet (values (/ (- width w) 2)
                                      (- height (core:context-keyboard-inset context) (ui:float-spec-y spec))))
                      (:sheet-menu (values 0f0 (- height h (aref (core:context-safe-area context) 2))))
                      ;; In the middle, a little above the bottom.
                      (:bottom (values (/ (- width w) 2) (- height h 24f0)))
                      (:center (values (/ (- width w) 2) (/ (- height h) 2)))
                      (:at (values (ui:float-spec-x spec) (ui:float-spec-y spec)))
                      (:over (window-position (ui:float-spec-anchor spec)))
                      ;; Over its anchor's top left, or under it if there is no room above.
                      (:above
                       (let ((anchor (ui:float-spec-anchor spec)))
                         (multiple-value-bind (ax ay) (window-position anchor)
                           (values (- ax 2f0) (if (>= (- ay h 4f0) 0f0)
                                                  (- ay h 4f0)
                                                  (+ ay (box:box-h anchor) 4f0))))))
                      ((:below :right :left)
                       (let ((anchor (ui:float-spec-anchor spec)))
                         (multiple-value-bind (ax ay) (window-position anchor)
                           (case (ui:float-spec-placement spec)
                             (:below
                              (let ((below (+ ay (box:box-h anchor) 2f0)))
                                (values ax (if (and (> (+ below h) height) (>= (- ay h 2f0) 0f0))
                                               (- ay h 2f0)
                                               below))))
                             (:left
                              (let ((left (- ax w)))
                                (values (if (and (< left 0f0) (<= (+ ax (box:box-w anchor) w) width))
                                            (+ ax (box:box-w anchor))
                                            left)
                                        ay)))
                             (t
                              (let ((right (+ ax (box:box-w anchor))))
                                (values (if (and (> (+ right w) width) (>= (- ax w) 0f0))
                                            (- ax w)
                                            right)
                                        ay))))))))
                  ;; Inside the window, as far as it fits.
                  ;; (A sheet part of the way up reaches below the window.)
                  (setf (box:box-x float) (max 0f0 (min x (- width w)))
                        (box:box-y float) (if (eq (ui:float-spec-placement spec) :sheet)
                                              y
                                              (max 0f0 (min y (- height h))))))))))

;;; --- a frame ---

(defun lay-out-and-paint (instance context list)
  (let* ((ui (immediate-app-ui instance))
         (root (ui:ui-root ui))
         (width (core:context-width context))
         (height (core:context-height context))
         (scale (core:context-scale context)))
    (cond
      ((null root)
       (incf (immediate-app-accessibility-stamp instance))
       (let ((bg-theme (window-theme context)))
         (style:paint-background (style:find-style (theme:theme-style bg-theme))
                                 list width height bg-theme)))
      (t
       (when (ui:ui-touch-p ui)
         (setf (ui:ui-touch-target ui)
               (max (layout:style-metric root :min-touch-target)
                    (if (eq (core:context-scroll-physics context) :android) 48f0 0f0))))
       (let ((same-layout (and (= (ui:ui-last-width ui) width)
                               (= (ui:ui-last-height ui) height)
                               (= (ui:ui-last-scale ui) scale)
                               (= (ui:ui-last-layout-hash ui) (ui:ui-frame-layout-hash ui))
                               (= (length (ui:ui-saved-geometry ui)) (* 4 (ui:ui-count ui))))))
         (core:with-phase (context core:+phase-layout+)
           (if same-layout
               (restore-geometry ui)
               ;; The screen is under the menu bar drawn in the window, where there is one.
               (let ((top (if (find :menu-bar (ui:ui-floats ui) :key #'box:box-kind)
                              (let ((theme:*theme* (box:box-theme root)))
                                (float (menu-bar:bar-height) 1f0))
                              0f0)))
                      (layout:layout-box root context 0f0 width 0f0 (max 0f0 (- height top)))
                      (setf (box:box-x root) 0f0 (box:box-y root) top)
                      (lay-out-floats ui context width height)
                      (remember-geometry ui))))
         (let ((same-paint (and same-layout (= (ui:ui-last-paint-hash ui) (ui:ui-frame-paint-hash ui))))
               (focus (ui:ui-focus ui))
               (hot (ui:ui-hot ui)))
           (core:with-phase (context core:+phase-paint+)
             (cond
               (same-paint
                (core:replace-display-list list (ui:ui-last-list ui)))
               (t
                (let ((bg-theme (box:box-theme root)))
                  (style:paint-background (style:find-style (theme:theme-style bg-theme))
                                          list width height bg-theme))
                (paint:paint-box ui root context list 0f0 0f0)
                (loop :for float :across (ui:ui-floats ui)
                      :do (paint:paint-box ui float context list 0f0 0f0))
                (when (< (core:display-list-capacity (ui:ui-last-list ui)) (core:display-list-capacity list))
                  (setf (ui:ui-last-list ui) (core:make-display-list :capacity (core:display-list-capacity list))))
                (core:replace-display-list (ui:ui-last-list ui) list))))
           (when (or (not same-paint)
                     (immediate-app-failure instance)
                     (/= focus (immediate-app-last-focus instance))
                     (/= hot (immediate-app-last-hot instance)))
             (incf (immediate-app-accessibility-stamp instance))
             (setf (immediate-app-last-focus instance) focus
                   (immediate-app-last-hot instance) hot)))
         (setf (ui:ui-last-layout-hash ui) (ui:ui-frame-layout-hash ui)
               (ui:ui-last-paint-hash ui) (ui:ui-frame-paint-hash ui)
               (ui:ui-last-width ui) width
               (ui:ui-last-height ui) height
               (ui:ui-last-scale ui) scale))))))

(defun window-theme (context)
  "The theme of an app that gives none: the one its context was given, or windows' for how the system shows
them (see THEME:SET-WINDOW-THEMES)."
  (if (core:context-theme context)
      (theme:find-theme (core:context-theme context))
      (theme:window-theme (core:context-appearance context))))

(defun plain-background (context)
  "The color of the window's background: its theme's, or, if it has none, which can be what went wrong, a
dark or a light gray."
  (handler-case (theme:theme-background (window-theme context))
    (error () (if (eq (core:context-appearance context) :dark)
                  (core:pack-color 32 32 32)
                  (core:pack-color 240 240 240)))))

(defun one-line (condition)
  "What CONDITION says, on one line."
  (let ((words (with-output-to-string (out)
                 (let ((space nil))
                   (loop :for character :across (princ-to-string condition)
                         :do (if (member character '(#\Space #\Tab #\Newline #\Return))
                                 (setf space t)
                                 (progn (when space (write-char #\Space out) (setf space nil))
                                        (write-char character out))))))))
    (string-trim " " words)))

(defun show-failure (instance context list condition)
  "Put in LIST the last frame that did not fail, with a band along the bottom of the window that
says CONDITION, and report CONDITION if it is not the one the frame before failed with. The places
of things stay those of that frame, so the pointer finds what is shown."
  (let* ((ui (immediate-app-ui instance))
         (said (one-line condition))
         (width (core:context-width context))
         (height (core:context-height context))
         (font (core:context-font context "Helvetica" 13))
         ;; The error first: in a narrow window it is all there is room for.
         (text (format nil "Frame failed: ~a (the last good frame is shown)" said)))
    (unless (equal said (immediate-app-failure instance))
      (format *error-output* "~&The app failed in a frame (the last good one is shown): ~a~%" said)
      (finish-output *error-output*))
    (setf (immediate-app-failure instance) said)
    (incf (immediate-app-accessibility-stamp instance))
    (ui:end-frame-input ui)
    ;; What has come and not been looked at (the release after a press) has a frame of its own.
    (when (more-input instance)
      (core:request-frame context))
    (core:replace-display-list list (ui:ui-last-list ui))
    ;; Before any frame has been drawn there is nothing to show but the window's background.
    (when (zerop (core:display-list-count list))
      (core:push-rect list 0 0 width height (plain-background context)))
    ;; As much of the words as fits, on a dark red band.
    (loop :while (and (> (length text) 1)
                      (> (core:context-measure context font text) (- width 24)))
          :do (setf text (subseq text 0 (- (length text) 2))))
    (core:push-rect list 0 (- height 36) width 36 (core:pack-color 140 24 32))
    (core:context-push-text context list font text 12 (- height 13) (core:pack-color 255 255 255))))

(defmethod core:frame :around ((instance immediate-app) context list)
  "While *SHOW-FRAME-ERRORS*, a frame that signals an error shows the last one that did not, with the
error over it (SHOW-FAILURE), and the window goes on: the next frame is made as any other."
  (if (not core:*show-frame-errors*)
      (call-next-method)
      (handler-case (call-next-method)
        (error (condition)
          (show-failure instance context list condition)
          nil))))

(defun note-environment (instance context)
  "See to what changed in what CONTEXT says of the screen since the last frame."
  (let ((scale (core:context-font-scale context))
        (keyboard (core:context-keyboard-inset context)))
    (unless (= scale (immediate-app-font-scale instance))
      ;; Every font is another: what was measured and painted with the old ones is made again.
      (setf (immediate-app-font-scale instance) scale
            (core:context-last-face context) nil
            (ui:ui-last-layout-hash (immediate-app-ui instance)) -1)
      (clrhash (core:context-face-cache context))
      (app-instance:forget-painting instance))
    (unless (= keyboard (immediate-app-keyboard-inset instance))
      ;; The frame after lays out knows how tall its windows are now, and moves them to keep what has
      ;; the keyboard in sight.
      (setf (immediate-app-keyboard-inset instance) keyboard)
      (core:request-frame context))))

(defun note-text-focus (ui context)
  "Say in CONTEXT if the input method has gone from one widget to another since the last frame: what
it was composing was for the first one, which keeps it (see COMMIT-COMPOSITION), so the input method
is to drop it rather than go on with it in the second."
  (let ((now (if (core:context-text-input-p context) (ui:ui-focus ui) 0))
        (before (ui:ui-text-focus ui)))
    (when (and (/= now 0) (/= before 0) (/= now before))
      (setf (core:context-text-input-moved context) t))
    (setf (ui:ui-text-focus ui) now)))

(defmethod core:frame ((instance immediate-app) context list)
  (let* ((ui (immediate-app-ui instance))
         (inspected nil)
         ;; The menus of the frame before, for the bar drawn in the window where the system has none.
         (menus (and (not (core:context-native-menus-p context)) (menu-bar:menus ui))))
    (when (<= (core:context-build-number context) 1)
      (note-environment instance context)
      (setf (more-input instance) (ui:begin-frame-input ui))
      (menu-bar:take-shortcuts ui menus)
      (move-focus ui)
      (setf inspected (inspection:inspection-take-input ui)))
    (core:with-phase (context core:+phase-update+)
      (ui:begin-build ui context)
      ;; What the inspector took before the build is input this frame took (BEGIN-BUILD forgets it).
      (when inspected
        (setf (ui:ui-consumed ui) t))
      (let ((ui:*ui* ui)
            (theme:*theme* (window-theme context)))
        (when menus
          (menu-bar:describe-menu-bar ui menus))
        (funcall (app instance))
        ;; The bar showed the menus of the frame before; if they have changed, describe it again.
        (unless (or (core:context-native-menus-p context)
                    (equal menus (menu-bar:menus ui)))
          (setf (ui:ui-consumed ui) t))
        ;; An app that describes only what floats (a dialog, and nothing under it) has an empty
        ;; screen under it, so that the floats are laid out, painted and in the tree.
        (unless (ui:ui-root ui)
          (ui:open-box ui :column)
          (ui:close-box ui))
        (overlays:describe-toasts ui)
        (let* ((consumed (ui:ui-consumed ui))
               (last-build (>= (core:context-build-number context) core:+max-builds+)))
          (unless (and consumed (not last-build))
            (overlays:describe-tooltip ui)
            (inspection:describe-outlines ui)
            (setf (core:context-cursor context) (ui:ui-cursor ui))))))
    (let ((consumed (ui:ui-consumed ui))
          (last-build (>= (core:context-build-number context) core:+max-builds+)))
      (cond
        ((and consumed (not last-build))
         ;; Something took input, so what the application holds may have changed: describe
         ;; it again before hashing, laying out or drawing.
         t)
        (t
         (core:with-phase (context core:+phase-update+)
           (compute-hashes ui))
         (let ((ui:*ui* ui))
           (lay-out-and-paint instance context list))
         ;; A frame laid out and painted: what failed before is mended. (A build that took input
         ;; and builds again has not got this far.)
         (setf (immediate-app-failure instance) nil)
         (setf (ui:ui-started ui) t)
         (note-text-focus ui context)
         (ui:end-frame-input ui)
         (when (more-input instance)
           (core:request-frame context))
         consumed)))))

;;; --- an app made again ---

(defmethod core:inherit-state ((new immediate-app) (old immediate-app))
  "The new app takes the old one's UI whole: the keyboard focus, the state of each widget by its key
(a field's caret and selection and where it is scrolled to, a list's scroll), and the input not yet
looked at. The widgets are given what they show by the app each frame, so none of it is the app's.
What was laid out and painted is forgotten, so that the first frame does both again, whatever the
hashes say: the code that changed may be the library's, which the hashes do not describe."
  (let ((ui (immediate-app-ui old)))
    (setf (ui:ui-last-layout-hash ui) -1)
    (incf (ui:ui-made-again ui))
    (app-instance:forget-painting old)
    (setf (immediate-app-accessibility-stamp new) (1+ (immediate-app-accessibility-stamp old))
          (immediate-app-ui new) ui)))

(defmethod core:accessibility-stamp ((instance immediate-app))
  (immediate-app-accessibility-stamp instance))

(defmethod app-instance:forget-painting ((instance immediate-app))
  "Every leaf is painted afresh in the next frame, and nothing is copied from the frame before."
  (let ((ui (immediate-app-ui instance)))
    (setf (ui:ui-last-paint-hash ui) -1)
    (clrhash (ui:ui-paint-cache ui))))

;;; --- asking where things are ---

(defmethod core:app-menus ((instance immediate-app))
  (ui:ui-menus (immediate-app-ui instance)))

(defmethod core:hit-target ((instance immediate-app) x y)
  (let ((ui (immediate-app-ui instance)))
    (loop :for i :from (1- (ui:ui-hit-count ui)) :downto 0
          :do (let ((hit (aref (ui:ui-hits ui) i)))
                (when (and (ui:hit-id hit)
                           (<= (ui:hit-x hit) x) (< x (+ (ui:hit-x hit) (ui:hit-w hit)))
                           (<= (ui:hit-y hit) y) (< y (+ (ui:hit-y hit) (ui:hit-h hit))))
                  (return (ui:hit-id hit)))))))

(defmethod core:lookup-target ((instance immediate-app) id)
  (let ((rect (gethash id (ui:ui-id-rects (immediate-app-ui instance)))))
    (when rect
      (values (ui:rect-x rect) (ui:rect-y rect) (ui:rect-w rect) (ui:rect-h rect)))))

(defmethod core:handle-event ((instance immediate-app) event)
  (ui:enqueue-event (immediate-app-ui instance) event))
