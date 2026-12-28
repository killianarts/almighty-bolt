(defpackage #:almighty-bolt/ui/style
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme))
  (:export #:widget-style
           #:style-name
           #:style-generic-function
           #:default-style
           #:define-style
           #:register-style
           #:unregister-style
           #:find-style
           #:style-names
           #:invalidate-styles
           #:style-revision
           #:*style-defined-hook*
           ;; Shared chrome helpers.
           #:paint-box-shadows
           #:paint-box-border
           #:style-metric
           #:style-text-shift
           #:style-scrollbar-inset
           #:style-scrollbar-track
           #:style-button-text
           #:style-pressable-text
           #:style-divider-color
           #:scrollbar-thumb
           #:+thumb-size+
           #:paint-scroll-edges
           ;; The chrome protocol generic functions.
           #:paint-background
           #:paint-focus
           #:paint-caret
           #:paint-button-chrome
           #:paint-field-chrome
           #:paint-gutter-chrome
           #:paint-slider
           #:paint-progress
           #:paint-checkbox-indicator
           #:paint-radio-indicator
           #:paint-switch-control
           #:paint-segments-chrome
           #:paint-tabs-chrome
           #:paint-dropdown-chrome
           #:paint-menu-chrome
           #:paint-menu-item-chrome
           #:paint-scrollbar
           #:paint-list-row-chrome
           #:paint-tooltip-chrome
           #:paint-toast-chrome
           #:paint-spinner
           #:paint-splitter
           #:paint-panel-chrome
           #:paint-pressable-chrome
           #:paint-popover-chrome
           #:paint-dialog-chrome
           #:paint-scrim
           #:paint-divider
           #:paint-tree-focus
           #:paint-tree-row))

(in-package #:almighty-bolt/ui/style)

;;; The Look-and-Feel Styling Protocol.
;;;
;;; Invariant widget mechanics (text shaping, scrolling, IME underlined ranges, selection, clipping,
;;; icon+text positioning, and caching) live once in PAINT.LISP. A style is a singleton standard
;;; CLOS object implementing semantic chrome hooks that receive plain geometry and state (never the
;;; internal BOX struct).
;;;
;;; Every hook is a STYLE-GENERIC-FUNCTION whose ADD-METHOD / REMOVE-METHOD :after methods bump
;;; *STYLE-REVISION* and notify *STYLE-DEFINED-HOOK*, so plain DEFMETHOD definitions hot-reload
;;; open windows with zero wrapper macros:
;;;
;;;   (define-style my-look (genera-style))
;;;
;;;   (defmethod paint-button-chrome ((style my-look) canvas x y w h &key variant state focused)
;;;     (declare (ignore variant))
;;;     (when focused (paint-focus style canvas x y w h))
;;;     (push-rect canvas x y w h (if (eq state :pressed) #x224466FF #x336699FF))
;;;     #xFFFFFFFF)

;;; --- registry & live reload ---

(defconstant +thumb-size+ 16f0 "How wide the thumb of a slider is, for where a press puts it.")

(defclass widget-style ()
  ((name :initarg :name :reader style-name :type keyword)))

(defmethod print-object ((style widget-style) stream)
  (print-unreadable-object (style stream :type t)
    (format stream "~s" (style-name style))))

(defvar *styles* (make-hash-table :test 'eq #+sbcl :synchronized #+sbcl t)
  "Registered singleton style instances, keyed by keyword name.")

(declaim (type fixnum *style-revision*))
(defvar *style-revision* 0
  "Monotonic revision counter bumped whenever a style is registered, unregistered, or redefined.")

(declaim (inline style-revision))
(defun style-revision ()
  "The current style revision, mixed into box paint hashes so live style edits repaint."
  (the fixnum *style-revision*))

(defvar *style-defined-hook* nil
  "A function of no arguments called after a style changes, or NIL. The host sets it so open
windows repaint immediately when a style is edited.")

(defun invalidate-styles ()
  "Bump the style revision and ask open windows to repaint."
  (setf *style-revision* (logand (1+ *style-revision*) #.(1- (ash 1 60))))
  (when *style-defined-hook* (funcall *style-defined-hook*))
  *style-revision*)

(defclass style-generic-function (standard-generic-function) ()
  (:metaclass sb-mop:funcallable-standard-class)
  (:documentation "Generic function class for style hooks that invalidates cached frames whenever
a method is added or removed."))

(defmethod add-method :after ((gf style-generic-function) method)
  (declare (ignore method))
  (invalidate-styles))

(defmethod remove-method :after ((gf style-generic-function) method)
  (declare (ignore method))
  (invalidate-styles))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun default-style-keyword (class-name)
    (let* ((name (symbol-name class-name))
           (suffix "-STYLE")
           (trimmed (if (and (> (length name) (length suffix))
                             (string= name suffix :start1 (- (length name) (length suffix))))
                        (subseq name 0 (- (length name) (length suffix)))
                        name)))
      (intern trimmed :keyword))))

(defun register-style (name instance)
  "Register INSTANCE as the singleton style NAME, add NAME to THEME:+WIDGET-STYLES+, and invalidate
cached frames."
  (check-type name keyword)
  (setf (gethash name *styles*) instance)
  (theme:register-widget-style name)
  (invalidate-styles)
  name)

(defun unregister-style (name)
  "Remove a custom style NAME from the registry and THEME:+WIDGET-STYLES+. Refuses :DEFAULT."
  (when (eq name :default)
    (error "Cannot unregister the :default widget style."))
  (remhash name *styles*)
  (theme:unregister-widget-style name)
  (invalidate-styles)
  name)

(defun style-names ()
  "The names of all registered widget styles."
  (copy-list theme:+widget-styles+))

(defun find-style (designator)
  "The singleton WIDGET-STYLE instance for DESIGNATOR (a style instance or keyword name)."
  (if (typep designator 'widget-style)
      designator
      (or (gethash designator *styles*)
          (error "There is no widget style called ~s. The styles are ~{~s~^, ~}."
                 designator (style-names)))))

(defmacro define-style (class-name (&rest superclasses) &key name)
  "Define a widget style CLOS class CLASS-NAME (inheriting from SUPERCLASSES, defaulting to
(DEFAULT-STYLE)) and register a singleton instance under NAME (defaulting to CLASS-NAME as a
keyword, stripping any trailing -STYLE). Customize widgets with normal DEFMETHOD definitions."
  (let ((supers (or superclasses '(default-style)))
        (keyword (or name (default-style-keyword class-name))))
    `(progn
       (defclass ,class-name ,supers ())
       (register-style ,keyword (make-instance ',class-name :name ,keyword)))))

;;; --- shared chrome helpers ---

(defun paint-box-shadows (canvas x y w h radius shadows)
  "Emit soft shadows for a panel or pressable. Each entry in SHADOWS is (dx dy blur spread color)."
  (loop :for (dx dy blur spread color) :in shadows
        :do (core:push-shadow canvas (+ x dx (- spread)) (+ y dy (- spread))
                              (max 0f0 (+ w spread spread))
                              (max 0f0 (+ h spread spread))
                              (max 0f0 (+ radius spread)) blur color)))

(defun paint-box-border (canvas x y w h radius border-color border-width border-dash)
  "Emit an inside border stroke when BORDER-COLOR is non-NIL and BORDER-WIDTH is positive."
  (when (and border-color (plusp border-width))
    (core:push-rounded-stroke canvas x y w h radius border-width border-color
                              (car border-dash) (cdr border-dash))))

;;; --- the chrome protocol ---

(defgeneric style-scrollbar-inset (style)
  (:generic-function-class style-generic-function)
  (:documentation "Width reserved on the right of a list box when its scrollbar is shown."))

(defgeneric style-button-text (style theme)
  (:generic-function-class style-generic-function)
  (:documentation "The colour of the words, given none of their own, in a pressable that looks like a
button (:LOOK :BUTTON) or is a toggle that is on: what reads on what STYLE draws under them."))

(defgeneric style-pressable-text (style theme outside &key color selected enabled)
  (:generic-function-class style-generic-function)
  (:documentation "The color of the words, given none of their own, in a pressable that is not in the
button's colors: a plain one, one of the app's own COLOR, or, with SELECTED, a toggle that is on in the
:SELECTED-COLOR that COLOR is. OUTSIDE is what words are drawn in around it, or NIL for the theme's text;
the default is that. A style whose faces are dark where the page is light, or the other way round, answers
with what reads on what it draws."))

(defgeneric style-divider-color (style theme)
  (:generic-function-class style-generic-function)
  (:documentation "The color of a divider that is given none and is dashed or thicker than a hairline. A
plain hairline is PAINT-DIVIDER's to draw."))

(defgeneric style-metric (style metric)
  (:generic-function-class style-generic-function)
  (:documentation "Return a layout or chrome metric for STYLE. METRIC is
:scrollbar-inset, how wide the scrollbar is, in from the right edge, where a press is the bar's;
:scrollbar-room, how much of the width of a scroll container or lazy list is kept for the bar and the
gap before it; :focus-outset; :tab-padding-y, the room above the words of a tab and below them;
:plain-dropdown-room, how much taller a plain dropdown is than its words."))

(defgeneric style-text-shift (style widget &key variant state selected open color)
  (:generic-function-class style-generic-function)
  (:documentation "How far from where they would be the words of WIDGET are drawn, as two values, to the
right and down, in points: 0 and 0 unless a style says otherwise. WIDGET is :button,
:button-icon (the icon of a button, which moves on its own), :dropdown, :menu-button, :pressable (all
that is in it), :segment, :tab, or :checkbox, :radio or :switch, whose words are beside it. VARIANT is
as for the chrome of a button or a dropdown; STATE is :normal, :hover, :pressed or :disabled; SELECTED is true of
a segment, a tab or an option that is chosen and of what is on, OPEN of a dropdown or a menu button whose
menu shows, and COLOR is a pressable's own color, if it has one. Only the drawing moves: the layout,
what a press finds and what a screen reader is told stay where they were."))

(defgeneric style-scrollbar-track (style h context)
  (:generic-function-class style-generic-function)
  (:documentation "Where the thumb of a scrollbar H tall can be, for CONTEXT (:scroll, :menu or
:list-box): how far down the bar its track begins, how long the track is, and the least the thumb is
tall, as three values. Both the painting of the bar and the dragging of it go by this."))

(defun scrollbar-thumb (style h shown-fraction position-fraction context)
  "Where the thumb of a scrollbar H tall is: how far down the bar its top is, and how tall it is, as
two values, and how far it can move, as a third."
  (multiple-value-bind (start length least) (style-scrollbar-track style h context)
    (let* ((length (max 0f0 (float length 1f0)))
           (thumb (min length (max (float least 1f0) (* length (float shown-fraction 1f0)))))
           (travel (- length thumb)))
      (values (+ (float start 1f0) (* travel (float position-fraction 1f0))) thumb travel))))

(defgeneric paint-background (style canvas width height theme)
  (:generic-function-class style-generic-function)
  (:documentation "Fill the window background of size WIDTH by HEIGHT for THEME."))

(defgeneric paint-focus (style canvas x y w h &key radius)
  (:generic-function-class style-generic-function)
  (:documentation "Draw the keyboard focus indicator around X, Y, W by H."))

(defgeneric paint-caret (style canvas x y height color)
  (:generic-function-class style-generic-function)
  (:documentation "Draw the text insertion caret at X, Y with HEIGHT and COLOR."))

(defgeneric paint-button-chrome (style canvas x y w h &key variant state focused)
  (:generic-function-class style-generic-function)
  (:documentation "Draw button chrome for VARIANT (:primary, :secondary, :plain) in STATE
(:normal, :hover, :pressed, :disabled). Returns the label/icon foreground colour."))

(defgeneric paint-field-chrome (style canvas x y w h &key focused invalid enabled)
  (:generic-function-class style-generic-function)
  (:documentation "Draw the background and frame of a text field, text area, or list box. A method may
also take :CONTEXT, which says which: :text-field, :combo-box, :text-area, :code-view (a text area with
line numbers) or :list-box."))

(defgeneric paint-gutter-chrome (style canvas x y width height)
  (:generic-function-class style-generic-function)
  (:documentation "Draw the line-number gutter and divider rule of a numbered text area."))

(defgeneric paint-slider (style canvas x y w h &key value variant state focused enabled)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a slider for VALUE in [0, 1] and VARIANT (:bar or :line)."))

(defgeneric paint-progress (style canvas x y w h &key value)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a progress bar for VALUE in [0, 1]."))

(defgeneric paint-checkbox-indicator (style canvas x y size &key checked tick-style state focused enabled)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a checkbox box and mark. Returns (values draw-tick-p tick-color); when
DRAW-TICK-P is true, the caller emits a centred checkmark glyph in TICK-COLOR."))

(defgeneric paint-radio-indicator (style canvas x y size &key selected state focused enabled)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a single radio button indicator at X, Y of diameter SIZE."))

(defgeneric paint-switch-control (style canvas x y w h &key on state focused enabled)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a toggle switch track and thumb at X, Y of size W by H."))

(defgeneric paint-segments-chrome (style canvas x y w h &key lefts widths count selected focused enabled)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a segmented choice control. Returns (values normal-fg selected-fg disabled-fg)."))

(defgeneric paint-tabs-chrome (style canvas x y w h &key lefts widths count selected focused enabled rule)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a tab bar's chrome. Returns (values normal-fg selected-fg disabled-fg)."))

(defgeneric paint-dropdown-chrome (style canvas x y w h &key variant state focused enabled open double-arrow)
  (:generic-function-class style-generic-function)
  (:documentation "Draw dropdown or menu-button chrome for VARIANT (:popup, :field, :plain).
Returns (values text-color text-x text-max-width)."))

(defgeneric paint-menu-chrome (style canvas x y w h)
  (:generic-function-class style-generic-function)
  (:documentation "Draw the frame and background of a popup menu."))

(defgeneric paint-menu-item-chrome (style canvas x y w h &key highlighted)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a menu item's highlight background. Returns (values text-color check-color)."))

(defgeneric paint-scrollbar (style canvas x y w h &key shown-fraction position-fraction context)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a vertical scrollbar on the right edge of X, Y, W by H. CONTEXT is :scroll,
:menu, or :list-box. A method may also take :STATE, which is :pressed while the bar is dragged. The
thumb is drawn where SCROLLBAR-THUMB says, which is where a press finds it."))

(defgeneric paint-scroll-edges (style canvas x y w h &key above below)
  (:generic-function-class style-generic-function)
  (:documentation "Say that what shows in X, Y, W by H, the window of a scroll container, a lazy list
or a list box without its scrollbar, goes on past its top edge (ABOVE) or its bottom edge (BELOW). It
is drawn over what is inside. The default style draws nothing."))

(defgeneric paint-list-row-chrome (style canvas x y w h &key index selected)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a list-box row's background. Returns the row's text colour."))

(defgeneric paint-tooltip-chrome (style canvas x y w h)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a tooltip's box. Returns the tooltip's text colour."))

(defgeneric paint-toast-chrome (style canvas x y w h)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a toast notification's box. Returns the toast's text colour."))

(defgeneric paint-spinner (style canvas x y w h &key step steps)
  (:generic-function-class style-generic-function)
  (:documentation "Draw an indeterminate activity spinner at STEP of STEPS."))

(defgeneric paint-splitter (style canvas x y w h &key vertical state focused)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a split-pane divider handle."))

(defgeneric paint-panel-chrome (style canvas x y w h &key radius color border-color border-width border-dash shadows)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a panel's shadow, background, and border."))

(defgeneric paint-pressable-chrome (style canvas x y w h &key radius color selected selected-color button-like state focused enabled border-color border-width border-dash shadows)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a pressable container's background, focus indicator, and border."))

(defgeneric paint-popover-chrome (style canvas x y w h)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a popover surface's shadow, fill, and border."))

(defgeneric paint-dialog-chrome (style canvas x y w h)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a modal dialog surface's shadow, fill, and border."))

(defgeneric paint-scrim (style canvas x y w h)
  (:generic-function-class style-generic-function)
  (:documentation "Draw the translucent veil behind a modal dialog or overlay."))

(defgeneric paint-divider (style canvas x y w h &key vertical color)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a default thin solid divider rule."))

(defgeneric paint-tree-focus (style canvas x y w h)
  (:generic-function-class style-generic-function)
  (:documentation "Draw the keyboard focus indicator around a tree view."))

(defgeneric paint-tree-row (style canvas x y w h &key selected state disclosure disclosure-x)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a tree row's background and disclosure triangle (:none, :collapsed, :expanded)."))

;;; --- :default style (with declarative chrome tokens) ---

(defun default-border-width ()
  (float (theme:theme-border-width theme:*theme*) 1f0))

(defun paint-declarative-shadow (canvas x y w h radius &key (offset 2f0) (blur 6f0))
  (let ((theme theme:*theme*))
    (ecase (theme:theme-shadow-style theme)
      (:none nil)
      (:soft
       (core:push-shadow canvas x (+ y (max 1f0 (* offset 0.5f0))) w h radius blur #x00000038))
      (:hard
       (core:push-rounded-rect canvas (+ x offset) (+ y offset) w h radius
                               (theme:theme-field-border theme)))
      (:stipple
       (core:push-pattern canvas :checkerboard (+ x offset) (+ y offset) w h radius
                          #x00000000 (theme:theme-text theme))))))

(defun draw-default-outlined-box (style canvas x y w h fill focused)
  (let* ((theme theme:*theme*)
         (radius (float (theme:theme-radius theme) 1f0))
         (bw (default-border-width)))
    (when focused
      (paint-focus style canvas x y w h :radius radius))
    (cond
      ((= bw 1f0)
       (core:push-rounded-rect canvas x y w h radius (theme:theme-field-border theme))
       (core:push-rounded-rect canvas (+ x 1) (+ y 1) (- w 2) (- h 2) (max 0f0 (- radius 1f0)) fill))
      (t
       (core:push-rounded-rect canvas x y w h radius fill)
       (when (plusp bw)
         (core:push-rounded-stroke canvas x y w h radius bw (theme:theme-field-border theme)))))))

(defun draw-default-chevron-down (canvas cx cy color)
  (loop :for i :from 0 :below 4
        :do (core:push-rect canvas (- cx (- 3 i)) (+ cy i) 1.5f0 1f0 color)
            (core:push-rect canvas (+ cx (- 3 i) -0.5f0) (+ cy i) 1.5f0 1f0 color)))

(defun draw-default-triangle-down (canvas cx cy color)
  (loop :for i :from 0 :below 4
        :do (core:push-rect canvas (- cx (- 3 i)) (+ cy i) (+ 1 (* 2 (- 3 i))) 1f0 color)))

(defun draw-default-double-arrows (canvas cx cy color)
  (loop :for i :from 0 :below 4
        :do (core:push-rect canvas (- cx i) (- cy 2 (- 3 i)) (+ 1 (* 2 i)) 1f0 color)
            (core:push-rect canvas (- cx i) (+ cy 2 (- 3 i)) (+ 1 (* 2 i)) 1f0 color)))

(define-style default-style (widget-style))

(defmethod style-scrollbar-inset ((style default-style))
  (declare (ignore style))
  8f0)

(defmethod style-metric ((style default-style) metric)
  (ecase metric
    (:scrollbar-inset (style-scrollbar-inset style))
    (:scrollbar-room 12f0)
    (:focus-outset 2f0)
    (:tab-padding-y (theme:theme-button-padding-y theme:*theme*))
    (:plain-dropdown-room 4f0)))

(defmethod style-text-shift ((style default-style) widget &key variant state selected open color)
  (declare (ignore style widget variant state selected open color))
  (values 0f0 0f0))

(defmethod paint-background ((style default-style) canvas width height theme)
  (declare (ignore style))
  (let ((bg (theme:theme-background theme))
        (pattern (theme:theme-surface-pattern theme)))
    (core:push-rect canvas 0 0 width height bg)
    (unless (eq pattern :solid)
      (core:push-pattern canvas pattern 0 0 width height 0
                         bg (theme:mix-colors bg (theme:theme-text theme) 0.08)))))

(defmethod paint-focus ((style default-style) canvas x y w h &key (radius 0f0))
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (ring (theme:theme-ring theme))
         (r (float radius 1f0)))
    (ecase (theme:theme-focus-style theme)
      (:ring
       (core:push-rounded-rect canvas (- x 2) (- y 2) (+ w 4) (+ h 4) (+ r 2) ring))
      (:glow
       (core:push-shadow canvas (- x 1f0) (- y 1f0) (+ w 2f0) (+ h 2f0) (+ r 1f0)
                         4.5f0 (theme:with-alpha ring 185))
       (core:push-rounded-stroke canvas (- x 1.5f0) (- y 1.5f0) (+ w 3f0) (+ h 3f0)
                                 (+ r 1.5f0) 1.5f0 (theme:with-alpha ring 215)))
      (:marquee
       (core:push-rounded-stroke canvas (- x 2f0) (- y 2f0) (+ w 4f0) (+ h 4f0)
                                 (+ r 2f0) 1f0 ring 2f0 2f0))
      (:brackets
       (let* ((l (- x 2f0))
              (top (- y 2f0))
              (right (+ x w 2f0))
              (bottom (+ y h 2f0))
              (tw 1.5f0)
              (aw (min 6f0 (/ (+ w 4f0) 3f0)))
              (ah (min 6f0 (/ (+ h 4f0) 3f0))))
         (core:push-rect canvas l top aw tw ring)
         (core:push-rect canvas l top tw ah ring)
         (core:push-rect canvas (- right aw) top aw tw ring)
         (core:push-rect canvas (- right tw) top tw ah ring)
         (core:push-rect canvas l (- bottom tw) aw tw ring)
         (core:push-rect canvas l (- bottom ah) tw ah ring)
         (core:push-rect canvas (- right aw) (- bottom tw) aw tw ring)
         (core:push-rect canvas (- right tw) (- bottom ah) tw ah ring))))))

(defmethod paint-caret ((style default-style) canvas x y height color)
  (declare (ignore style))
  (ecase (theme:theme-caret-style theme:*theme*)
    (:bar (core:push-rect canvas x y 1.5f0 height color))
    (:thick (core:push-rect canvas x y 3f0 height color))
    (:block
     (let ((ch (max 4f0 height)))
       (core:push-rounded-stroke canvas x y 6f0 ch 0f0 1f0 color)
       (core:push-rect canvas x y 1.5f0 ch color)))))

(defmethod paint-button-chrome ((style default-style) canvas x y w h &key (variant :primary) (state :normal) focused)
  (let* ((theme theme:*theme*)
         (radius (theme:theme-radius theme))
         (bw (default-border-width)))
    (when focused
      (paint-focus style canvas x y w h :radius radius))
    (let ((fill (case variant
                  (:primary (theme:button-color theme state))
                  (:secondary (case state
                                (:normal (theme:theme-panel theme))
                                (:hover (theme:theme-row-hover theme))
                                (:pressed (theme:mix-colors (theme:theme-panel theme)
                                                            (theme:theme-text theme) 0.2))
                                (:disabled (theme:theme-button-disabled theme))))
                  (:plain (case state
                            (:hover (theme:theme-row-hover theme))
                            (:pressed (theme:mix-colors (theme:theme-background theme)
                                                        (theme:theme-text theme) 0.2))
                            (t nil))))))
      (when (and fill (not (eq variant :plain)) (not (member state '(:disabled :pressed))))
        (paint-declarative-shadow canvas x y w h radius :offset 2f0 :blur 5f0))
      (when fill
        (core:push-rounded-rect canvas x y w h radius fill))
      (when (and (eq variant :secondary) (plusp bw))
        (core:push-rounded-stroke canvas x y w h radius bw (theme:theme-field-border theme))))
    (cond ((eq state :disabled) (theme:theme-dim-text theme))
          ((eq variant :primary) (theme:theme-button-text theme))
          (t (theme:theme-text theme)))))

(defmethod paint-field-chrome ((style default-style) canvas x y w h &key focused invalid (enabled t) context)
  (declare (ignore context))
  (let ((theme theme:*theme*))
    (draw-default-outlined-box style canvas x y w h
                               (cond ((not enabled) (theme:theme-field-disabled theme))
                                     (invalid (theme:theme-field-invalid theme))
                                     (t (theme:theme-field-fill theme)))
                               focused)))

(defmethod paint-gutter-chrome ((style default-style) canvas x y width height)
  (declare (ignore style))
  (core:push-rect canvas (+ x width) y 1f0 height (theme:theme-field-border theme:*theme*)))

(defmethod paint-slider ((style default-style) canvas x y w h &key (value 0f0) (variant :bar) (state :normal) focused (enabled t))
  (declare (ignore style state))
  (let* ((theme theme:*theme*)
         (thumb-x (+ x (/ +thumb-size+ 2) (* (max 1f0 (- w +thumb-size+)) value)))
         (middle (+ y (/ h 2))))
    (cond
      ((eq variant :line)
       (let ((text (if enabled (theme:theme-text theme) (theme:theme-dim-text theme)))
             (bar 3f0) (tall 16f0))
         (core:push-rounded-rect canvas x (- middle 0.5f0) w 1 0 (theme:theme-field-border theme))
         (core:push-rounded-rect canvas x (- middle 1) (- thumb-x x) 2 0 text)
         (when focused
           (core:push-rounded-rect canvas (- thumb-x (/ bar 2) 3) (- middle (/ tall 2) 3)
                                   (+ bar 6) (+ tall 6) 2 (theme:theme-ring theme)))
         (core:push-rounded-rect canvas (- thumb-x (/ bar 2)) (- middle (/ tall 2)) bar tall 0 text)))
      (t
       (core:push-rounded-rect canvas x (- middle 3) w 6 3 (theme:theme-track theme))
       (core:push-rounded-rect canvas x (- middle 3) (- thumb-x x) 6 3 (theme:theme-row-selected theme))
       (when focused
         (core:push-rounded-rect canvas (- thumb-x (/ +thumb-size+ 2) 2)
                                 (- middle (/ +thumb-size+ 2) 2)
                                 (+ +thumb-size+ 4) (+ +thumb-size+ 4)
                                 (+ (/ +thumb-size+ 2) 2) (theme:theme-ring theme)))
       (core:push-rounded-rect canvas (- thumb-x (/ +thumb-size+ 2))
                               (- middle (/ +thumb-size+ 2))
                               +thumb-size+ +thumb-size+
                               (/ +thumb-size+ 2) (theme:theme-thumb theme))))))

(defmethod paint-progress ((style default-style) canvas x y w h &key (value 0f0))
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (filled (* w value)))
    (core:push-rounded-rect canvas x y w h (* 0.5f0 h) (theme:theme-track theme))
    (when (> filled 0f0)
      (core:push-rounded-rect canvas x y (max filled h) h (* 0.5f0 h) (theme:theme-thumb theme)))))

(defmethod paint-checkbox-indicator ((style default-style) canvas x y size &key checked tick-style (state :normal) focused (enabled t))
  (declare (ignore state))
  (let ((theme theme:*theme*))
    (cond
      ((and checked tick-style)
       (let ((radius (theme:theme-radius theme)))
         (when focused
           (paint-focus style canvas x y size size :radius radius))
         (core:push-rounded-rect canvas x y size size radius
                                 (if enabled (theme:theme-button theme) (theme:theme-button-disabled theme)))
         (values t (if enabled (theme:theme-button-text theme) (theme:theme-dim-text theme)))))
      (t
       (draw-default-outlined-box style canvas x y size size (theme:theme-field-fill theme) focused)
       (when checked
         (core:push-rounded-rect canvas (+ x 4) (+ y 4) (- size 8) (- size 8) 2f0
                                 (theme:theme-row-selected theme)))
       (values nil nil)))))

(defmethod paint-radio-indicator ((style default-style) canvas x y size &key selected (state :normal) focused (enabled t))
  (declare (ignore state enabled))
  (let ((theme theme:*theme*)
        (r (/ size 2)))
    (when (and focused selected)
      (paint-focus style canvas x y size size :radius r))
    (core:push-rounded-rect canvas x y size size r (theme:theme-field-border theme))
    (core:push-rounded-rect canvas (+ x 1) (+ y 1) (- size 2) (- size 2) (/ (- size 2) 2)
                            (theme:theme-field-fill theme))
    (when selected
      (core:push-rounded-rect canvas (+ x 4) (+ y 4) (- size 8) (- size 8) (/ (- size 8) 2)
                              (theme:theme-row-selected theme)))))

(defmethod paint-switch-control ((style default-style) canvas x y w h &key on (state :normal) focused (enabled t))
  (declare (ignore state))
  (let ((theme theme:*theme*)
        (knob (- h 4)))
    (when focused
      (paint-focus style canvas x y w h :radius (/ h 2)))
    (core:push-rounded-rect canvas x y w h (/ h 2)
                            (if on (theme:theme-row-selected theme) (theme:theme-track theme)))
    (core:push-rounded-rect canvas (if on (+ x w (- knob) -2) (+ x 2)) (+ y 2) knob knob (/ knob 2)
                            (if enabled (theme:theme-thumb theme) (theme:theme-dim-text theme)))))

(defmethod paint-segments-chrome ((style default-style) canvas x y w h &key lefts widths count selected focused (enabled t))
  (declare (ignore enabled))
  (let ((theme theme:*theme*))
    (draw-default-outlined-box style canvas x y w h (theme:theme-field-fill theme) focused)
    (let ((radius (theme:theme-radius theme)))
      (dotimes (i count)
        (let ((left (+ x (svref lefts i)))
              (width (svref widths i)))
          (cond ((= i selected)
                 (core:push-rounded-rect canvas (+ left 2) (+ y 2) (- width 4) (- h 4)
                                         (max 0 (- radius 2)) (theme:theme-row-selected theme)))
                ((and (plusp i) (/= (1- i) selected))
                 (core:push-rect canvas left (+ y 5) 1 (- h 10) (theme:theme-field-border theme)))))))
    (values (theme:theme-text theme) (theme:theme-button-text theme) (theme:theme-dim-text theme))))

(defmethod paint-tabs-chrome ((style default-style) canvas x y w h &key lefts widths count selected focused (enabled t) (rule t))
  (declare (ignore style enabled))
  (let ((theme theme:*theme*))
    (when rule
      (core:push-rect canvas x (+ y h -1) w 1 (theme:theme-field-border theme)))
    (when (<= 0 selected (1- count))
      (let ((left (+ x (svref lefts selected)))
            (width (svref widths selected)))
        (core:push-rect canvas (+ left 4) (+ y h -3) (- width 8) 3
                        (if focused (theme:theme-ring theme) (theme:theme-row-selected theme)))))
    (values (theme:theme-dim-text theme) (theme:theme-text theme) (theme:theme-dim-text theme))))

(defmethod paint-dropdown-chrome ((style default-style) canvas x y w h &key (variant :popup) (state :normal) focused (enabled t) open double-arrow)
  (let ((theme theme:*theme*))
    (case variant
      (:field
       (draw-default-outlined-box style canvas x y w h
                                  (if enabled (theme:theme-field-fill theme) (theme:theme-field-disabled theme))
                                  focused)
       (let ((color (if enabled (theme:theme-text theme) (theme:theme-dim-text theme))))
         (draw-default-chevron-down canvas (+ x w -16) (+ y (/ h 2) -2) color)
         (values color (+ x (theme:theme-field-padding-x theme)) (- w 40f0))))
      (:plain
       (let ((color (if enabled (theme:theme-text theme) (theme:theme-dim-text theme))))
         (when focused
           (core:push-rounded-rect canvas (- x 3) (- y 1) (+ w 6) (+ h 2) 3 (theme:theme-ring theme))
           (core:push-rounded-rect canvas (- x 1) (+ y 1) (+ w 2) (- h 2) 2 (theme:theme-background theme)))
         (when (or (member state '(:hover :pressed)) open)
           (core:push-rect canvas x (- (+ y h) 1) w 1 color))
         (values color x w)))
      (t
       (when focused
         (paint-focus style canvas x y w h :radius (theme:theme-radius theme)))
       (when (and enabled (not (or open (eq state :pressed))))
         (paint-declarative-shadow canvas x y w h (theme:theme-radius theme) :offset 2f0 :blur 5f0))
       (core:push-rounded-rect canvas x y w h (theme:theme-radius theme)
                               (theme:button-color theme (if open :pressed state)))
       (let ((fg (if enabled (theme:theme-button-text theme) (theme:theme-dim-text theme))))
         (if double-arrow
             (draw-default-double-arrows canvas (+ x w -16) (+ y (/ h 2)) (theme:theme-button-text theme))
             (draw-default-triangle-down canvas (+ x w -16) (+ y (/ h 2) -1) (theme:theme-button-text theme)))
         (values fg (+ x (theme:theme-button-padding-x theme)) (- w 44f0)))))))

(defmethod paint-menu-chrome ((style default-style) canvas x y w h)
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (bw (default-border-width)))
    (paint-declarative-shadow canvas x y w h 6f0 :offset 3f0 :blur 12f0)
    (cond
      ((= bw 1f0)
       (core:push-rounded-rect canvas (- x 1) (- y 1) (+ w 2) (+ h 2) 7 (theme:theme-field-border theme))
       (core:push-rounded-rect canvas x y w h 6 (theme:theme-panel theme)))
      (t
       (core:push-rounded-rect canvas x y w h 6 (theme:theme-panel theme))
       (when (plusp bw)
         (core:push-rounded-stroke canvas x y w h 6 bw (theme:theme-field-border theme)))))))

(defmethod paint-menu-item-chrome ((style default-style) canvas x y w h &key highlighted)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (when highlighted
      (core:push-rounded-rect canvas x y w h 4 (theme:theme-row-selected theme)))
    (values (if highlighted (theme:theme-button-text theme) (theme:theme-text theme))
            (theme:theme-text theme))))

(defmethod style-button-text ((style default-style) theme)
  (declare (ignore style))
  (theme:theme-button-text theme))

(defmethod style-pressable-text ((style default-style) theme outside &key color selected enabled)
  (declare (ignore style theme color selected enabled))
  outside)

(defmethod style-divider-color ((style default-style) theme)
  (declare (ignore style))
  (theme:theme-field-border theme))

(defmethod style-scrollbar-track ((style default-style) h context)
  (declare (ignore style context))
  (values 4f0 (- h 8f0) 12f0))

(defmethod paint-scroll-edges ((style default-style) canvas x y w h &key above below)
  (declare (ignore style canvas x y w h above below))
  nil)

(defmethod paint-scrollbar ((style default-style) canvas x y w h &key (shown-fraction 1f0) (position-fraction 0f0) (context :scroll) (state :normal))
  (declare (ignore state))
  (multiple-value-bind (top bar) (scrollbar-thumb style h shown-fraction position-fraction context)
    (if (eq context :menu)
        (core:push-rounded-rect canvas (+ x w -6f0) (+ y top) 3f0 bar 1.5f0
                                (theme:theme-field-border theme:*theme*))
        (core:push-rounded-rect canvas (+ x w -8f0) (+ y top) 4f0 bar 2f0
                                (theme:theme-field-border theme:*theme*)))))

(defmethod paint-list-row-chrome ((style default-style) canvas x y w h &key index selected)
  (declare (ignore style index))
  (let ((theme theme:*theme*))
    (when selected
      (core:push-rounded-rect canvas (+ x 2f0) y (max 0f0 (- w 4f0)) h 4f0 (theme:theme-row-selected theme)))
    (if selected (theme:theme-button-text theme) (theme:theme-text theme))))

(defmethod paint-tooltip-chrome ((style default-style) canvas x y w h)
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (bw (default-border-width)))
    (paint-declarative-shadow canvas x y w h 4f0 :offset 2f0 :blur 6f0)
    (cond
      ((= bw 1f0)
       (core:push-rounded-rect canvas (- x 1) (- y 1) (+ w 2) (+ h 2) 5 (theme:theme-field-border theme))
       (core:push-rounded-rect canvas x y w h 4 (theme:theme-tooltip theme)))
      (t
       (core:push-rounded-rect canvas x y w h 4 (theme:theme-tooltip theme))
       (when (plusp bw)
         (core:push-rounded-stroke canvas x y w h 4 bw (theme:theme-field-border theme)))))
    (theme:theme-tooltip-text theme)))

(defmethod paint-toast-chrome ((style default-style) canvas x y w h)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (paint-declarative-shadow canvas x y w h 10f0 :offset 3f0 :blur 12f0)
    (core:push-rounded-rect canvas x y w h 10 (theme:theme-tooltip theme))
    (theme:theme-tooltip-text theme)))

(defmethod paint-spinner ((style default-style) canvas x y w h &key (step 0) (steps 8))
  (declare (ignore style))
  (let* ((size (min w h))
         (dot (max 2f0 (* size 0.22f0)))
         (radius (/ (- size dot) 2))
         (cx (+ x (/ w 2)))
         (cy (+ y (/ h 2))))
    (dotimes (i steps)
      (let* ((angle (* 2 pi (/ i steps)))
             (behind (mod (- step i) steps))
             (alpha (max 40 (- 255 (* behind 30)))))
        (core:push-rounded-rect canvas (- (+ cx (* radius (float (sin angle) 1f0))) (/ dot 2))
                                (- (- cy (* radius (float (cos angle) 1f0))) (/ dot 2))
                                dot dot (/ dot 2)
                                (theme:with-alpha (theme:theme-text theme:*theme*) alpha))))))

(defmethod paint-splitter ((style default-style) canvas x y w h &key vertical (state :normal) focused)
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (strong (or focused (member state '(:hover :pressed))))
         (thick (if strong 2f0 1f0))
         (color (if strong (theme:theme-ring theme) (theme:theme-field-border theme))))
    (if vertical
        (core:push-rect canvas (+ x (/ (- w thick) 2)) y thick h color)
        (core:push-rect canvas x (+ y (/ (- h thick) 2)) w thick color))))

(defmethod paint-panel-chrome ((style default-style) canvas x y w h &key (radius 0f0) color border-color (border-width 0f0) border-dash shadows)
  (declare (ignore style))
  (let ((theme theme:*theme*)
        (bw (default-border-width)))
    (paint-box-shadows canvas x y w h radius shadows)
    (unless shadows
      (paint-declarative-shadow canvas x y w h radius :offset 3f0 :blur 8f0))
    (core:push-rounded-rect canvas x y w h radius (or color (theme:theme-panel theme)))
    (if (and border-color (plusp border-width))
        (paint-box-border canvas x y w h radius border-color border-width border-dash)
        (when (and (null color) (> bw 1f0))
          (core:push-rounded-stroke canvas x y w h radius bw (theme:theme-field-border theme))))))

(defmethod paint-pressable-chrome ((style default-style) canvas x y w h &key (radius 0f0) color selected selected-color button-like
                                     (state :normal) focused (enabled t)
                                     border-color (border-width 0f0) border-dash shadows)
  (declare (ignore enabled))
  (paint-box-shadows canvas x y w h radius shadows)
  (let* ((theme theme:*theme*)
         (fill (cond (selected (or selected-color (theme:theme-row-selected theme)))
                     (button-like (theme:button-color theme state))
                     (t (let ((base (or color (theme:theme-panel theme))))
                          (case state
                            (:hover (theme:mix-colors base (theme:theme-text theme) 0.08))
                            (:pressed (theme:mix-colors base (theme:theme-text theme) 0.16))
                            (t base)))))))
    (when focused
      (paint-focus style canvas x y w h :radius radius))
    (core:push-rounded-rect canvas x y w h radius fill))
  (paint-box-border canvas x y w h radius border-color border-width border-dash))

(defmethod paint-popover-chrome ((style default-style) canvas x y w h)
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (bw (default-border-width)))
    (paint-declarative-shadow canvas x y w h 10f0 :offset 4f0 :blur 14f0)
    (cond
      ((= bw 1f0)
       (core:push-rounded-rect canvas (- x 1) (- y 1) (+ w 2) (+ h 2) 11 (theme:theme-field-border theme))
       (core:push-rounded-rect canvas x y w h 10 (theme:theme-panel theme)))
      (t
       (core:push-rounded-rect canvas x y w h 10 (theme:theme-panel theme))
       (when (plusp bw)
         (core:push-rounded-stroke canvas x y w h 10 bw (theme:theme-field-border theme)))))))

(defmethod paint-dialog-chrome ((style default-style) canvas x y w h)
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (bw (default-border-width)))
    (paint-declarative-shadow canvas x y w h 10f0 :offset 5f0 :blur 18f0)
    (cond
      ((= bw 1f0)
       (core:push-rounded-rect canvas (- x 1) (- y 1) (+ w 2) (+ h 2) 11 (theme:theme-field-border theme))
       (core:push-rounded-rect canvas x y w h 10 (theme:theme-panel theme)))
      (t
       (core:push-rounded-rect canvas x y w h 10 (theme:theme-panel theme))
       (when (plusp bw)
         (core:push-rounded-stroke canvas x y w h 10 bw (theme:theme-field-border theme)))))))

(defmethod paint-scrim ((style default-style) canvas x y w h)
  (declare (ignore style))
  (core:push-rect canvas x y w h (theme:theme-scrim theme:*theme*)))

(defmethod paint-divider ((style default-style) canvas x y w h &key vertical color)
  (declare (ignore style vertical))
  (core:push-rect canvas x y w h (or color (theme:theme-field-border theme:*theme*))))

(defmethod paint-tree-focus ((style default-style) canvas x y w h)
  (declare (ignore style))
  (core:push-rounded-stroke canvas (- x 2) (- y 2) (+ w 4) (+ h 4)
                            (theme:theme-radius theme:*theme*) 2 (theme:theme-ring theme:*theme*)))

(defmethod paint-tree-row ((style default-style) canvas x y w h &key selected (state :normal) (disclosure :none) disclosure-x)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (cond (selected
           (core:push-rounded-rect canvas x y w h 4 (theme:theme-row-selected theme)))
          ((member state '(:hover :pressed))
           (core:push-rounded-rect canvas x y w h 4 (theme:theme-row-hover theme))))
    (unless (eq disclosure :none)
      (let ((cx disclosure-x)
            (cy (+ y (/ h 2)))
            (color (theme:theme-dim-text theme)))
        (if (eq disclosure :collapsed)
            (loop :for i :from 0 :below 4
                  :do (core:push-rect canvas (+ cx i) (- cy (- 3 i)) 1 (+ 1 (* 2 (- 3 i))) color))
            (loop :for i :from 0 :below 4
                  :do (core:push-rect canvas (- cx (- 3 i)) (+ cy i -1) (+ 1 (* 2 (- 3 i))) 1 color)))))))
