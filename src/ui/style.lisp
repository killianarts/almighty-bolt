(defpackage #:almighty-bolt/ui/style
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:compat #:almighty-bolt/compat))
  (:export #:widget-style
           #:style-name
           #:style-generic-function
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
           #:paint-overscroll
           #:paint-page
           #:paint-bar
           #:paint-tab-item
           #:style-tab-text
           #:paint-sheet
           #:paint-refresh
           #:paint-text-handle
           #:style-overlay-presentation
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
;;;   (define-style my-look (almighty-style))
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

(defvar *styles* (make-hash-table :test 'eq :synchronized t)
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
  #+sbcl (:metaclass sb-mop:funcallable-standard-class)
  #+ecl (:metaclass clos:funcallable-standard-class)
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
  "Remove the style NAME from the registry and THEME:+WIDGET-STYLES+. A theme of that style can no longer be
drawn in."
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
          (error "There is no widget style called ~s. ~:[There are none: load a design system, or define one ~
                  with DEFINE-STYLE~;The styles are ~:*~{~s~^, ~}~]."
                 designator (style-names)))))

(defmacro define-style (class-name (&rest superclasses) &key name)
  "Define a widget style CLOS class CLASS-NAME (inheriting from SUPERCLASSES, defaulting to
(WIDGET-STYLE), which draws nothing: such a style defines every PAINT- function) and register a
singleton instance under NAME (defaulting to CLASS-NAME as a keyword, stripping any trailing -STYLE).
Customize widgets with normal DEFMETHOD definitions."
  (let ((supers (or superclasses '(widget-style)))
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
:plain-dropdown-room, how much taller a plain dropdown is than its words; :min-touch-target, how
large a control is to a finger, however small it is drawn (48 at least on Android);
:tab-bar-height, how tall a tab bar is over the home indicator; and :transition-ms, how long a screen
takes to slide over another."))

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

(defgeneric paint-field-chrome (style canvas x y w h &key focused invalid enabled &allow-other-keys)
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

(defgeneric paint-scrollbar (style canvas x y w h &key shown-fraction position-fraction context
                                   &allow-other-keys)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a vertical scrollbar on the right edge of X, Y, W by H. CONTEXT is :scroll,
:menu, or :list-box. A method may also take :STATE, which is :pressed while the bar is dragged. The
thumb is drawn where SCROLLBAR-THUMB says, which is where a press finds it."))

(defgeneric paint-scroll-edges (style canvas x y w h &key above below)
  (:generic-function-class style-generic-function)
  (:documentation "Say that what shows in X, Y, W by H, the window of a scroll container, a lazy list
or a list box without its scrollbar, goes on past its top edge (ABOVE) or its bottom edge (BELOW). It
is drawn over what is inside. A style that does not define it draws nothing."))

(defgeneric paint-overscroll (style canvas x y w h stretch)
  (:generic-function-class style-generic-function)
  (:documentation "Say that a finger pulls what shows in X, Y, W by H past an end, as Android does: STRETCH
is how far, a share of H from 0 to 1, negative past the top. It is drawn over what is inside."))

(defgeneric paint-page (style canvas x y w h &key shade)
  (:generic-function-class style-generic-function)
  (:documentation "Draw what a screen of a NAV-STACK stands on, which hides the screen under it, and
over that, for a screen that another slides over, black SHADE (0 to 1) of the way."))

(defgeneric paint-bar (style canvas x y w h &key edge)
  (:generic-function-class style-generic-function)
  (:documentation "Draw a navigation bar (EDGE :BOTTOM, the side its content is on) or a tab bar
(:TOP)."))

(defgeneric paint-tab-item (style canvas x y w h &key selected pressed)
  (:generic-function-class style-generic-function)
  (:documentation "Draw what marks one tab of a tab bar, under its words."))

(defgeneric style-tab-text (style theme selected)
  (:generic-function-class style-generic-function)
  (:documentation "The color of the words of a tab of a tab bar."))

(defgeneric paint-sheet (style canvas x y w h)
  (:generic-function-class style-generic-function)
  (:documentation "Draw the sheet that comes up from the bottom, with what says it can be dragged.
Its content begins 24 points down."))

(defgeneric paint-refresh (style canvas x y size &key progress step)
  (:generic-function-class style-generic-function)
  (:documentation "Draw, in the square SIZE points wide at X, Y, what says a list is being refreshed:
with PROGRESS (0 to 1), how far it has been pulled towards it; without, at STEP of its turning."))

(defgeneric paint-text-handle (style canvas x y w h end)
  (:generic-function-class style-generic-function)
  (:documentation "Draw the knob under one END (:from or :to) of a selection that a finger made: the
rectangle is what the finger hits, and that end of the selection is at its top right corner for
:from and its top left corner for :to."))

(defgeneric style-overlay-presentation (style)
  (:generic-function-class style-generic-function)
  (:documentation "How the menus of a DROPDOWN, MENU-BUTTON or CONTEXT-MENU come up: :POPUP, by
what opens them, or :SHEET, up from the bottom of the window in rows a finger can hit."))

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

;;; --- what a style need not say ---
;;;
;;; The library draws nothing itself: every PAINT- function but the two here is for a style to define, or
;;; to inherit from another. These are sizes, colors and places that suit most, on the class that every
;;; style is one of.

(defmethod style-scrollbar-inset ((style widget-style))
  8f0)

(defmethod style-metric ((style widget-style) metric)
  (ecase metric
    (:scrollbar-inset (style-scrollbar-inset style))
    (:scrollbar-room 12f0)
    (:focus-outset 2f0)
    (:tab-padding-y (theme:theme-button-padding-y (theme:current-theme)))
    (:plain-dropdown-room 4f0)
    (:min-touch-target 44f0)
    (:tab-bar-height 49f0)
    (:transition-ms 300f0)))

(defmethod style-text-shift ((style widget-style) widget &key variant state selected open color)
  (declare (ignore widget variant state selected open color))
  (values 0f0 0f0))

(defmethod style-button-text ((style widget-style) theme)
  (theme:theme-button-text theme))

(defmethod style-pressable-text ((style widget-style) theme outside &key color selected enabled)
  (declare (ignore theme color selected enabled))
  outside)

(defmethod style-divider-color ((style widget-style) theme)
  (theme:theme-field-border theme))

(defmethod style-scrollbar-track ((style widget-style) h context)
  (declare (ignore context))
  (values 4f0 (- h 8f0) 12f0))

(defmethod paint-scroll-edges ((style widget-style) canvas x y w h &key above below)
  (declare (ignore canvas x y w h above below))
  nil)

(defmethod paint-overscroll ((style widget-style) canvas x y w h stretch)
  (let ((band (min 48f0 (* (abs stretch) h 0.5f0))))
    (core:push-rect canvas x (if (minusp stretch) y (- (+ y h) band)) w band
                    (theme:theme-selection (theme:current-theme)))))

(defmethod paint-scrim ((style widget-style) canvas x y w h)
  (core:push-rect canvas x y w h (theme:theme-scrim (theme:current-theme))))

(defmethod paint-page ((style widget-style) canvas x y w h &key (shade 0f0))
  (core:push-rect canvas x y w h (theme:theme-background (theme:current-theme)))
  (when (plusp shade)
    (core:push-rect canvas x y w h (theme:with-alpha 0 (* 255 shade)))))

(defmethod paint-bar ((style widget-style) canvas x y w h &key (edge :bottom))
  (let ((theme (theme:current-theme)))
    (core:push-rect canvas x y w h (theme:theme-panel theme))
    (core:push-rect canvas x (if (eq edge :bottom) (- (+ y h) 1f0) y) w 1f0
                    (theme:theme-field-border theme))))

(defmethod paint-tab-item ((style widget-style) canvas x y w h &key selected pressed)
  (declare (ignore h pressed))
  (when selected
    (core:push-rect canvas (+ x (* 0.25f0 w)) y (* 0.5f0 w) 3f0 (theme:theme-accent (theme:current-theme)))))

(defmethod style-tab-text ((style widget-style) theme selected)
  (declare (ignore selected))
  (theme:theme-text theme))

(defmethod paint-sheet ((style widget-style) canvas x y w h)
  (paint-dialog-chrome style canvas x y w h)
  (core:push-rounded-rect canvas (+ x (/ (- w 36f0) 2f0)) (+ y 8f0) 36f0 5f0 2.5f0
                          (theme:theme-field-border (theme:current-theme))))

(defmethod paint-refresh ((style widget-style) canvas x y size &key progress (step 0))
  (paint-spinner style canvas x y size size
                 :step (if progress (floor (* progress 7)) step)
                 :steps 8))

(defmethod style-overlay-presentation ((style widget-style))
  :popup)

(defmethod paint-text-handle ((style widget-style) canvas x y w h end)
  (declare (ignore h))
  ;; A round knob with one square corner, which points at the end of the selection.
  (let ((color (theme:theme-accent (theme:current-theme)))
        (left (if (eq end :from) (- (+ x w) 18f0) x)))
    (core:push-rounded-rect canvas left y 18f0 18f0 9f0 color)
    (core:push-rect canvas (if (eq end :from) (+ left 9f0) left) y 9f0 9f0 color)))
