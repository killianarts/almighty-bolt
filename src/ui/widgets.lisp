(defpackage #:almighty-bolt/ui/widgets
  (:use #:cl)
  (:local-nicknames (#:hash #:almighty-bolt/ui/hash)
                    (#:box #:almighty-bolt/ui/box)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:physics #:almighty-bolt/ui/physics)
                    (#:text-edit #:almighty-bolt/text-edit)
                    (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:style #:almighty-bolt/ui/style))
  (:import-from #:almighty-bolt/internals
                #:image)
  (:export #:missing-id
           #:missing-id-widget
           #:required-id
           #:set-size-limits
           #:maybe-size-limits
           #:look-of
           #:label
           #:paragraph
           #:paragraph-state
           #:selection-state-p
           #:selection-state-state
           #:paragraph-state-text
           #:paragraph-state-lines
           #:paragraph-state-line-strings
           #:paragraph-state-widest
           #:paragraph-state-theme-id
           #:paragraph-state-font
           #:with-theme
           #:paragraph-state-wrapped-at
           #:paragraph-state-generation
           #:scroll-state-bar
           #:scroll-state-bar-width
           #:set-paragraph-lines
           #:button
           #:slider
           #:choice
           #:checkbox
           #:switch
           #:tabs
           #:spinner
           #:+spinner-steps+
           #:list-box
           #:make-typing
           #:typed-letter
           #:find-typed
           #:progress
           #:image
           #:canvas
           #:scrim
           #:column
           #:row
           #:stack
           #:padding
           #:sized
           #:panel
           #:center
           #:stage
           #:scroll
           #:begin-scroll
           #:end-scroll
           #:scroll-state
           #:scroll-state-offset
           #:scroll-state-content-height
           #:scroll-state-viewport-height
           #:scroll-state-following
           #:scroll-state-over
           #:scroll-state-stretch
           #:scroll-state-refreshing
           #:scroll-state-pullable-p
           #:safe-area
           #:+ring-reach+
           #:lazy-list
           #:begin-lazy-list
           #:lazy-list-rows
           #:+lazy-list-height+
           #:wheel-can-move-p
           #:flexible
           #:shortcut
           #:*shortcuts-heard*
           #:app-menu
           #:spacer
           #:divider
           #:on-change
           #:sync
           #:press-modifiers
           #:build-again
           #:grid
           #:pressable
           #:*foreground*
           #:appearance
           #:shadows-hash
           #:resolve-option-labels
           #:text-press
           #:index-at
           #:press-text
           #:text-press-controls
           #:text-press-grab
           #:text-press-selects
           #:touch-selected
           #:selection-controls
           #:selection-state
           #:selection-state-state
           #:drag-text
           #:choice-state
           #:choice-state-lefts
           #:choice-state-widths
           #:choice-state-tops
           #:choice-state-option-height
           #:make-choice-state
           #:track-click
           #:choice-state-badges
           #:list-state
           #:list-state-top
           #:canvas-state
           #:canvas-state-fragment
           #:widget-face
           #:face-font
           #:ui-font
           #:ui-face
           #:text-metrics
           #:*face*
           #:+dot-size+
           #:+switch-width+))

(in-package #:almighty-bolt/ui/widgets)

;;; The widgets of the immediate app, which are functions the interface calls, in order,
;;; every build. A widget that can be used returns what happened to it (a button, whether it
;;; was clicked; a field, its text and whether the person changed it), and holds nothing but
;;; the little that must outlive a frame (a caret), which is kept by its key. What the
;;; application holds (the text, the number, the choice) is passed in each time and is what
;;; the widget shows, so the application is in charge.

(defconstant +dot-size+ 16f0)

(defconstant +switch-width+ 32f0 "How wide the track of a switch is; it is half as tall.")

(defvar *face* nil
  "The face of the widget being described, while it takes its input (a field measures its text with
it), or NIL.")

(defun appearance ()
  "Whether the window the app is drawn in is dark or light, as the system shows it: :dark or :light.
An app that draws in a theme of its own picks its dark or its light one by it; it changes when the
system's setting does, and the app is drawn again."
  (let ((context (ui:ui-context ui:*ui*)))
    (if context (core:context-appearance context) :dark)))

(defun widget-face (font role)
  "The face a widget whose :FONT is FONT (a font designator, or NIL) and whose role is ROLE is drawn
in, in the theme it is described in."
  (theme:resolve-face font role theme:*theme*))

(defstruct (face-entry (:constructor make-face-entry (font step baseline)))
  (font nil :read-only t)
  (step 0f0 :type single-float :read-only t)
  (baseline 0f0 :type single-float :read-only t))

(defun resolve-face-entry (context face)
  "Resolve and cache FACE's platform font, line step and baseline on CONTEXT."
  (let* ((cache (core:context-face-cache context))
         (entry (or (gethash face cache)
                    ;; As large as the person has set text to be.
                    (let* ((scale (core:context-font-scale context))
                           (font (core:context-font context
                                                    (theme:face-family face)
                                                    (* (theme:face-size face) scale)
                                                    (theme:face-weight face)
                                                    (theme:face-tracking face))))
                      (multiple-value-bind (ascent descent) (core:context-font-metrics context font)
                        (let* ((natural (float (+ ascent descent) 1f0))
                               (step (if (theme:face-line-height face)
                                         (* (theme:face-line-height face) scale)
                                         natural))
                               (baseline (+ (float ascent 1f0) (* 0.5f0 (- step natural))))
                               (new (make-face-entry font step baseline)))
                          (setf (gethash face cache) new)
                          new))))))
    (setf (core:context-last-face context) face
          (core:context-last-font context) (face-entry-font entry)
          (core:context-last-step context) (face-entry-step entry)
          (core:context-last-baseline context) (face-entry-baseline entry))
    entry))

(declaim (inline face-font text-metrics))
(defun face-font (context face)
  "The font of CONTEXT that FACE is."
  (if (eq face (core:context-last-face context))
      (core:context-last-font context)
      (face-entry-font (resolve-face-entry context face))))

(defun ui-face (&optional box)
  "The face of BOX if it has one, or of the widget being described, or the theme's body."
  (let ((font (and box (box:box-font box))))
    (cond ((theme:face-p font) font)
          (*face*)
          (t (theme:theme-face theme:*theme* :body)))))

(defun ui-font (context &optional box)
  "The font of BOX (see UI-FACE), in CONTEXT."
  (face-font context (ui-face box)))

(defun text-metrics (context face)
  "How far apart the lines of FACE are, and how far down a line its baseline is, as two values: the
face's line height, or its font's ascent and descent; the text in the middle of the line."
  (if (eq face (core:context-last-face context))
      (values (core:context-last-step context) (core:context-last-baseline context))
      (let ((entry (resolve-face-entry context face)))
        (values (face-entry-step entry) (face-entry-baseline entry)))))

(defmacro with-theme ((theme) &body body)
  "What BODY describes, drawn in THEME (a theme, or the name of one) rather than the theme it is in.
A menu, a popover or a dialog that BODY opens is in THEME too."
  `(let ((theme:*theme* (theme:find-theme ,theme)))
     ,@body))

;;; Every widget takes an :id, and the call is an error without one. The id is what keeps a
;;; widget's caret, selection, scroll and the keyboard with it from frame to frame and across a
;;; reload, and what a test or a replay script finds it by.

(define-condition missing-id (error)
  ((widget :initarg :widget :reader missing-id-widget))
  (:report (lambda (condition stream)
             (format stream "A ~(~a~) needs an :id, a name that stays with it from frame to frame, ~
                             as in (~(~a~) ... :id :a-name)."
                     (missing-id-widget condition) (missing-id-widget condition)))))

(defun required-id (widget)
  "The default of the :id of WIDGET (a symbol), which is to say that there is none."
  (error 'missing-id :widget widget))

;;; --- the look of a box from the pointer and keyboard ---

(defun look-of (ui key enabled)
  "A small number for how the box KEY looks: 0 plain, 1 hovered, 2 pressed (the pointer over
the box a press began on), 3 disabled, and 4 more if it has the keyboard."
  (+ (cond ((not enabled) 3)
           ((and (= (ui:ui-active ui) key) (= (ui:ui-hot ui) key)) 2)
           ((and (= (ui:ui-hot ui) key) (zerop (ui:ui-active ui))) 1)
           (t 0))
     (if (and enabled (= (ui:ui-focus ui) key)) 4 0)))

(defun track-click (ui key)
  "Track pointer press/release activation on KEY: take a hot press into UI-ACTIVE, and on release
while active clear UI-ACTIVE and return true if the pointer is still over KEY."
  (when (and (= (ui:ui-hot ui) key) (ui:ui-pressed ui))
    (ui:consume-press ui)
    (setf (ui:ui-active ui) key))
  (when (and (= (ui:ui-active ui) key) (ui:ui-released ui))
    (ui:consume-release ui)
    (setf (ui:ui-active ui) 0)
    (= (ui:ui-hot ui) key)))

;;; --- containers ---

(defun set-size-limits (box
                     width height min-width min-height max-width max-height)
  "Give the container BOX the least and greatest size it was described with. WIDTH is both the least
and the greatest width, and HEIGHT the height; MIN- and MAX- give one side only. Each is within what
the container's parent allows, which wins."
  (flet ((size (value) (and value (float value 1f0))))
    (let ((min-w (size (or width min-width))) (max-w (size (or width max-width)))
          (min-h (size (or height min-height))) (max-h (size (or height max-height))))
      (setf (box:box-min-w box) (or min-w 0f0)
            (box:box-max-w box) (or max-w -1f0)
            (box:box-min-h box) (or min-h 0f0)
            (box:box-max-h box) (or max-h -1f0)))))

(defmacro with-container ((box kind &rest keys) &body body)
  `(let ((,box (ui:open-box ui:*ui* ,kind :id ,(getf keys :id))))
     (unwind-protect
          (progn ,@body nil)
       (ui:close-box ui:*ui*))))

(defmacro maybe-size-limits (box width height min-width min-height max-width max-height)
  (if (or width height min-width min-height max-width max-height)
      `(set-size-limits ,box ,width ,height ,min-width ,min-height ,max-width ,max-height)
      nil))

(defun flexible (box flex)
  "Give BOX, a container whose children go one under another, FLEX shares of the free room of the row
or column it is in; one that takes a share makes what is in it as wide as it is."
  (when (plusp flex)
    (setf (box:box-flex box) (float flex 1f0)
          (box:box-cross-align box) :stretch)))

(defmacro column ((&key id (gap 0) (main-align :start) (cross-align :start) fill (flex 0)
                     width height min-width min-height max-width max-height)
                  &body body)
  "Children one under another."
  (let ((box (gensym "BOX")))
    `(with-container (,box :column :id ,id)
       (maybe-size-limits ,box ,width ,height ,min-width ,min-height ,max-width ,max-height)
       (setf (box:box-gap ,box) (float ,gap 1f0) (box:box-main-align ,box) ,main-align
             (box:box-cross-align ,box) ,cross-align (box:box-fill ,box) ,fill
             (box:box-flex ,box) (float ,flex 1f0))
       ,@body)))

(defmacro row ((&key id (gap 0) (main-align :start) (cross-align :start) fill (flex 0)
                     width height min-width min-height max-width max-height)
               &body body)
  "Children side by side."
  (let ((box (gensym "BOX")))
    `(with-container (,box :row :id ,id)
       (maybe-size-limits ,box ,width ,height ,min-width ,min-height ,max-width ,max-height)
       (setf (box:box-gap ,box) (float ,gap 1f0) (box:box-main-align ,box) ,main-align
             (box:box-cross-align ,box) ,cross-align (box:box-fill ,box) ,fill
             (box:box-flex ,box) (float ,flex 1f0))
       ,@body)))

(defmacro stack ((&key id (flex 0) width height min-width min-height max-width max-height) &body body)
  "Children on top of each other, the later on top."
  (let ((box (gensym "BOX")))
    `(with-container (,box :stack :id ,id)
       (maybe-size-limits ,box ,width ,height ,min-width ,min-height ,max-width ,max-height)
       (setf (box:box-flex ,box) (float ,flex 1f0))
       ,@body)))

(defmacro padding ((&key id all left top right bottom (flex 0) width height min-width min-height max-width max-height) &body body)
  (let ((box (gensym "BOX")) (a (gensym "ALL")))
    `(let ((,a ,all))
       (with-container (,box :padding :id ,id)
         (maybe-size-limits ,box ,width ,height ,min-width ,min-height ,max-width ,max-height)
         (setf (box:box-pad-left ,box) (float (or ,left ,a 0) 1f0)
               (box:box-pad-top ,box) (float (or ,top ,a 0) 1f0)
               (box:box-pad-right ,box) (float (or ,right ,a 0) 1f0)
               (box:box-pad-bottom ,box) (float (or ,bottom ,a 0) 1f0)
               (box:box-flex ,box) (float ,flex 1f0))
         ,@body))))

(defun safe-area-padding (box edges keyboard)
  "Pad BOX in from the EDGES of the window by what the system's parts, and with KEYBOARD the software
keyboard, take of them."
  (let* ((context (ui:ui-context ui:*ui*))
         (safe (and context (core:context-safe-area context))))
    (when context
      (flet ((inset (edge index)
               (if (member edge edges) (aref safe index) 0f0)))
        (setf (box:box-pad-top box) (inset :top 0)
              (box:box-pad-right box) (inset :right 1)
              (box:box-pad-bottom box) (max (inset :bottom 2)
                                            (if keyboard (core:context-keyboard-inset context) 0f0))
              (box:box-pad-left box) (inset :left 3))))))

(defmacro safe-area ((&key id (edges ''(:top :right :bottom :left)) (keyboard t) (flex 0))
                     &body body)
  "One child, kept in from the edges of the window by what a phone's status bar, rounded corners and
home indicator take of them (EDGES, those of :TOP, :RIGHT, :BOTTOM and :LEFT to keep clear of), and,
with KEYBOARD, by the software keyboard at the bottom. At the root of an app it fills the window. On a
desktop, which has none of these, it takes no room."
  (let ((box (gensym "BOX"))
        (root (gensym "ROOT")))
    `(let ((,root (null (ui:ui-parent ui:*ui*))))
       (with-container (,box :padding :id ,id)
         (safe-area-padding ,box ,edges ,keyboard)
         (when ,root
           (fill-window ,box))
         (setf (box:box-flex ,box) (float ,flex 1f0))
         ,@body))))

(defun fill-window (box)
  "Make BOX, at the root, as large as the window."
  (let ((context (ui:ui-context ui:*ui*)))
    (when context
      (setf (box:box-min-w box) (core:context-width context)
            (box:box-min-h box) (core:context-height context)))))

(defun shadows (designator)
  "The shadows DESIGNATOR says, each (x y blur spread color) with the colour packed, in the order they
are drawn. DESIGNATOR is NIL (none), a shadow, (:x :y :blur :spread :color), each optional: moved X
across and Y down, blurred by BLUR points (0 a sharp edge), SPREAD points larger all round (smaller if
less than 0), in COLOR (a colour designator, as THEME-COLOR takes; black a quarter showing if not
given); or a list of shadows, the first drawn first, as a design tool stacks them."
  (labels ((one (plist)
             (unless (and (listp plist) (evenp (length plist)))
               (error "A shadow is (:x :y :blur :spread :color), not ~s." plist))
             (loop :for (key) :on plist :by #'cddr
                   :unless (member key '(:x :y :blur :spread :color))
                     :do (error "A shadow has no ~s: it takes :x, :y, :blur, :spread and :color."
                                key))
             (destructuring-bind (&key (x 0) (y 0) (blur 0) (spread 0) color) plist
               (check-type x real)
               (check-type y real)
               (check-type blur (real 0))
               (check-type spread real)
               (list (float x 1f0) (float y 1f0) (float blur 1f0) (float spread 1f0)
                     (if color (theme:theme-color color) #x00000040)))))
    (cond ((null designator) '())
          ((keywordp (first designator)) (list (one designator)))
          (t (mapcar #'one designator)))))

(defun border-dash (designator)
  "The dash and gap, (dash . gap) in points, of an edge whose :BORDER-DASH is DESIGNATOR: NIL for a
solid edge, a number for dashes that long with gaps as long, or (DASH GAP)."
  (etypecase designator
    (null nil)
    ((real (0)) (cons (float designator 1f0) (float designator 1f0)))
    (cons (destructuring-bind (dash gap) designator
            (check-type dash (real (0)))
            (check-type gap (real 0))
            (cons (float dash 1f0) (float gap 1f0))))))

(defun shadows-hash (shadows)
  "A fixnum for SHADOWS, every number of every one."
  (let ((hash 0))
    (dolist (shadow shadows hash)
      (dolist (number shadow)
        (setf hash (hash:mix hash (hash:hash-of number)))))))

(defmacro panel ((&key id all left top right bottom color (radius 8) (flex 0) border-color (border-width 1) border-dash shadow width height min-width min-height max-width max-height) &body body)
  "A child on a rounded background, with an edge of BORDER-COLOR, BORDER-WIDTH points wide, if given:
dashed if BORDER-DASH is a number (dashes and gaps that long) or (DASH GAP). SHADOW is a soft shadow under it, or several (see SHADOWS): it
reaches past the panel's edges, and is cut only where something it is in cuts what is in it (a
scroll container, a pane)."
  (let ((box (gensym "BOX")) (a (gensym "ALL")))
    `(let ((,a ,all))
       (with-container (,box :panel :id ,id)
         (maybe-size-limits ,box ,width ,height ,min-width ,min-height ,max-width ,max-height)
         (setf (box:box-pad-left ,box) (float (or ,left ,a 0) 1f0)
               (box:box-pad-top ,box) (float (or ,top ,a 0) 1f0)
               (box:box-pad-right ,box) (float (or ,right ,a 0) 1f0)
               (box:box-pad-bottom ,box) (float (or ,bottom ,a 0) 1f0)
               ,@(when color `((box:box-color ,box) (theme:theme-color ,color)))
               ,@(when border-color `((box:box-border-color ,box) (theme:theme-color ,border-color)
                                      (box:box-border-width ,box) (float ,border-width 1f0)))
               ,@(when border-dash `((box:box-border-dash ,box) (border-dash ,border-dash)))
               ,@(when shadow `((box:box-shadows ,box) (shadows ,shadow)))
               (box:box-n1 ,box) (float ,radius 1f0)
               (box:box-flex ,box) (float ,flex 1f0))
         ,@body))))

(defmacro grid ((&key id (columns 1) (gap 0) row-gap (column-widths :equal) (row-heights :auto)
                      (flex 0) width height min-width min-height max-width max-height)
                &body body)
  "Children in COLUMNS columns, filling each row before the next. COLUMN-WIDTHS is :EQUAL, or a
list of numbers, each column's share of the width. ROW-HEIGHTS is :AUTO (each row as tall as its
tallest child), :UNIFORM (every row as tall as the tallest child of all) or a number of points. Each
child is stretched to the cell it is in. GAP is between columns, and ROW-GAP (GAP if not given)
between rows."
  (let ((box (gensym "BOX")) (g (gensym "GAP")))
    `(let ((,g ,gap))
       (with-container (,box :grid :id ,id)
         (set-size-limits ,box ,width ,height ,min-width ,min-height ,max-width ,max-height)
         (setf (box:box-n3 ,box) (max 1 ,columns)
               (box:box-gap ,box) (float ,g 1f0)
               (box:box-n1 ,box) (float (or ,row-gap ,g) 1f0)
               (box:box-data ,box) (cons ,column-widths ,row-heights)
               (box:box-flex ,box) (float ,flex 1f0))
         ,@body))))

(defvar *foreground* nil
  "The colour a label or a paragraph with no :color of its own is drawn in, or NIL for the theme's
text. A pressable that looks like a button makes it the theme's button text, for what is in it.")

(defun set-selected-color (box color)
  "Keep COLOR (a colour, a theme's name for one, or NIL for the theme's selected row) as what BOX, a
pressable, is drawn on while it is a toggle that is on: in its numbers, one more than the colour, so
that 0 is none given."
  (cond (color (setf (aref (box:box-aux-doubles box) 0) (+ 1d0 (theme:theme-color color))))
        ((box:box-aux box) (setf (aref (box:box-aux box) 0) 0d0))))

(defun foreground-on (box)
  "The colour of the words in BOX, a pressable, that are given none: what reads on what it is drawn on,
if that is the theme's selected row or a button's colour, and otherwise what the style says, which is
what it is outside BOX unless the style draws what the words outside could not be read on."
  (let* ((theme theme:*theme*)
         (style (style:find-style (theme:theme-style theme)))
         (aux (box:box-aux box)))
    (cond ((= (box:box-n3 box) 2)
           (if (and aux (plusp (aref aux 0)))
               (style:style-pressable-text style theme *foreground*
                                           :color (round (1- (aref aux 0))) :selected t
                                           :enabled (box:box-enabled box))
               (style:style-button-text style theme)))
          ((/= (box:box-n2 box) 1f0)
           (style:style-pressable-text style theme *foreground*
                                       :color (box:box-color box) :enabled (box:box-enabled box)))
          ((box:box-enabled box) (style:style-button-text style theme))
          (t (theme:theme-dim-text theme)))))

(defun begin-pressable (id tooltip enabled selected look color radius left top right bottom flex)
  "Open the box of a pressable and take the pointer and the keys a button takes. Returns the box,
and true if it was clicked this frame."
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :pressable :id (or id (required-id 'pressable)) :tooltip tooltip))
         (key (box:box-key box))
         (clicked nil))
    (setf (box:box-enabled box) enabled
          (box:box-interactive box) enabled
          (box:box-focusable box) enabled
          (box:box-pad-left box) (float left 1f0)
          (box:box-pad-top box) (float top 1f0)
          (box:box-pad-right box) (float right 1f0)
          (box:box-pad-bottom box) (float bottom 1f0)
          (box:box-color box) (theme:theme-color color)
          (box:box-n1 box) (float radius 1f0)
          ;; 1 for the look of a button, 0 for a plain one.
          (box:box-n2 box) (if (eq look :button) 1f0 0f0)
          ;; 0 a button, 1 a toggle that is off, 2 one that is on.
          (box:box-n3 box) (cond ((eq selected :none) 0) (selected 2) (t 1))
          (box:box-flex box) (float flex 1f0))
    (when enabled
      (when (track-click ui key)
        (setf clicked t))
      (when (= (ui:ui-focus ui) key)
        (dolist (event (ui:plain-keys ui))
          (when (member (core:key-event-logical-key event) '(#\Space #\Return))
            (ui:consume-key ui event)
            (setf clicked t)))))
    (setf (box:box-look box) (look-of ui key enabled))
    (values box clicked)))

(defmacro pressable ((&key id tooltip (enabled t) (selected :none) name (look :plain) color
                        selected-color border-color (border-width 1) border-dash shadow
                        (radius 8) all left top right bottom (gap 0) (flex 0)
                        width height min-width min-height max-width max-height)
                     &body body)
  "A container that is pressed as a button is: what BODY describes, one under another (GAP apart), on
a background that answers the pointer. Returns true on the frame it is clicked (the pointer, or Space
or Return with the keyboard on it). LOOK :BUTTON draws it in the theme's button colours, and what is in
it in the button's text colour; :PLAIN (the default) on COLOR, or the theme's panel colour, a little
darker or lighter under the pointer. SELECTED, if given, makes it a toggle that is on or off: on, it is
drawn on SELECTED-COLOR, or the theme's selected row, with what is in it in the button's text colour. NAME is
what a screen reader calls it; by default the words of what is in it. SHADOW is a soft shadow under it,
or several, and BORDER-DASH dashes its edge, as a panel's."
  (let ((box (gensym "BOX")) (clicked (gensym "CLICKED")) (looks (gensym "LOOK")) (a (gensym "ALL")))
    `(let ((,looks ,look)
           (,a ,all))
       (multiple-value-bind (,box ,clicked)
           (begin-pressable ,id ,tooltip ,enabled ,selected ,looks ,color ,radius
                            (or ,left ,a 0) (or ,top ,a 0) (or ,right ,a 0) (or ,bottom ,a 0)
                            ,flex)
         (unwind-protect
              (progn
                (set-size-limits ,box ,width ,height ,min-width ,min-height ,max-width ,max-height)
                (set-selected-color ,box ,selected-color)
                (setf (box:box-data ,box) ,name
                      (box:box-border-color ,box) (theme:theme-color ,border-color)
                      (box:box-border-width ,box) (float ,border-width 1f0)
                      (box:box-border-dash ,box) (border-dash ,border-dash)
                      (box:box-shadows ,box) (shadows ,shadow))
                (let ((*foreground* (foreground-on ,box)))
                  (column (:gap ,gap :cross-align :stretch)
                    ,@body))
                ,clicked)
           (ui:close-box ui:*ui*))))))

(defun spacer (&key (flex 1))
  "Empty room that takes FLEX shares of the free space of the row or column it is in: in a row, what
is after it goes to the right edge. It holds nothing, so it needs no id, and it is not in the semantic
tree."
  (let ((box (ui:open-box ui:*ui* :spacer)))
    (setf (box:box-flex box) (float flex 1f0))
    (ui:close-box ui:*ui*)
    nil))

(defun divider (&key id (direction :horizontal) (thickness 1) (color :field-border) dash (flex 0))
  "A thin line separating items in a column (:horizontal, stretching across) or row (:vertical,
stretching vertically), dashed if DASH is a number (dashes and gaps that long) or (DASH GAP), as a
panel's :BORDER-DASH: 1 and 2 make it dotted, as a receipt's rules are. Needs no id and is omitted
from the semantic tree."
  (check-type direction (member :horizontal :vertical))
  ;; Checked before the box is opened, so that a wrong one leaves no box open.
  (let* ((color (theme:theme-color color))
         (dash (border-dash dash))
         (box (ui:open-box ui:*ui* :divider :id id)))
    (setf (box:box-n1 box) (float thickness 1f0)
          (box:box-n3 box) (if (eq direction :vertical) 1 0)
          (box:box-color box) color
          (box:box-border-dash box) dash
          (box:box-flex box) (float flex 1f0))
    (ui:close-box ui:*ui*)
    nil))

(defmacro on-change ((place widget-form) &body body)
  "Bind the first two values of WIDGET-FORM (value and changed-p). When changed-p is true, assign
value to PLACE and evaluate BODY. Returns value and changed-p."
  (let ((val (gensym "VALUE")) (changed (gensym "CHANGED")))
    `(multiple-value-bind (,val ,changed) ,widget-form
       (when ,changed
         (setf ,place ,val)
         ,@body)
       (values ,val ,changed))))

(defmacro sync (place widget-form)
  "Update PLACE whenever WIDGET-FORM reports a change (its second return value is true). Returns
value and changed-p."
  `(on-change (,place ,widget-form)))

(defun press-modifiers ()
  "The modifier bitmask held on the most recent pointer press (test with MODIFIER-DOWN-P)."
  (ui:ui-press-modifiers ui:*ui*))

(defmacro sized ((&key id (flex 0) width height min-width min-height max-width max-height) &body body)
  "Constrain a single child to explicit dimensions (WIDTH, HEIGHT, MIN-WIDTH, MIN-HEIGHT, MAX-WIDTH,
MAX-HEIGHT) and optional FLEX share. Clips only if the child overflows."
  (let ((box (gensym "BOX")))
    `(with-container (,box :sized :id ,id)
       (maybe-size-limits ,box ,width ,height ,min-width ,min-height ,max-width ,max-height)
       (setf (box:box-flex ,box) (float ,flex 1f0))
       ,@body)))

(defun build-again ()
  "Have the frame being built built once more before it is shown: for what is drawn early in it but
says what is learned later in it (a header over a pane that says how many things the pane shows).
Only while what was learned has changed, or the frame is built again and again, up to the cap."
  (setf (ui:ui-consumed ui:*ui*) t)
  nil)

(defmacro center ((&key id (flex 0) width height min-width min-height max-width max-height) &body body)
  "The child in the middle of all the room there is."
  (let ((box (gensym "BOX")))
    `(with-container (,box :center :id ,id)
       (maybe-size-limits ,box ,width ,height ,min-width ,min-height ,max-width ,max-height)
       (setf (box:box-flex ,box) (float ,flex 1f0))
       ,@body)))

(defmacro stage ((&key id width height (flex 0)) &body body)
  "An area in which BODY is laid out, one under another, as in a window WIDTH by HEIGHT points,
whatever room the stage is given: given less, it shows what fits and cuts off the rest, which is
there to be moved to by making the room larger; given more, it is no larger. For a designer that
shows a view or an app at the size it is made for, which the person changes, not the window.
The :id is required."
  (let ((box (gensym "BOX")) (w (gensym "WIDTH")) (h (gensym "HEIGHT")))
    `(let ((,w ,width) (,h ,height))
       (unless (and (realp ,w) (plusp ,w) (realp ,h) (plusp ,h))
         (error "A stage needs positive :WIDTH and :HEIGHT, got ~s by ~s." ,w ,h))
       (with-container (,box :stage :id (or ,id (required-id 'stage)))
         (setf (box:box-pref-w ,box) (float ,w 1f0)
               (box:box-pref-h ,box) (float ,h 1f0)
               (box:box-flex ,box) (float ,flex 1f0)
               (box:box-cross-align ,box) :stretch)
         ,@body))))

;;; --- the bar of what scrolls ---
;;;
;;; The bar is not a box: it is drawn by the container, the lazy list or the list box it belongs to,
;;; and a press on that, in the width of the bar, is the bar's. On the thumb, the press takes hold of
;;; it, and the thumb follows the pointer (wherever that goes, out of the window too) until it is let
;;; go; on the track, it moves by a windowful toward the pointer. The press is held under a key of the
;;; bar's own, so that it is not a press on the list. Where the thumb is comes from the style, which
;;; draws it there.

(defstruct (scrollbar-press (:constructor make-scrollbar-press ()))
  ;; How far down the thumb the press took hold of it, or NIL if it was on the track.
  (grab nil :type (or null single-float))
  ;; Where the pointer was when the thumb last moved: it moves only when the pointer does, so that
  ;; the builds of one frame agree.
  (last-y 0f0 :type single-float))

(defun scrollbar-key (box)
  (hash:mix (box:box-key box) (hash:hash-of :scrollbar)))

(defun scrollbar-held-p (ui box)
  "True while the thumb of BOX's scrollbar is held."
  (and (/= (ui:ui-active ui) 0)
       (= (ui:ui-active ui) (scrollbar-key box))
       (let ((press (gethash (ui:ui-active ui) (ui:ui-states ui))))
         (and press (scrollbar-press-grab press) t))))

(defun work-scrollbar (ui box shown-fraction position-fraction context)
  "Take the pointer's input for the scrollbar of BOX, which shows SHOWN-FRACTION of what it holds, at
POSITION-FRACTION of the way down; CONTEXT is as for PAINT-SCROLLBAR. Returns :TO and the fraction of
the way down it was dragged to, or :PAGE and -1 or 1 for a press above or below the thumb, or NIL."
  (let* ((key (scrollbar-key box))
         (held (= (ui:ui-active ui) key))
         (rect (and (or held (and (ui:ui-pressed ui) (= (ui:ui-hot ui) (box:box-key box))))
                    (ui:rect-of ui (box:box-key box)))))
    (when rect
      (let* ((style (style:find-style (theme:theme-style (box:box-theme box))))
             (press (ui:state-of ui key #'make-scrollbar-press))
             (pointer-x (ui:ui-pointer-x ui))
             (pointer-y (ui:ui-pointer-y ui))
             (y (- pointer-y (ui:rect-y rect))))
        (multiple-value-bind (top thumb travel)
            (style:scrollbar-thumb style (ui:rect-h rect) shown-fraction position-fraction context)
          (cond
            ((not held)
             (when (and (< shown-fraction 1f0)
                        ;; A finger scrolls what is in the window, and takes no hold of the bar.
                        (not (ui:ui-touch-p ui))
                        (>= pointer-x (- (+ (ui:rect-x rect) (ui:rect-w rect))
                                         (style:style-metric style :scrollbar-inset))))
               (ui:consume-press ui)
               (setf (ui:ui-active ui) key
                     (scrollbar-press-last-y press) pointer-y
                     (scrollbar-press-grab press) (and (<= top y (+ top thumb)) (- y top)))
               (cond ((< y top) (values :page -1))
                     ((> y (+ top thumb)) (values :page 1)))))
            (t
             (let ((grab (scrollbar-press-grab press)))
               (when (ui:ui-released ui)
                 (ui:consume-release ui)
                 (setf (ui:ui-active ui) 0))
               (when (and grab
                          (plusp travel)
                          (/= pointer-y (scrollbar-press-last-y press))
                          ;; Out of the window, the pointer may be nowhere (a :LEAVE), and back.
                          (not (and (= pointer-x ui:+nowhere+) (= pointer-y ui:+nowhere+))))
                 (setf (scrollbar-press-last-y press) pointer-y
                       (ui:ui-consumed ui) t)
                 (let ((start (- top (* travel position-fraction))))
                   (values :to (max 0f0 (min 1f0 (/ (- y grab start) travel))))))))))))))

;;; --- a scroll container ---
;;;
;;; What is inside is laid out as a column as tall as it wants to be, and the container shows a
;;; window onto it, moved by the wheel and by the bar at its edge. How far down the window is (the
;;; offset, in points) is kept by the container's id, and is part of what decides the layout: the
;;; children are placed above the window by it. The wheel goes first to what is inside (a list inside scrolls its rows), and what is
;;; left of it, while the pointer is over the container or anything in it, moves the window. What
;;; scrolls takes the wheel only if it can move the way the wheel goes: a list at its top leaves a
;;; wheel going up to the container it is in, as does a container at its top to the one it is in.
;;; When the keyboard comes to something inside that is out of the window, the window moves to show it.

(defun wheel-can-move-p (dy offset most)
  "True if a wheel of DY lines can move what is at OFFSET, which goes from 0 to MOST: a positive DY
moves it toward 0, and a negative one toward MOST."
  (or (and (plusp dy) (plusp offset))
      (and (minusp dy) (< offset most))))

(defconstant +ring-reach+ 2f0
  "How far outside a widget the ring round it, when it has the keyboard, is drawn.")

(defstruct (scroll-state (:constructor make-scroll-state ()))
  (offset 0d0 :type double-float)
  ;; From the last layout: how tall what is inside is, and how tall the window onto it.
  (content-height 0d0 :type double-float)
  (viewport-height 0f0 :type single-float)
  ;; The index of the first box inside the container, this build.
  (first-inside 0 :type fixnum)
  ;; The key of what had the keyboard when the container was last described.
  (last-focus 0 :type fixnum)
  ;; True while it follows its end (SCROLL's :follow, and at the end): its layout keeps it there.
  (following nil)
  ;; Whether the last layout kept what is inside out of the room of the bar, and the width it was
  ;; allowed then: while that width is the same, the next layout starts where this one ended, so
  ;; that a scroll lays out once and what is inside keeps the width its text was broken at.
  (bar nil)
  (bar-width -1f0 :type single-float)
  ;; What a finger does to it: the points that show past an end (:IOS), negative past the top; the
  ;; stretch (:ANDROID), a share of the window; and the motion it goes on with, or NIL.
  (over 0f0 :type single-float)
  (stretch 0f0 :type single-float)
  (motion nil)
  ;; How tall the window was when the container was last described: a window made shorter (a
  ;; software keyboard) is moved to keep what has the keyboard in sight.
  (shown-viewport 0f0 :type single-float)
  ;; Pulling down past the top: what to call when the finger lets go far enough, or NIL, and whether
  ;; the app says it is at it.
  (on-refresh nil)
  (refreshing nil))

(defconstant +refresh-pull+ 56f0 "How far past its top a list is pulled to be refreshed, in points.")

(defun scroll-state-pullable-p (state)
  (and (scroll-state-on-refresh state) t))

(defmethod ui:drag-scrolls ((state scroll-state) dy)
  (let ((offset (scroll-state-offset state))
        (most (- (scroll-state-content-height state) (scroll-state-viewport-height state))))
    (when (> most 0d0)
      (if (or (and (plusp dy) (> offset 0d0))
              (and (minusp dy) (< offset most)))
          :can
          :end))))

(defmethod ui:drag-moving-p ((state scroll-state))
  (and (scroll-state-motion state) t))

(defun finger-scroll (ui key state)
  "Move what the scroll container or lazy list KEY shows by what a finger on it has done, or by the
motion it went on with when the finger lifted, asking for frames while it moves. STATE's sizes are
those of the last layout."
  (let ((context (ui:ui-context ui))
        (delta (ui:take-drag-delta ui key))
        (viewport (scroll-state-viewport-height state)))
    (when (or delta (scroll-state-motion state)
              (/= (scroll-state-over state) 0f0) (/= (scroll-state-stretch state) 0f0))
      (let* ((android (and context (eq (core:context-scroll-physics context) :android)))
             (most (max 0d0 (- (scroll-state-content-height state) viewport)))
             (before (scroll-state-offset state))
             (offset (max 0d0 (min before most)))
             (now (core:now-ns)))
        (when delta
          (setf (scroll-state-motion state) nil)
          (unless (zerop delta)
            (let* ((pull (if android
                             (* (scroll-state-stretch state) viewport)
                             (physics:rubber-pull (scroll-state-over state) viewport)))
                   (to (- (+ offset pull) delta))
                   (past (float (- to (max 0d0 (min to most))) 1f0)))
              (setf offset (max 0d0 (min to most)))
              (if android
                  (setf (scroll-state-stretch state) (if (plusp viewport)
                                                         (max -1f0 (min 1f0 (/ past viewport)))
                                                         0f0))
                  (setf (scroll-state-over state) (physics:rubber-band past viewport)))))
          (let ((speed (ui:take-drag-release ui key)))
            (when speed
              ;; Let go of, pulled far enough past its top: the app is told to refresh it.
              (when (and (scroll-state-on-refresh state) (not (scroll-state-refreshing state))
                         (>= (- (if android
                                    (* (scroll-state-stretch state) viewport)
                                    (scroll-state-over state)))
                             +refresh-pull+))
                (when context
                  (core:context-haptic context :light))
                (funcall (scroll-state-on-refresh state))
                (setf (ui:ui-consumed ui) t))
              ;; The offset goes the other way from the finger.
              (let ((velocity (- speed)))
                (setf (scroll-state-motion state)
                      (cond ((/= (scroll-state-over state) 0f0)
                             (physics:over-motion now (scroll-state-over state) velocity))
                            ((/= (scroll-state-stretch state) 0f0)
                             (physics:stretch-motion now (scroll-state-stretch state) 0f0))
                            ((< (abs velocity) physics:+least-fling-speed+) nil)
                            (android (physics:spline-motion now offset velocity))
                            (t (physics:fling-motion now offset velocity)))))))
          (when context
            (core:request-frame context)))
        ;; Left past an end with no finger on it: back it comes.
        (unless (or (scroll-state-motion state) delta)
          (cond ((/= (scroll-state-over state) 0f0)
                 (setf (scroll-state-motion state)
                       (physics:over-motion now (scroll-state-over state) 0f0)))
                ((/= (scroll-state-stretch state) 0f0)
                 (setf (scroll-state-motion state)
                       (physics:stretch-motion now (scroll-state-stretch state) 0f0)))))
        (let ((motion (scroll-state-motion state)))
          (when motion
            (multiple-value-bind (to over stretch next) (physics:motion-at motion now most viewport)
              (when to
                (setf offset to))
              (setf (scroll-state-over state) over
                    (scroll-state-stretch state) stretch
                    (scroll-state-motion state) next))
            (when context
              (core:request-frame context))))
        (setf (scroll-state-offset state) offset)
        (unless (= offset before)
          (setf (scroll-state-following state) nil))))))

(defun stop-scrolling (state)
  "The wheel or the bar moved STATE: whatever a finger left it doing is over."
  (setf (scroll-state-motion state) nil
        (scroll-state-over state) 0f0
        (scroll-state-stretch state) 0f0))

(defun set-refresh (ui state refreshing on-refresh)
  "Note that the scroll container or lazy list whose state is STATE is refreshed by pulling."
  (setf (scroll-state-on-refresh state) on-refresh
        (scroll-state-refreshing state) refreshing)
  ;; What says it is at it turns.
  (when (and refreshing (ui:ui-context ui))
    (core:request-frame (ui:ui-context ui))))

(defun begin-scroll (id height flex &key (gap 0) (cross-align :start) width min-width min-height max-width max-height
                                        refreshing on-refresh)
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :scroll :id (or id (required-id 'scroll))))
         (state (ui:state-of ui (box:box-key box) #'make-scroll-state)))
    (when (or width min-width min-height max-width max-height)
      (set-size-limits box width nil min-width min-height max-width max-height))
    (setf (box:box-interactive box) t
          (box:box-pref-h box) (if height (float height 1f0) 0f0)
          (box:box-flex box) (float flex 1f0)
          (box:box-gap box) (float gap 1f0)
          (box:box-cross-align box) cross-align
          (box:box-data box) state
          (scroll-state-first-inside state) (ui:ui-count ui))
    (set-refresh ui state refreshing on-refresh)
    (finger-scroll ui (box:box-key box) state)
    box))

(defun inside-scroll-p (ui scroll key)
  "True if the box KEY was made inside the scroll container SCROLL this build: after it, and with it
among its parents. (A float that a widget inside opens, a menu, is made after it too, but is in no
container, and is not inside.)"
  (let ((boxes (ui:ui-boxes ui)))
    (loop :for index :from (scroll-state-first-inside (box:box-data scroll)) :below (ui:ui-count ui)
          :for box = (svref boxes index)
            :thereis (and (= (box:box-key box) key)
                          (loop :for parent = (box:box-parent box) :then (box:box-parent parent)
                                :while parent
                                  :thereis (eq parent scroll))))))

(defun end-scroll (box &optional follow)
  "Close the scroll container BOX: the wheel over it and its scrollbar move it, and the keyboard come
to something inside brings that into sight. If FOLLOW, and it is at the end of what it holds, it stays at the
end when more is put there (its layout puts it there)."
  (let* ((ui ui:*ui*)
         (key (box:box-key box))
         (state (box:box-data box))
         (rect (ui:rect-of ui key))
         (offset (scroll-state-offset state))
         (viewport (float (scroll-state-viewport-height state) 1d0))
         (most (max 0d0 (- (scroll-state-content-height state) viewport))))
    (when (and rect (wheel-can-move-p (ui:ui-wheel-dy ui) offset most)
               (or (= (ui:ui-hot ui) key) (inside-scroll-p ui box (ui:ui-hot ui))))
      (multiple-value-bind (dx dy) (ui:consume-wheel ui)
        (declare (ignore dx))
        (unless (zerop dy)
          (stop-scrolling state))
        (decf offset (* dy (float core:+points-per-line+ 1d0)))))
    (when (plusp most)
      (multiple-value-bind (action amount)
          (work-scrollbar ui box (float (/ viewport (scroll-state-content-height state)) 1f0)
                          (float (/ (max 0d0 (min offset most)) most) 1f0) :scroll)
        (when action
          (stop-scrolling state))
        (case action
          (:to (setf offset (* most amount)))
          ;; A line of what was in the window stays in it.
          (:page (incf offset (* amount (max (/ viewport 2)
                                             (- viewport (float core:+points-per-line+ 1d0)))))))))
    (setf (box:box-look box) (if (scrollbar-held-p ui box) 2 0))
    ;; The keyboard came to something inside: show all of it, moving the window as little as can be.
    (let ((focus (ui:ui-focus ui)))
      (when (and rect (/= focus 0)
                 (or (/= focus (scroll-state-last-focus state))
                     (< (scroll-state-viewport-height state) (scroll-state-shown-viewport state)))
                 (inside-scroll-p ui box focus))
        (let ((target (ui:rect-of ui focus)))
          (when target
            (let* ((top (+ (- (ui:rect-y target) (ui:rect-y rect)) offset))
                   (bottom (+ top (ui:rect-h target))))
              ;; With room for its ring: the edge of the window may be where nothing is drawn.
              (cond ((< (- top +ring-reach+) offset) (setf offset (- top +ring-reach+)))
                    ((> (+ bottom +ring-reach+) (+ offset viewport))
                     (setf offset (- (+ bottom +ring-reach+) viewport))))))))
      (setf (scroll-state-last-focus state) focus
            (scroll-state-shown-viewport state) (scroll-state-viewport-height state)))
    (setf offset (max 0d0 (min offset most)))
    (setf (scroll-state-offset state) offset
          (box:box-n1 box) (float offset 1f0)
          ;; Following: at the end (where the wheel left it, or where it was), so that the layout
          ;; keeps it at the end of what is inside now.
          (scroll-state-following state) (and follow (not (scroll-state-motion state))
                                             (>= offset (- most 0.5d0))))
    (ui:close-box ui)
    nil))

(defmacro scroll ((&key id height width min-width min-height max-width max-height
                        (gap 0) (cross-align :start) (flex 0) follow refreshing on-refresh)
                  &body body)
  "What BODY describes, one under another, in a window that the wheel moves up and down. The window
is HEIGHT points tall where the container is not given a height (in a column, which gives only the
room it has), or as tall as what is inside; FLEX gives it a share of a column's free space. GAP and
CROSS-ALIGN lay out the children as in COLUMN. With FOLLOW, the window stays at the end while it is
there, as more is put at the end (a log, a REPL, a chat); the wheel takes it back from the end, and
it follows again once it is at the end again. ON-REFRESH is a function of no arguments that a finger
pulling down past the top calls when it lets go (pull to refresh); while REFRESHING is true, a spinner
shows at the top. The :id is required: the place the window is at is kept by it."
  (let ((box (gensym "BOX")))
    `(let ((,box (begin-scroll ,id ,height ,flex :gap ,gap :cross-align ,cross-align
                                                 :width ,width :min-width ,min-width
                                                 :min-height ,min-height :max-width ,max-width
                                                 :max-height ,max-height
                                                 :refreshing ,refreshing :on-refresh ,on-refresh)))
       (unwind-protect
            (progn ,@body nil)
         (end-scroll ,box ,follow)))))

;;; --- a list that builds only the rows that show ---
;;;
;;; A scroll container whose rows are all ROW-HEIGHT tall, so that which of them show is known before
;;; any is built: only those are described, each in a column of its own placed where its index puts
;;; it, and a list of a million rows costs what the rows in the window do. Its offset, wheel, clipping
;;; and keyboard are the scroll container's (END-SCROLL). The window's height is known from the last
;;; layout; before there is one, HEIGHT (or +LAZY-LIST-HEIGHT+) is taken for it, and if the window
;;; turns out taller, layout asks for another frame.

(defconstant +lazy-list-height+ 400f0
  "How tall a lazy list is when it is given no height and nothing gives it one.")

(defun begin-lazy-list (id count row-height height width flex &key min-width min-height max-width max-height
                                                                     refreshing on-refresh)
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :lazy-list :id (or id (required-id 'lazy-list))))
         (state (ui:state-of ui (box:box-key box) #'make-scroll-state))
         (row-height (float row-height 1f0)))
    (when (or min-width min-height max-width max-height)
      (set-size-limits box nil nil min-width min-height max-width max-height))
    (setf (box:box-interactive box) t
          (box:box-pref-h box) (if height (float height 1f0) 0f0)
          (box:box-pref-w box) (if width (float width 1f0) 0f0)
          (box:box-flex box) (float flex 1f0)
          (box:box-n2 box) row-height
          (box:box-n3 box) count
          (box:box-data box) state
          (scroll-state-content-height state) (* count (float row-height 1d0))
          (scroll-state-first-inside state) (ui:ui-count ui))
    (set-refresh ui state refreshing on-refresh)
    (finger-scroll ui (box:box-key box) state)
    ;; Where the window is, kept inside what there is now (the list may have become shorter).
    (let* ((viewport (float (lazy-list-viewport box state) 1d0))
           (offset (max 0d0 (min (scroll-state-offset state)
                                 (max 0d0 (- (* count (float row-height 1d0)) viewport))))))
      (setf (scroll-state-offset state) offset
            (box:box-n1 box) (float offset 1f0)))
    box))

(defun lazy-list-viewport (box state)
  "How tall the window of the lazy list BOX is: from the last layout, or before there is one, what it
will be given if nothing gives it a height."
  (if (plusp (scroll-state-viewport-height state))
      (scroll-state-viewport-height state)
      (if (plusp (box:box-pref-h box)) (box:box-pref-h box) +lazy-list-height+)))

(defun lazy-list-rows (box items key function)
  "Describe the rows of the lazy list BOX that show: FUNCTION is called with each of those ITEMS, in a
column of its own whose id is what KEY returns for the item (or, with no KEY, its index)."
  (let* ((ui ui:*ui*)
         (state (box:box-data box))
         (row-height (float (box:box-n2 box) 1d0))
         (count (box:box-n3 box))
         (offset (scroll-state-offset state))
         (first (min count (floor offset row-height)))
         (end (min count (ceiling (+ offset (float (lazy-list-viewport box state) 1d0)) row-height))))
    (flet ((row (item index)
             (let ((row (ui:open-box ui :column :id (if key (funcall key item) index))))
               (unwind-protect
                    (progn (setf (box:box-n3 row) index)
                           (funcall function item))
                 (ui:close-box ui)))))
      (etypecase items
        (vector (loop :for index :from first :below end
                      :do (row (aref items index) index)))
        (list (loop :for item :in (nthcdr first items)
                    :for index :from first :below end
                    :do (row item index)))))
    nil))

(defmacro lazy-list ((var items &key id key (row-height 24) height width
                           min-width min-height max-width max-height (flex 0) follow
                           refreshing on-refresh)
                     &body body)
  "A list of ITEMS (a vector, or a list) in a window that the wheel moves up and down, of which only
the rows that show are described: BODY is run for each of them with VAR bound to its item, and what it
describes is the row, ROW-HEIGHT points tall. KEY is a function that gives an item's id, so that what
is kept for a row (a caret, the keyboard) stays with its item when the items are reordered; with no
KEY, a row is known by its index. The window is HEIGHT points tall where nothing gives it a height
(400 if there is no HEIGHT), and FLEX gives it a share of a column's free space; it is WIDTH points
wide, or as wide as it is allowed to be. With FOLLOW, the window stays at the end as items are
appended. REFRESHING and ON-REFRESH are pull to refresh, as for SCROLL. The :id is required."
  (let ((box (gensym "BOX"))
        (list (gensym "ITEMS")))
    `(let* ((,list ,items)
            (,box (begin-lazy-list ,id (length ,list) ,row-height ,height ,width ,flex
                                   :min-width ,min-width :min-height ,min-height
                                   :max-width ,max-width :max-height ,max-height
                                   :refreshing ,refreshing :on-refresh ,on-refresh)))
       (unwind-protect
            (progn (lazy-list-rows ,box ,list ,key (lambda (,var) (declare (ignorable ,var)) ,@body))
                   nil)
         (end-scroll ,box ,follow)))))

;;; --- selecting text with the pointer ---
;;;
;;; A press puts the caret where it is; two in a row select the word under the pointer, three the line
;;; (in a text area, the paragraph between line feeds), and a drag after them goes on by whole words or
;;; lines. What the press chose is kept, so that the drag, which is looked at in the build of the press
;;; as well and in the builds after it, makes the same selection each time from it.

(defstruct (text-press (:constructor nil))
  ;; :char, :word or :line: what the last press selects by, from how many presses it was.
  (unit :char)
  ;; The word or line the press chose.
  (from 0 :type fixnum)
  (to 0 :type fixnum)
  ;; While a finger's knobs and bar are up, where it was pressed, (x . y); and while a knob is
  ;; dragged, (dx dy fixed-end).
  (controls nil)
  (grab nil)
  ;; True while the text takes a long press: it can be selected.
  (selects nil))

(defun index-at (context font string x)
  "Two values: the place between characters of STRING nearest X, and the character X is over."
  (let* ((index (core:context-index-at-x context font string x)))
    (values index
            (if (and (plusp index) (< x (core:context-caret-x context font string index)))
                (1- index)
                index))))

(defun press-text (press state index character clicks)
  "The text STATE after a press at INDEX (over CHARACTER), which was the press CLICKS in a row."
  (let ((unit (case clicks (1 :char) (2 :word) (t :line))))
    (setf (text-press-unit press) unit)
    (if (eq unit :char)
        (core:text-place-caret state index)
        (multiple-value-bind (from to) (text-edit:unit-range (core:text-state-string state) character unit)
          (setf (text-press-from press) from
                (text-press-to press) to)
          (text-edit:text-select-units state character unit from to)))))

(defun drag-text (press state index character &optional upstream)
  "The text STATE with the button still down after a press, and the pointer at INDEX (over
CHARACTER): the selection goes from the press to there, by what the press selected by. UPSTREAM is
TEXT-PLACE-CARET's; the frame that takes a press looks at the button still down, so it says it for
the press as well."
  (if (eq (text-press-unit press) :char)
      (core:text-place-caret state index :extend t :upstream upstream)
      (text-edit:text-select-units state character (text-press-unit press)
                                   (text-press-from press) (text-press-to press))))

(defun touch-selected (ui press text)
  "Note, after a press by UI's pointer that made the text-state TEXT of the widget whose state is
PRESS, whether a finger selected something: what a finger uses on a selection shows for it."
  (setf (text-press-controls press)
        (and (ui:ui-touch-p ui)
             (core:text-state-selection-p text)
             (cons (ui:ui-pointer-x ui) (ui:ui-pointer-y ui)))))

(defgeneric selection-controls (ui key selection index-at)
  (:documentation "What a finger uses on the text of the box KEY, whose SELECTION it is (see the
edit bar, which is described after the widgets)."))

;;; --- text ---

;;; Text that is not edited can be selected and copied when the app says so (:SELECTABLE): a press
;;; gives it the keyboard, the pointer selects in it as in a text field, and Command-A and Command-C
;;; select all of it and copy. It is not in the order Tab goes round, and the selection shows only
;;; while it has the keyboard.

(defstruct (selection-state (:include text-press) (:constructor make-selection-state ()))
  (state (core:make-text-state "") :type core:text-state))

(defun text-font (ui box)
  "The font BOX's text is drawn in, in UI's context."
  (let ((context (ui:ui-context ui)))
    (and context (ui-font context box))))

(defun select-text (ui box selection index-at)
  "Let the pointer select in the text of BOX, whose SELECTION it is, and Command-A and Command-C
select all of it and copy. INDEX-AT is called with the pointer's x and y and gives the place in the
text nearest them and the character they are over."
  (let ((key (box:box-key box))
        (text (box:box-text box)))
    (unless (string= (core:text-state-string (selection-state-state selection)) text)
      (setf (selection-state-state selection) (core:make-text-state text :caret 0)))
    (setf (box:box-interactive box) t
          (box:box-n2 box) 1f0
          (box:box-data box) selection
          (text-press-selects selection) t)
    (ui:want-cursor ui key :text)
    (let ((x (ui:ui-pointer-x ui)) (y (ui:ui-pointer-y ui)))
      (when (and (= (ui:ui-hot ui) key) (ui:ui-pressed ui))
        (ui:consume-press ui)
        (ui:focus-by-click ui key)
        (setf (ui:ui-active ui) key)
        (multiple-value-bind (index character) (funcall index-at x y)
          (setf (selection-state-state selection)
                (press-text selection (selection-state-state selection) index character
                            (ui:ui-click-count ui))))
        (touch-selected ui selection (selection-state-state selection)))
      (when (and (= (ui:ui-active ui) key) (ui:ui-down ui))
        (multiple-value-bind (index character) (funcall index-at x y)
          (setf (selection-state-state selection)
                (drag-text selection (selection-state-state selection) index character))))
      (when (and (= (ui:ui-active ui) key) (ui:ui-released ui))
        (ui:consume-release ui)
        (setf (ui:ui-active ui) 0)))
    (when (= (ui:ui-focus ui) key)
      (dolist (event (copy-list (ui:ui-keys ui)))
        (let ((character (core:key-event-logical-key event)))
          (cond ((eq (core:clipboard-key event) :copy)
                 (ui:consume-key ui event)
                 (let ((state (selection-state-state selection)))
                   (when (core:text-state-selection-p state)
                     (core:context-set-clipboard-text (ui:ui-context ui)
                                                      (core:text-state-selected-string state)))))
                ((and (eq (core:key-event-kind event) :down)
                      (characterp character)
                      (eql (core:key-event-modifiers event) core:+modifier-shortcut+)
                      (char-equal character #\a))
                 (ui:consume-key ui event)
                 (setf (selection-state-state selection)
                       (core:text-select-all (selection-state-state selection))))))))
    (when (or (ui:ui-touch-p ui) (text-press-controls selection))
      (selection-controls ui key selection index-at))
    (setf (box:box-look box) (look-of ui key t))))

(defun text-face (font size weight role)
  "The face of a label or a paragraph whose :FONT is FONT, with SIZE and WEIGHT, if given, in place of
its own."
  (theme:face-variant (widget-face font role) size weight))

(defun label (text &key (id (required-id 'label)) tooltip size color (flex 0) live selectable
                     weight font turn)
  "A line of TEXT in FONT (a family's name, a role such as :heading, or a TYPEFACE: the theme's body
font if not given), with SIZE (points) and WEIGHT (1 to 1000, or a name such as :bold or :medium) in
place of the font's if given. A LIVE label is read out by a screen reader whenever its text changes, wherever the
reader is: for a result, a count or a status that a person should hear without going to look for it.
A SELECTABLE label's text can be selected with the pointer and copied. TURN :UP turns the label a
quarter to the left, so that it reads upwards, and :DOWN a quarter to the right, so that it reads
downwards: it is then as wide as a line is tall and as tall as its text is long. A turned label
cannot be selectable."
  (check-type turn (member nil :up :down))
  (when (and turn selectable)
    (error "A turned label cannot be selectable."))
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :label :id id :tooltip tooltip)))
    (setf (box:box-text box) text
          (box:box-n1 box) (case turn (:up 1f0) (:down 2f0) (t 0f0))
          (box:box-font box) (text-face font size weight :body)
          (box:box-color box) (or (theme:theme-color color) *foreground*)
          (box:box-flex box) (float flex 1f0)
          (box:box-n3 box) (if live 1 0))
    (when selectable
      (select-text ui box (ui:state-of ui (box:box-key box) #'make-selection-state)
                   (lambda (x y)
                     (declare (ignore y))
                     (let ((rect (ui:rect-of ui (box:box-key box)))
                           (font (text-font ui box)))
                       (if (and rect font)
                           (index-at (ui:ui-context ui) font text (- x (ui:rect-x rect)))
                           (values 0 0))))))
    (ui:close-box ui)
    nil))

;;; A paragraph is text broken into lines to the width it is given, so its height depends on
;;; its width: layout works the lines out (they go in a state kept by the box's key, which is
;;; there when layout is skipped for a frame that is the same) and painting draws them.

(defstruct (paragraph-state (:include selection-state) (:constructor make-paragraph-state ()))
  (text "" :type string)
  (wrapped-at -1f0 :type single-float)
  (lines '() :type list)
  (line-strings #() :type simple-vector)
  (widest 0f0 :type single-float)
  ;; The theme whose font the lines were made with, and the font.
  (theme-id 0 :type fixnum)
  (font nil)
  (generation 0 :type fixnum))

(defun set-paragraph-lines (state text wrapped-at lines &optional (widest 0f0))
  "Note the LINES that TEXT breaks into at WRAPPED-AT; a new generation says that the lines
are not the ones that were drawn before."
  (let* ((count (length lines))
         (strings (make-array count)))
    (loop :for (start end) :in lines
          :for i :from 0
          :do (setf (svref strings i) (subseq text start end)))
    (setf (paragraph-state-text state) text
          (paragraph-state-wrapped-at state) wrapped-at
          (paragraph-state-lines state) lines
          (paragraph-state-line-strings state) strings
          (paragraph-state-widest state) (float widest 1f0)
          (paragraph-state-theme-id state) (theme:theme-id theme:*theme*)))
  (incf (paragraph-state-generation state))
  state)

(defun paragraph-index-at (ui box state x y)
  "The place in the text of the paragraph BOX (with STATE) nearest X, Y, and the character there, by
the lines it was drawn in."
  (let ((rect (ui:rect-of ui (box:box-key box)))
        (font (text-font ui box))
        (lines (paragraph-state-lines state))
        (text (paragraph-state-text state)))
    (if (not (and rect font lines))
        (values 0 0)
        (let ((step (text-metrics (ui:ui-context ui) (ui-face box))))
          (let* ((row (max 0 (min (1- (length lines))
                                  (floor (- y (ui:rect-y rect)) step))))
                 (line (nth row lines)))
            (destructuring-bind (start end) line
              ;; Not after the line feed that ends a line: that is the start of the next.
              (when (and (> end start) (char= (char text (1- end)) #\Linefeed))
                (decf end))
              (multiple-value-bind (index character)
                  (index-at (ui:ui-context ui) font (subseq text start end) (- x (ui:rect-x rect)))
                (values (+ start index) (+ start character)))))))))

(defun paragraph (text &key (id (required-id 'paragraph)) tooltip size color (flex 0) live
                         selectable weight font)
  "TEXT broken into lines to the width it is given, the lines as far apart as FONT's line height (or
its ascent and descent). LIVE, SELECTABLE, SIZE, WEIGHT and FONT are as for a label."
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :paragraph :id id :tooltip tooltip))
         (state (ui:state-of ui (box:box-key box) #'make-paragraph-state)))
    (setf (box:box-text box) text
          (box:box-font box) (text-face font size weight :body)
          (box:box-color box) (or (theme:theme-color color) *foreground*)
          (box:box-flex box) (float flex 1f0)
          (box:box-n3 box) (if live 1 0)
          (box:box-data box) state)
    (setf (text-press-selects state) nil)
    (when selectable
      (select-text ui box state (lambda (x y) (paragraph-index-at ui box state x y))))
    (ui:close-box ui)
    nil))

(defun progress (fraction &key (id (required-id 'progress)) tooltip labelled-by (width 200) (flex 0))
  "A bar that is FRACTION (0 to 1) full."
  (let ((box (ui:open-box ui:*ui* :progress :id id :tooltip tooltip :labelled-by labelled-by)))
    (setf (box:box-n1 box) (float (max 0 (min 1 fraction)) 1f0)
          (box:box-pref-w box) (float width 1f0)
          (box:box-flex box) (float flex 1f0))
    (ui:close-box ui:*ui*)
    nil))

;;; --- an image ---

(defun image (source &key (id (required-id 'image)) label tooltip width height tint (opacity 1)
                          (flex 0))
  "SOURCE, an image from MAKE-IMAGE or LOAD-IMAGE, at its own size in points, or WIDTH by HEIGHT;
given only one of them, the other keeps its shape. With TINT (a colour, a theme's name for one, or
:FOREGROUND, the color that a label there would have) it is drawn as an icon is: its own colours are not used, and the tint covers it as much as its
alpha does, so that it can follow the theme. Without, it is drawn as it is, OPACITY (0 to 1)
opaque. A screen reader reads it by its LABEL; one without a label is taken to be decoration, and
is not read."
  (unless (core:image-p source)
    (error "An image widget draws an image from MAKE-IMAGE or LOAD-IMAGE, not ~s." source))
  (check-type opacity (real 0 1))
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :image :id id :tooltip tooltip))
         (natural-w (float (core:image-width source) 1f0))
         (natural-h (float (core:image-height source) 1f0))
         (w (cond (width (float width 1f0))
                  (height (* (float height 1f0) (/ natural-w natural-h)))
                  (t natural-w)))
         (h (cond (height (float height 1f0))
                  (width (* (float width 1f0) (/ natural-h natural-w)))
                  (t natural-h))))
    (setf (box:box-data box) source
          (box:box-text box) (or label "")
          (box:box-pref-w box) w
          (box:box-pref-h box) h
          (box:box-color box) (if (eq tint :foreground)
                                  (or *foreground* (theme:theme-text theme:*theme*))
                                  (theme:theme-color tint))
          (box:box-n1 box) (float opacity 1f0)
          (box:box-flex box) (float flex 1f0))
    (ui:close-box ui)
    nil))

;;; --- a button ---

(defun button (text &key (id (required-id 'button)) tooltip (enabled t) (flex 0) font
                      (style :primary) icon)
  "A button. Returns true when it is clicked: the primary button went down and up over it,
or the space bar or Return was pressed with the keyboard on it. STYLE is :PRIMARY (filled with the
theme's button colour, the default), :SECONDARY (panel fill with a border), or :PLAIN (transparent
until hovered or pressed). ICON is an optional IMAGE drawn before TEXT and tinted with the button's
foreground colour."
  (check-type style (member :primary :secondary :plain))
  (when icon (check-type icon core:image))
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :button :id id :tooltip tooltip))
         (key (box:box-key box))
         (clicked nil))
    (setf (box:box-font box) (widget-face font :button)
          (box:box-text box) text
          (box:box-enabled box) enabled
          (box:box-interactive box) enabled
          (box:box-focusable box) enabled
          (box:box-flex box) (float flex 1f0)
          (box:box-n3 box) (ecase style (:primary 0) (:secondary 1) (:plain 2))
          (box:box-data box) icon)
    (when enabled
      (when (track-click ui key)
        (setf clicked t))
      (when (= (ui:ui-focus ui) key)
        (dolist (event (ui:plain-keys ui))
          (when (member (core:key-event-logical-key event) '(#\Space #\Return))
            (ui:consume-key ui event)
            (setf clicked t)))))
    (setf (box:box-look box) (look-of ui key enabled))
    (ui:close-box ui)
    clicked))

;;; --- a slider ---

;;; A press and a key are taken once, but a drag is where the pointer is, and it is there in every
;;; build of the frame and in the frames after it until the pointer moves. A slider slides only when
;;; the pointer is somewhere it has not slid to: the value the app keeps from a slide (rounded to a
;;; whole number, say) is the value it shows, rather than a slide again to where it was before.

(defstruct (slider-state (:constructor make-slider-state ()))
  ;; Where the pointer was when the slider last slid; NIL from a press until it slides.
  (slid-x nil :type (or null single-float)))

(defun slider (value minimum maximum
               &key (id (required-id 'slider)) tooltip labelled-by (width 200) (enabled t) (flex 0)
                 (style :default) step)
  "A slider showing VALUE between MINIMUM and MAXIMUM. Returns the value now and whether the
person changed it this frame. Its STYLE is :DEFAULT, a rounded track filled to a round thumb, or
:LINE, a hairline drawn over in the text's colour to a thin upright bar. When STEP is given (a
positive number), dragging and arrow keys snap to multiples of STEP from MINIMUM; when MINIMUM,
MAXIMUM and STEP are integers, the returned value is an integer."
  (check-type style (member :default :line))
  (when step
    (unless (and (realp step) (plusp step))
      (error "A slider's :STEP must be a positive number, not ~s." step)))
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :slider :id id :tooltip tooltip :labelled-by labelled-by))
         (key (box:box-key box))
         (state (ui:state-of ui key #'make-slider-state))
         (min-d (float minimum 1d0))
         (max-d (float maximum 1d0))
         (step-d (and step (float step 1d0)))
         (integer-mode (and step (integerp minimum) (integerp maximum) (integerp step)))
         (new (float value 1d0))
         (range (- max-d min-d)))
    (flet ((snap (v)
             (let ((clamped (max min-d (min max-d v))))
               (if step-d
                   (max min-d (min max-d (+ min-d (* (round (- clamped min-d) step-d) step-d))))
                   clamped)))
           (slide-to (x)
             (let ((rect (ui:rect-of ui key)))
               (when rect
                 (let ((travel (max 1f0 (- (ui:rect-w rect) style:+thumb-size+))))
                   (setf new (+ min-d
                                (* (max 0d0 (min 1d0 (/ (- x (ui:rect-x rect) (/ style:+thumb-size+ 2))
                                                        travel)))
                                   range))))))))
      (setf (box:box-enabled box) enabled
            (box:box-interactive box) enabled
            (box:box-focusable box) enabled
            (box:box-pref-w box) (float width 1f0)
            (box:box-flex box) (float flex 1f0)
            (box:box-n2 box) (if (eq style :line) 1f0 0f0))
      (when enabled
        (when (and (= (ui:ui-hot ui) key) (ui:ui-pressed ui))
          (ui:consume-press ui)
          (ui:focus-by-click ui key)
          (setf (ui:ui-active ui) key
                (slider-state-slid-x state) nil))
        (when (= (ui:ui-active ui) key)
          (let ((x (ui:ui-pointer-x ui)))
            (when (and (ui:ui-down ui) (not (eql x (slider-state-slid-x state))))
              (setf (slider-state-slid-x state) x)
              (slide-to x)))
          (when (ui:ui-released ui)
            (ui:consume-release ui)
            (setf (ui:ui-active ui) 0)))
        (when (= (ui:ui-focus ui) key)
          (dolist (event (ui:plain-keys ui))
            (let* ((k (core:key-event-logical-key event))
                   (delta (or step-d (/ range 20)))
                   (page (max delta (/ range 5)))
                   (moved (cond ((or (eql k core:+key-left+) (eql k core:+key-down+)) (- new delta))
                                ((or (eql k core:+key-right+) (eql k core:+key-up+)) (+ new delta))
                                ((eql k core:+key-page-down+) (- new page))
                                ((eql k core:+key-page-up+) (+ new page))
                                ((eql k core:+key-home+) min-d)
                                ((eql k core:+key-end+) max-d))))
              (when moved
                (ui:consume-key ui event)
                (setf new (snap moved)))))))
      (setf new (snap new))
      ;; A new value may change what the application shows before the slider.
      (let ((changed (/= new (float value 1d0))))
        (when changed
          (setf (ui:ui-consumed ui) t))
        (setf (box:box-n1 box) (if (plusp range)
                                   (float (/ (- new min-d) range) 1f0)
                                   0f0)
              (box:box-look box) (look-of ui key enabled))
        (let ((aux (box:box-aux-doubles box)))
          (setf (aref aux 0) new
                (aref aux 1) min-d
                (aref aux 2) max-d))
        (ui:close-box ui)
        (values (if integer-mode (round new) new) changed)))))

;;; --- a choice between options ---

(defstruct (choice-state (:constructor make-choice-state ()))
  ;; Where each option is in the box, from layout: across, down, how wide, and how tall each is.
  (lefts #() :type simple-vector)
  (tops #() :type simple-vector)
  (widths #() :type simple-vector)
  (option-height 0f0 :type single-float)
  ;; A tab bar's badges, each a string or NIL, beside its titles.
  (badges '() :type list))

(defun resolve-option-labels (options label)
  (if label
      (mapcar label options)
      options))

(defun tabs (titles selected &key (id (required-id 'tabs)) tooltip labelled-by (enabled t) (flex 0)
                                  font (rule t) key label test)
  "A tab bar of TITLES (strings, or arbitrary items with :KEY / :LABEL), the SELECTED one (an index,
or a key value when :KEY is given) marked: a CHOICE drawn as tabs, which the app follows by drawing
the page of the tab chosen. RULE NIL leaves out the hairline along the bar's bottom, so that only
the chosen tab is marked. Returns the index (or key) now and whether the person changed it this frame."
  (choice titles selected :id id :tooltip tooltip :labelled-by labelled-by :enabled enabled
                          :flex flex :style :tabs :font font :rule rule
                          :key key :label label :test test))

(defun choice (options selected
               &key (id (required-id 'choice)) tooltip labelled-by (direction :horizontal) (enabled t)
                 (flex 0) (style :radio) font (rule t) key label test)
  "A choice among OPTIONS (strings, or arbitrary items with :KEY / :LABEL), each with a round button,
with the SELECTED one (an index, or a key value when :KEY is given) marked: side by side, or with
DIRECTION :vertical one under another (radio buttons, as a Mac lays them out). STYLE :SEGMENTED draws
them as one control of joined segments, the chosen one filled, as a Mac segmented control is (side by
side, whatever DIRECTION says): for a switch between views. STYLE :TABS draws them as the tabs of a
tab bar, the chosen one marked under its words (TABS), over a hairline along the bar unless RULE is
NIL. Returns the index (or key when :KEY is given) now and whether the person changed it this frame."
  (check-type direction (member :horizontal :vertical))
  (check-type style (member :radio :segmented :tabs))
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :choice :id id :tooltip tooltip :labelled-by labelled-by))
         (*face* (setf (box:box-font box) (widget-face font (if (eq style :radio) :body :button))))
         (box-key (box:box-key box))
         (state (ui:state-of ui box-key #'make-choice-state))
         (labels (resolve-option-labels options label))
         (selected-index (if key (or (position selected options :key key :test (or test #'equal)) 0) selected))
         (new selected-index))
    (setf (box:box-enabled box) enabled
          (box:box-interactive box) enabled
          (box:box-focusable box) enabled
          (box:box-data box) (cons labels state)
          ;; Which way the options go, which decides the layout; :SEGMENTED for joined segments.
          (box:box-main-align box) (if (eq style :radio) direction style)
          ;; 1 for tabs with no hairline under them.
          (box:box-n2 box) (if rule 0f0 1f0)
          (box:box-flex box) (float flex 1f0))
    (when enabled
      (when (track-click ui box-key)
        (let ((rect (ui:rect-of ui box-key))
              (lefts (choice-state-lefts state))
              (tops (choice-state-tops state))
              (widths (choice-state-widths state))
              (height (choice-state-option-height state)))
          (when rect
            (dotimes (i (length lefts))
              (let ((left (+ (ui:rect-x rect) (svref lefts i)))
                    (top (+ (ui:rect-y rect) (svref tops i))))
                (when (and (<= left (ui:ui-pointer-x ui) (+ left (svref widths i)))
                           (<= top (ui:ui-pointer-y ui) (+ top height)))
                  (setf new i)
                  (return)))))))
      (when (= (ui:ui-focus ui) box-key)
        (dolist (event (ui:plain-keys ui))
          (let ((k (core:key-event-logical-key event))
                (count (length labels)))
            (cond ((and (or (eql k core:+key-left+) (eql k core:+key-up+)) (plusp new))
                   (ui:consume-key ui event) (decf new))
                  ((and (or (eql k core:+key-right+) (eql k core:+key-down+)) (< new (1- count)))
                   (ui:consume-key ui event) (incf new)))))))
    (setf (box:box-n3 box) new
          (box:box-look box) (look-of ui box-key enabled))
    (ui:close-box ui)
    (let ((changed (/= new selected-index)))
      (values (if key
                  (if (< new (length options)) (funcall key (nth new options)) selected)
                  new)
              changed))))

;;; --- a box or switch that is on or off, with a label ---

(defun toggle-control (kind label checked id tooltip labelled-by enabled flex font &optional (style 0f0))
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui kind :id id :tooltip tooltip :labelled-by labelled-by))
         (*face* (setf (box:box-font box) (widget-face font :body)))
         (key (box:box-key box))
         (new (and checked t)))
    (setf (box:box-text box) label
          (box:box-enabled box) enabled
          (box:box-interactive box) enabled
          (box:box-focusable box) enabled
          (box:box-flex box) (float flex 1f0))
    (when enabled
      (when (track-click ui key)
        (setf new (not new)))
      (when (= (ui:ui-focus ui) key)
        (dolist (event (ui:plain-keys ui))
          (when (eql (core:key-event-logical-key event) #\Space)
            (ui:consume-key ui event)
            (setf new (not new))))))
    (setf (box:box-n3 box) (if new 1 0)
          (box:box-n2 box) style
          (box:box-look box) (look-of ui key enabled))
    (ui:close-box ui)
    (values new (not (eq new (and checked t))))))

(defun checkbox (label checked &key (id (required-id 'checkbox)) tooltip labelled-by (enabled t) (flex 0)
                                    font (style :box))
  "A box with LABEL beside it, CHECKED or not (what the application holds). Returns the state now
and whether the person changed it this frame: the primary button went down and up over the box or
the label, or the space bar was pressed with the keyboard on it. With LABEL \"\" and LABELLED-BY,
the box alone, named by a label elsewhere (as in a table of settings). STYLE :BOX (the default)
marks a checked box with a square inside it; :TICK fills a checked box with the theme's accent and
puts a tick in it in the button's text colour, as a web page's or a Mac's check box is."
  (check-type style (member :box :tick))
  (toggle-control :checkbox label checked id tooltip labelled-by enabled flex font
                  (if (eq style :tick) 1f0 0f0)))

(defun switch (label on &key (id (required-id 'switch)) tooltip labelled-by (enabled t) (flex 0) font)
  "A switch with LABEL beside it, ON or off (what the application holds): a check box that looks
like a light switch, for a setting that takes effect at once. Returns the state now and whether the
person changed it this frame: the primary button went down and up over it, or the space bar was
pressed with the keyboard on it. With LABEL \"\" and LABELLED-BY, the switch alone, named by a
label elsewhere."
  (toggle-control :switch label on id tooltip labelled-by enabled flex font))

;;; --- something going on whose end is not known ---
(defconstant +spinner-steps+ 8 "How many dots go round a spinner.")

(defun spinner (&key (id (required-id 'spinner)) tooltip labelled-by (size 18) (flex 0))
  "A ring of dots that goes round while it is shown, for work whose end is not known (for work whose
end is known, a progress bar). It asks for the frames it needs to move, about ten a second: an app
with a spinner showing is not at rest."
  (let ((box (ui:open-box ui:*ui* :spinner :id id :tooltip tooltip :labelled-by labelled-by)))
    (setf (box:box-pref-w box) (float size 1f0)
          (box:box-pref-h box) (float size 1f0)
          ;; The step the ring is at, from the time of the frame.
          (box:box-n3 box) (mod (floor (core:now-ns) 100000000) +spinner-steps+)
          (box:box-flex box) (float flex 1f0))
    (core:request-frame (ui:ui-context ui:*ui*))
    (ui:close-box ui:*ui*)
    nil))

;;; --- finding a row by typing it ---

(defstruct (typing (:constructor make-typing ()))
  ;; What has been typed to find a row by its first letters, and when, in internal time.
  (text "" :type string)
  (at 0 :type integer))

(defun typed-letter (event)
  "The character the key EVENT types to find a row by, or NIL: one that types, with no command's
modifier (on a Mac it may be with Option)."
  (let ((k (core:key-event-logical-key event)))
    (and (characterp k)
         (graphic-char-p k)
         (char/= k #\Space)
         ;; Not an arrow or another key with no character of its own.
         (not (<= #xE000 (char-code k) #xF8FF))
         (not (core:command-modifiers-p (core:key-event-modifiers event)))
         k)))

(defun find-typed (typing character labels current)
  "The place among LABELS (strings; anything else is passed over) of the row that CHARACTER, typed
after what TYPING holds, finds, or NIL, with CURRENT the row the keyboard is on (or -1). The next
letter typed within a second adds to the first ones. A letter on its own, or the same one again, goes
on to the next row that begins with it, round."
  (let ((now (get-internal-real-time)))
    (when (> (- now (typing-at typing)) internal-time-units-per-second)
      (setf (typing-text typing) ""))
    (setf (typing-text typing) (concatenate 'string (typing-text typing) (string character))
          (typing-at typing) now))
  (let* ((labels (coerce labels 'vector))
         (count (length labels))
         (typed (typing-text typing)))
    (flet ((search-from (start prefix)
             (dotimes (i count)
               (let* ((place (mod (+ start i) count))
                      (label (svref labels place)))
                 (when (and (stringp label)
                            (>= (length label) (length prefix))
                            (string-equal prefix label :end2 (length prefix)))
                   (return place))))))
      (cond ((zerop count) nil)
            ((= (length typed) 1) (search-from (1+ current) typed))
            ((search-from (max current 0) typed))
            ((every (lambda (other) (char-equal other (char typed 0))) typed)
             (search-from (1+ current) (subseq typed 0 1)))))))

;;; --- a list to pick from ---

(defstruct (list-state (:constructor make-list-state ()))
  (top 0 :type fixnum)
  (remainder 0f0 :type single-float)
  ;; How many rows it can go down, and how tall a row is, for a finger.
  (most 0 :type fixnum)
  (row-height 1f0 :type single-float)
  ;; The index the app last gave as the selected one, or :NONE before the first frame.
  (given :none)
  (typing (make-typing) :read-only t))

(defmethod ui:drag-scrolls ((state list-state) dy)
  (let ((top (list-state-top state))
        (most (list-state-most state)))
    (when (plusp most)
      (if (or (and (plusp dy) (plusp top))
              (and (minusp dy) (< top most)))
          :can
          :end))))

(defmethod ui:drag-wheel-lines ((state list-state) dy)
  (/ dy (list-state-row-height state)))

(defun list-box (items selected
                 &key (id (required-id 'list-box)) tooltip labelled-by
                   (rows 8) (width 200) (enabled t) (flex 0) font key label test)
  "A list of ITEMS (strings, or arbitrary items with :KEY / :LABEL), showing ROWS at a time, with
the SELECTED one (an index, a key value when :KEY is given, or NIL) marked. Returns the index (or
key when :KEY is given) now and whether the person changed it this frame."
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :list-box :id id :tooltip tooltip :labelled-by labelled-by))
         (*face* (setf (box:box-font box) (widget-face font :body)))
         (box-key (box:box-key box))
         (state (ui:state-of ui box-key #'make-list-state))
         (labels (resolve-option-labels items label))
         (count (length labels))
         (selected-index (if (and key selected)
                             (position selected items :key key :test (or test #'equal))
                             (if key nil selected)))
         (new selected-index))
    (labels ((reveal (index)
               ;; Scroll as little as shows the row INDEX.
               (cond ((< index (list-state-top state)) (setf (list-state-top state) index))
                     ((>= index (+ (list-state-top state) rows))
                      (setf (list-state-top state) (1+ (- index rows))))))
             (pick (index)
               (when (and (<= 0 index) (< index count))
                 (setf new index)
                 (reveal index))))
      ;; A selected row the app gives, on the first frame or changed since, is scrolled into
      ;; view; one that stays the same is left where the wheel put it.
      (unless (eql selected-index (list-state-given state))
        (setf (list-state-given state) selected-index)
        (when (and selected-index (< -1 selected-index count))
          (reveal selected-index)))
      (setf (box:box-enabled box) enabled
            (box:box-interactive box) enabled
            (box:box-focusable box) enabled
            (box:box-pref-w box) (float width 1f0)
            (box:box-n3 box) rows
            (box:box-flex box) (float flex 1f0)
            (list-state-most state) (max 0 (- count rows))
            (list-state-row-height state) (float (theme:theme-row-height theme:*theme*) 1f0))
      (when enabled
        ;; Its bar first: a press there is not one on a row.
        (let ((most (- count rows)))
          (when (plusp most)
            (multiple-value-bind (action amount)
                (work-scrollbar ui box (/ (float rows 1f0) count)
                                (/ (float (max 0 (min most (list-state-top state))) 1f0) most)
                                :list-box)
              (case action
                (:to (setf (list-state-top state) (round (* most amount))))
                (:page (incf (list-state-top state) (* amount (max 1 (1- rows)))))))))
        (let ((rect (ui:rect-of ui box-key)))
          (when (and (= (ui:ui-hot ui) box-key) (ui:ui-pressed ui))
            (ui:consume-press ui)
            (ui:focus-by-click ui box-key)
            (setf (ui:ui-active ui) box-key)
            (when rect
              (let ((index (+ (list-state-top state)
                              (floor (- (ui:ui-pointer-y ui) (ui:rect-y rect) 1) (theme:theme-row-height theme:*theme*)))))
                (when (and (< index count) (not (eql index selected-index)))
                  (pick index)))))
          (when (and (= (ui:ui-active ui) box-key) (ui:ui-released ui))
            (ui:consume-release ui)
            (setf (ui:ui-active ui) 0)))
        ;; The wheel moves the rows if they can go its way, and is otherwise left for what the list
        ;; is in.
        (when (and (= (ui:ui-hot ui) box-key)
                   (wheel-can-move-p (ui:ui-wheel-dy ui) (list-state-top state) (max 0 (- count rows))))
          (multiple-value-bind (dx dy) (ui:consume-wheel ui)
            (declare (ignore dx))
            (let* ((amount (+ (list-state-remainder state) (- dy)))
                   (whole (truncate amount))
                   (most (max 0 (- count rows)))
                   (top (+ (list-state-top state) whole)))
              ;; What is left of a line is kept for the next turn, but not past an end, where it
              ;; would hold back the first turn of the wheel the other way.
              (setf (list-state-remainder state) (if (<= 0 top most) (- amount whole) 0f0)
                    (list-state-top state) (max 0 (min most top))))))
        (when (= (ui:ui-focus ui) box-key)
          (dolist (event (copy-list (ui:ui-keys ui)))
            (let ((k (core:key-event-logical-key event))
                  (plain (core:plain-modifiers-p (core:key-event-modifiers event)))
                  (page (max 1 (1- rows)))
                  (letter (typed-letter event)))
              (cond (letter
                     (ui:consume-key ui event)
                     (let ((found (find-typed (list-state-typing state) letter labels (or new -1))))
                       (when found
                         (pick found))))
                    ((not plain))
                    ((eql k core:+key-down+)
                     (ui:consume-key ui event)
                     (pick (if new (min (1- count) (1+ new)) 0)))
                    ((eql k core:+key-up+)
                     (ui:consume-key ui event)
                     (pick (if new (max 0 (1- new)) 0)))
                    ((member k (list core:+key-home+ core:+key-end+
                                     core:+key-page-up+ core:+key-page-down+))
                     (ui:consume-key ui event)
                     ;; A Mac's list scrolls and leaves what is selected; elsewhere it goes along.
                     #+darwin
                     (setf (list-state-top state)
                           (cond ((eql k core:+key-home+) 0)
                                 ((eql k core:+key-end+) count)
                                 ((eql k core:+key-page-up+) (- (list-state-top state) page))
                                 (t (+ (list-state-top state) page))))
                     #-darwin
                     (pick (max 0 (min (1- count)
                                       (cond ((eql k core:+key-home+) 0)
                                             ((eql k core:+key-end+) (1- count))
                                             ((eql k core:+key-page-up+) (- (or new 0) page))
                                             (t (+ (or new 0) page))))))))))))
      (setf (list-state-top state) (max 0 (min (list-state-top state) (max 0 (- count rows)))))
      (setf (box:box-data box) (cons labels state)
            (box:box-n2 box) (float (or new -1) 1f0)
            ;; For the painter: whether its bar is held.
            (box:box-n1 box) (if (scrollbar-held-p ui box) 1f0 0f0)
            (box:box-look box) (look-of ui box-key enabled))
      (ui:close-box ui)
      (let ((changed (not (eql new selected-index))))
        (values (if key
                    (if new (funcall key (nth new items)) nil)
                    new)
                changed)))))

;;; --- a canvas the application draws on ---

(defstruct (canvas-state (:constructor make-canvas-state ()))
  (fragment (core:make-display-list :capacity 256))
  (was-hot nil)
  ;; True from a press to its release.
  (held nil))

(defun canvas (width height painter
               &key (id (required-id 'canvas)) tooltip labelled-by focusable autofocus cursor
                 (flex 0) multi-touch)
  "An area of WIDTH by HEIGHT. PAINTER is called every frame with the list to append to, the
context, and the width and height, and draws from the top left of the area, which it clips
to; if what it draws is what it drew last frame, nothing more is done for it. Laid out at another
size (given a share of a row by FLEX, or held smaller by its container), it is painted at the size
it is laid out at, from the frame after the one that lays it out so, which is asked for at once. Returns the
events for the canvas, oldest first: (:press x y button click-count), (:move x y), (:drag x y),
(:release x y inside-p), (:key event), (:text string), (:composition kind text selection-start
selection-length), (:wheel dx dy) and (:exit), with points in the canvas. With MULTI-TOUCH, also
(:touch id kind x y) for each finger that began on it, the first one too, KIND one of :began,
:moved, :ended and :cancelled; a press that the system takes away is released outside. The code that handles
them can ask CURRENT-CONTEXT for the context, which measures text. A FOCUSABLE canvas that is
also AUTOFOCUS has the keyboard when the window opens, if nothing has it by then. CURSOR is the shape
the pointer has over it (one of +CURSORS+; the arrow if not given), which the app can change from
frame to frame, as what is under the pointer changes."
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :canvas :id id :tooltip tooltip :labelled-by labelled-by))
         (key (box:box-key box))
         (state (ui:state-of ui key #'make-canvas-state))
         (events '())
         (rect (ui:rect-of ui key))
         (hot (= (ui:ui-hot ui) key)))
    ;; Not in a design surface, where nothing takes the keyboard.
    (when (and autofocus focusable (not (ui:ui-started ui)) (zerop (ui:ui-focus ui)) (zerop (ui:ui-inert ui)))
      (setf (ui:ui-focus ui) key))
    (when cursor
      (unless (member cursor core:+cursors+)
        (error "~s is not a cursor; the cursors are ~{~s~^, ~}." cursor core:+cursors+))
      (ui:want-cursor ui key cursor))
    (setf (box:box-interactive box) t
          (box:box-focusable box) focusable
          (box:box-moves box) t
          (box:box-pref-w box) (float (or width 0) 1f0)
          (box:box-pref-h box) (float (or height 0) 1f0)
          (box:box-flex box) (float flex 1f0))
    (when rect
      (let ((x (- (ui:ui-pointer-x ui) (ui:rect-x rect)))
            (y (- (ui:ui-pointer-y ui) (ui:rect-y rect))))
        (when (and hot (ui:ui-pressed ui))
          (ui:consume-press ui)
          (setf (ui:ui-active ui) key
                (canvas-state-held state) t)
          (when focusable (ui:focus-by-click ui key))
          (push (list :press x y 0 (ui:ui-click-count ui)) events))
        (when (and hot (ui:consume-secondary-press ui))
          (push (list :press x y 1 1) events))
        (when (and (ui:ui-moved ui) (or hot (= (ui:ui-active ui) key)))
          (setf (ui:ui-moved ui) nil
                (ui:ui-consumed ui) t)
          (push (list (if (and (= (ui:ui-active ui) key) (ui:ui-down ui)) :drag :move) x y) events))
        (when (and (= (ui:ui-active ui) key) (ui:ui-released ui))
          (ui:consume-release ui)
          (setf (ui:ui-active ui) 0
                (canvas-state-held state) nil)
          (push (list :release x y hot) events))
        ;; Let go of with no release: the system took the finger away.
        (when (and (canvas-state-held state) (/= (ui:ui-active ui) key))
          (setf (canvas-state-held state) nil
                (ui:ui-consumed ui) t)
          (push (list :release x y nil) events))
        (when multi-touch
          (loop :for (canvas id kind touch-x touch-y) :in (ui:ui-touches ui)
                :when (= canvas key)
                  :do (setf (ui:ui-consumed ui) t)
                      (push (list :touch id kind (- touch-x (ui:rect-x rect))
                                  (- touch-y (ui:rect-y rect)))
                            events))
          (setf (ui:ui-touches ui) (remove key (ui:ui-touches ui) :key #'first)))
        (when hot
          (multiple-value-bind (dx dy) (ui:consume-wheel ui)
            (when (or (/= dx 0f0) (/= dy 0f0))
              (push (list :wheel dx dy) events))))))
    (when (and (canvas-state-was-hot state) (not hot))
      (setf (ui:ui-consumed ui) t)
      (push (list :exit) events))
    (setf (canvas-state-was-hot state) hot)
    (when (and focusable (= (ui:ui-focus ui) key))
      (dolist (event (copy-list (ui:ui-inputs ui)))
        (typecase event
          (core:key-event
           ;; A key that a widget took is gone from the keys, and is not the canvas's.
           (when (member event (ui:ui-keys ui) :test #'eq)
             (ui:consume-key ui event)
             (ui:consume-input ui event)
             (push (list :key event) events)))
          (core:text-input-event
           (ui:consume-input ui event)
           (push (list :text (core:text-input-event-text event)) events))
          (core:composition-event
           (ui:consume-input ui event)
           (push (list :composition (core:composition-event-kind event)
                       (core:composition-event-text event)
                       (core:composition-event-selection-start event)
                       (core:composition-event-selection-length event))
                 events)))))
    ;; Skip painting and hashing the canvas on an early build when input was consumed and another
    ;; build is guaranteed to follow: Build 1's fragment would be discarded immediately.
    (let* ((context (ui:ui-context ui))
           (fragment (canvas-state-fragment state))
           (w (if rect (ui:rect-w rect) (float (or width 0) 1f0)))
           (h (if rect (ui:rect-h rect) (float (or height 0) 1f0)))
           (skip-paint (and (or events (ui:ui-consumed ui))
                            context
                            (< (core:context-build-number context) core:+max-builds+))))
      (setf (box:box-n1 box) w
            (box:box-n2 box) h)
      (unless skip-paint
        (loop
          (core:clear-display-list fragment)
          (handler-case (progn (core:with-painting (context id)
                                 (funcall painter fragment context w h))
                               (return))
            (core:display-list-full ()
              (setf fragment (core:make-display-list
                              :capacity (* 2 (core:display-list-capacity fragment)))
                    (canvas-state-fragment state) fragment))))
        (setf (box:box-n3 box) (core:display-list-hash fragment)))
      (setf (box:box-data box) fragment))
    (setf (box:box-look box) (look-of ui key t))
    (ui:close-box ui)
    (nreverse events)))

;;; --- a veil that takes the pointer ---

(defun scrim (&key (id (required-id 'scrim)) tooltip)
  "A translucent layer over everything before it in a stack, as large as it is allowed to be,
that takes the pointer from what is under it. Returns true when it is pressed."
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :scrim :id id :tooltip tooltip))
         (key (box:box-key box))
         (pressed nil))
    (setf (box:box-interactive box) t)
    (when (and (= (ui:ui-hot ui) key) (ui:ui-pressed ui))
      (ui:consume-press ui)
      (setf pressed t))
    (ui:close-box ui)
    pressed))

;;; --- shortcuts ---

(defun app-menu (title items)
  "A menu of the app's own in the menu bar, called TITLE, of ITEMS: each a string, :SEPARATOR, or
(string &key key shift option) for one with a shortcut, the shortcut key (Command on a Mac, Control
on Windows) and KEY (a character), with Shift and Option (Alt) if they are true. Described in every
frame, as a widget is. On a Mac the menu bar has the menus of the window that has the keyboard,
after the application's menu and before Edit and Window; on Windows each window has its own menu
bar, under its title; on Linux the library draws the bar at the top of the window, above what the app
describes, and F10 or a tap of Alt opens it.
Returns the item chosen (its string), on the frame it is chosen by the menu or its shortcut, and
otherwise NIL."
  (let ((ui ui:*ui*))
    (vector-push-extend title (ui:ui-menus ui))
    (vector-push-extend items (ui:ui-menus ui))
    (let ((chosen (ui:ui-menu-chosen ui)))
      (when (and chosen (string= (car chosen) title))
        (setf (ui:ui-menu-chosen ui) nil
              (ui:ui-consumed ui) t)
        (cdr chosen)))))

(defvar *shortcuts-heard* t
  "True where a SHORTCUT described is heard: false in a pane of a dock that is not the active one,
so that two editors side by side do not both undo.")

(defun shortcut (key &rest modifiers)
  "True in the frame KEY (a character, or one of the +KEY-...+ codes) is pressed with exactly
MODIFIERS held: :shortcut, the platform's key of shortcuts (Command on macOS, Control on Windows and
Linux), and :shift, :option (Alt), :control and :command (the Windows key elsewhere). The key is taken,
so nothing described after this sees it. A widget described before it that has the keyboard takes the
keys it uses first: one held with nothing or with Shift, and in text the keys that edit it (a text
field takes the shortcut key with A, C, V, X and Z). The menu bar's keys
(Command-H, -M, -Q and -W) never reach the app, and neither do Tab and Shift-Tab, which move the
keyboard; Tab with Option (Alt), Control or Command held is a key like any other. In a pane of a
dock, it is heard only while the pane is the active one: the one last pressed in, or that has the
keyboard."
  (let ((ui ui:*ui*)
        ;; LOGIOR, not a sum: :shortcut and :control are the same key on Windows.
        (want (reduce #'logior modifiers
                      :key (lambda (modifier)
                             (ecase modifier
                               (:shortcut core:+modifier-shortcut+)
                               ((:command :super) core:+modifier-super+)
                               (:shift core:+modifier-shift+)
                               ((:option :alt) core:+modifier-alt+)
                               (:control core:+modifier-control+)))
                      :initial-value 0))
        (held (logior core:+modifier-super+ core:+modifier-shift+ core:+modifier-alt+ core:+modifier-control+)))
    (dolist (event (and *shortcuts-heard* (copy-list (ui:ui-keys ui))) nil)
      (let ((pressed (core:key-event-logical-key event)))
        (when (and (eq (core:key-event-kind event) :down)
                   pressed
                   (if (and (characterp key) (alpha-char-p key))
                       (char-equal pressed key)
                       (eql pressed key))
                   (= (logand (core:key-event-modifiers event) held) want))
          (ui:consume-key ui event)
          (return t))))))
