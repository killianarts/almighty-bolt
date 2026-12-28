(defpackage #:almighty-bolt/ui/box
  (:use #:cl)
  (:local-nicknames (#:compat #:almighty-bolt/compat)
                    (#:theme #:almighty-bolt/ui/theme))
  (:export #:box
           #:make-box
           #:box-key
           #:box-id
           #:box-kind
           #:box-parent
           #:box-children
           #:box-text
           #:box-font
           #:box-color
           #:box-border-color
           #:box-border-width
           #:box-shadows
           #:box-border-dash
           #:box-flex
           #:box-gap
           #:box-main-align
           #:box-cross-align
           #:box-fill
           #:box-pad-left
           #:box-pad-top
           #:box-pad-right
           #:box-pad-bottom
           #:box-pref-w
           #:box-pref-h
           #:box-min-w
           #:box-max-w
           #:box-min-h
           #:box-max-h
           #:box-enabled
           #:box-look
           #:box-n1
           #:box-n2
           #:box-n3
           #:box-data
           #:box-labelled-by
           #:box-tooltip
           #:box-view
           #:box-theme
           #:box-aux
           #:box-aux-doubles
           #:box-interactive
           #:box-inert
           #:box-focusable
           #:box-moves
           #:box-x
           #:box-y
           #:box-w
           #:box-h
           #:box-layout-hash
           #:box-paint-hash
           #:box-overflows
           #:box-clips-p
           #:reset-box))

(in-package #:almighty-bolt/ui/box)

;;; A box is one thing the interface described this frame: a kind, what it holds, how it is
;;; to be sized, and, after layout, where it is. Boxes are made once and reused from one
;;; frame to the next, so describing a frame allocates nothing for them, and they are in the
;;; order the frame described them, which is the order they are drawn in.

(defstruct (box (:constructor make-box ()))
  (key 0 :type fixnum)
  (id nil)
  (kind :none :type keyword)
  (parent nil)
  (children (make-array 4 :adjustable t :fill-pointer 0))
  ;; What it holds.
  (text "" :type string)
  ;; The face it is drawn in (a theme's FACE), for what draws text; NIL for what does not.
  (font nil)
  ;; A packed colour, or NIL for the theme's (text for a label, the panel colour for a panel). NIL
  ;; and not 0, since 0 is a colour: black with nothing of it showing.
  ;; (Its type and BORDER-COLOR's are left off but on SBCL: ECL 26.5.5 compiles them, in a structure
  ;; this long, with warnings.)
  (color nil :type #+sbcl (or null (unsigned-byte 32)) #-sbcl t)
  ;; The colour and width of a panel's or a pressable's edge, or NIL for none.
  (border-color nil :type #+sbcl (or null (unsigned-byte 32)) #-sbcl t)
  (border-width 0f0 :type single-float)
  ;; How its edge is dashed, (dash . gap) in points, or NIL for a solid edge.
  (border-dash nil :type list)
  ;; The shadows of a panel or a pressable, each (x y blur spread color), the colour packed.
  (shadows '() :type list)
  (flex 0f0 :type single-float)
  (gap 0f0 :type single-float)
  (main-align :start :type keyword)
  (cross-align :start :type keyword)
  (fill nil)
  (pad-left 0f0 :type single-float)
  (pad-top 0f0 :type single-float)
  (pad-right 0f0 :type single-float)
  (pad-bottom 0f0 :type single-float)
  (pref-w 0f0 :type single-float)
  (pref-h 0f0 :type single-float)
  ;; The least and greatest size a container was given (:min-width, :width and the rest), within
  ;; what its parent allows; a greatest size of -1 is none.
  (min-w 0f0 :type single-float)
  (max-w -1f0 :type single-float)
  (min-h 0f0 :type single-float)
  (max-h -1f0 :type single-float)
  (enabled t)
  ;; How it looks to the pointer and keyboard, a small number: 0 plain, 1 hovered, 2 pressed,
  ;; 3 disabled, and 4 added if it has the keyboard.
  (look 0 :type fixnum)
  ;; Numbers and an object for the widget to use (a fraction, a caret, a list of items).
  (n1 0f0 :type single-float)
  (n2 0f0 :type single-float)
  (n3 0 :type fixnum)
  (data nil)
  ;; The id of the widget that names this one (a label beside a field), for the semantic tree.
  (labelled-by nil)
  ;; What it says when the pointer rests on it, or NIL.
  (tooltip nil)
  ;; The name of the view (DEFINE-VIEW) that drew it, or NIL: for a tool that goes from what is on the
  ;; screen to the design it came from.
  (view nil)
  ;; The theme it is drawn in: the one it was described in.
  (theme nil)
  ;; A small array of doubles, made once and refilled, for a widget's numbers that the other slots
  ;; do not hold (the slider's value, minimum and maximum), so that describing a frame allocates
  ;; nothing for them.
  (aux nil)
  (interactive nil)
  (focusable nil)
  ;; Whether it wants to be told of the pointer moving over it.
  (moves nil)
  ;; True for a float opened inside a design surface: drawn, and not found by the pointer.
  (inert nil)
  ;; Where it is in its parent and how large, from layout.
  (x 0f0 :type single-float)
  (y 0f0 :type single-float)
  (w 0f0 :type single-float)
  (h 0f0 :type single-float)
  (layout-hash 0 :type compat:hash)
  (paint-hash 0 :type compat:hash)
  ;; True when laid-out content extends past this box's own width or height.
  (overflows nil :type boolean))

(declaim (inline box-clips-p))
(defun box-clips-p (box)
  "True if BOX cuts off children laid out past its edges: scroll, lazy list, pane, stage, or a
container given a greatest width or height."
  (let ((kind (box-kind box)))
    (or (eq kind :scroll) (eq kind :lazy-list) (eq kind :pane) (eq kind :stage) (eq kind :pages)
        (>= (box-max-w box) 0f0) (>= (box-max-h box) 0f0))))

(declaim (inline box-aux-doubles))
(defun box-aux-doubles (box)
  "The array of three doubles of BOX, made the first time it is asked for."
  (or (box-aux box)
      (setf (box-aux box) (make-array 3 :element-type 'double-float :initial-element 0d0))))

(defun reset-box (box kind)
  "Make BOX ready to describe a new thing of KIND: everything but its storage is as it was
made."
  (setf (box-kind box) kind
        ;; Drawn in the theme it is described in.
        (box-theme box) theme:*theme*
        (box-id box) nil
        (box-parent box) nil
        (fill-pointer (box-children box)) 0
        (box-text box) ""
        (box-font box) nil
        (box-color box) nil
        (box-border-color box) nil
        (box-border-width box) 0f0
        (box-border-dash box) nil
        (box-shadows box) '()
        (box-flex box) 0f0
        (box-gap box) 0f0
        (box-main-align box) :start
        (box-cross-align box) :start
        (box-fill box) nil
        (box-pad-left box) 0f0
        (box-pad-top box) 0f0
        (box-pad-right box) 0f0
        (box-pad-bottom box) 0f0
        (box-pref-w box) 0f0
        (box-pref-h box) 0f0
        (box-min-w box) 0f0
        (box-max-w box) -1f0
        (box-min-h box) 0f0
        (box-max-h box) -1f0
        (box-enabled box) t
        (box-look box) 0
        (box-n1 box) 0f0
        (box-n2 box) 0f0
        (box-n3 box) 0
        (box-data box) nil
        (box-labelled-by box) nil
        (box-tooltip box) nil
        (box-interactive box) nil
        (box-focusable box) nil
        (box-moves box) nil
        (box-inert box) nil
        (box-x box) 0f0
        (box-y box) 0f0
        (box-w box) 0f0
        (box-h box) 0f0
        (box-overflows box) nil)
  box)
