(defpackage #:almighty-bolt/ui/genera
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:style #:almighty-bolt/ui/style))
  (:export #:genera-style))

(in-package #:almighty-bolt/ui/genera)

;;; Symbolics Genera (1985-1993) Dynamic Windows monochrome Lisp Machine style. Zero rounded corners
;;; and zero blurred GPU shadows: uses translucent 50% checkerboard stipple drop shadows, corner
;;; L-bracket focus indicators, hollow block cursors, diamond radio buttons, inset-square
;;; checkboxes, ruler-ticked sliders and double-hairline frames round what floats. What can be pressed
;;; or dragged has a shape: a light face lit from the top left (a gradient, a white highlight, a shaded
;;; far edge) over a shadow, and sunk into the page while it is pressed; what can be dragged has a
;;; grip cut into it. A track, a checkbox and a radio button are sunk. What scrolls is in shade at an
;;; edge that it goes on past.

(defconstant +bar-width+ 16f0 "How wide a scrollbar is.")
(defconstant +menu-bar-width+ 8f0 "How wide the bar of a long menu is, which shows a place and is not dragged.")

(defun ink (&optional (theme theme:*theme*))
  (theme:theme-text theme))

(defun paper (&optional (theme theme:*theme*))
  (theme:theme-panel theme))

(defun draw-stipple-shadow (canvas x y w h offset)
  (core:push-pattern canvas :checkerboard (+ x offset) (+ y offset) w h 0f0 #x00000000 (ink)))

(defun shade (alpha)
  (theme:with-alpha (ink) alpha))

(defun face (&optional (depth 0.08))
  "The colour of the face of something that can be pressed: paper, DEPTH of the way to ink, so that a
white highlight shows on it."
  (theme:mix-colors (paper) (ink) depth))

(defun primary-face ()
  "The face of a primary button: the theme's button colour, much lightened, for its words are ink."
  (theme:mix-colors (paper) (theme:theme-button theme:*theme*) 0.2))

(defun draw-shadow (canvas x y w h depth)
  "The shadow of something that stands DEPTH points up from the page: darkest by it, with no edge."
  (loop :for i :from depth :downto 1
        :do (core:push-rect canvas (+ x i) (+ y i) w h (shade 44))))

(defun draw-inner-shade (canvas x y w h)
  "The shade of its top and left edges on the floor of something sunk, inside its outline."
  (loop :for (inset alpha) :in '((1f0 84) (2f0 34))
        :for across := (- w (* 2f0 inset))
        :for down := (- h (* 2f0 inset) 1f0)
        :when (and (plusp across) (plusp down))
          :do (core:push-rect canvas (+ x inset) (+ y inset) across 1f0 (shade alpha))
              (core:push-rect canvas (+ x inset) (+ y inset 1f0) 1f0 down (shade alpha))))

(defun draw-raised (canvas x y w h &key (fill (face)) hover (shadow 3))
  "A face of the colour FILL that stands up from the page, lit from the top left."
  (let ((fill (if hover (theme:mix-colors fill (paper) 0.6) fill)))
    (draw-shadow canvas x y w h (if (and hover (plusp shadow)) (1+ shadow) shadow))
    (core:push-rounded-gradient canvas x y w h 0f0
                                (theme:mix-colors fill (paper) 0.55) (theme:mix-colors fill (ink) 0.13))
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink))
    (let ((across (- w 2f0)) (down (- h 2f0)))
      (when (and (plusp across) (plusp down))
        ;; The far edges in shade, then the near ones lit.
        (core:push-rect canvas (+ x 1f0) (+ y h -2f0) across 1f0 (shade 78))
        (core:push-rect canvas (+ x w -2f0) (+ y 1f0) 1f0 down (shade 78))
        (core:push-rect canvas (+ x 1f0) (+ y 1f0) (max 0f0 (- across 1f0)) 1f0 (paper))
        (core:push-rect canvas (+ x 1f0) (+ y 1f0) 1f0 (max 0f0 (- down 1f0)) (paper))))))

(defun draw-sunken (canvas x y w h &key (fill (face)))
  "A face of the colour FILL pushed into the page."
  (core:push-rounded-gradient canvas x y w h 0f0
                              (theme:mix-colors fill (ink) 0.26) (theme:mix-colors fill (ink) 0.10))
  (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink))
  (draw-inner-shade canvas x y w h))

(defun draw-key (canvas x y w h state &key (fill (face)) (shadow 3))
  "Something that can be pressed, in STATE: raised, sunk while it is pressed, or an outline."
  (case state
    (:disabled
     (core:push-rect canvas x y w h (paper))
     (core:push-rounded-stroke canvas x y w h 0f0 1f0 (theme:theme-button-disabled theme:*theme*) 2f0 2f0))
    (:pressed (draw-sunken canvas x y w h :fill fill))
    (t (draw-raised canvas x y w h :fill fill :hover (eq state :hover) :shadow shadow))))

(defun draw-groove (canvas x y w h &key vertical)
  "A line cut into a face: dark, with the light on its far side."
  (core:push-rect canvas x y w h (shade 170))
  (if vertical
      (core:push-rect canvas (+ x w) y 1f0 h (paper))
      (core:push-rect canvas x (+ y h) w 1f0 (paper))))

(defun draw-diamond (canvas cx cy radius color filled)
  (let ((r (max 1 (round radius))))
    (loop :for dy :from (- r) :to r
          :for span := (- r (abs dy))
          :for row-y := (- (+ cy dy) 0.5f0)
          :do (if filled
                  (core:push-rect canvas (- cx span) row-y (1+ (* 2 span)) 1f0 color)
                  (progn
                    (core:push-rect canvas (- cx span) row-y 1f0 1f0 color)
                    (when (plusp span)
                      (core:push-rect canvas (+ cx span) row-y 1f0 1f0 color)))))))

(defun draw-triangle-down (canvas cx cy color)
  (loop :for i :from 0 :below 4
        :do (core:push-rect canvas (- cx (- 3 i)) (+ cy i) (+ 1 (* 2 (- 3 i))) 1f0 color)))

(defun draw-grip (canvas x y w h)
  "Three grooves across the middle of a scrollbar's thumb, as many as there is room for."
  (let* ((lines (max 0 (min 3 (floor (- h 8f0) 4f0))))
         (top (+ y (ffloor (- h (- (* 4f0 lines) 2f0)) 2f0))))
    (dotimes (i lines)
      (draw-groove canvas (+ x 4f0) (+ top (* 4f0 i)) (- w 8f0) 1f0))))

(defun draw-track (canvas x y w h)
  "The sunken track that something is dragged along."
  (core:push-pattern canvas :checkerboard x y w h 0f0 (paper) (theme:mix-colors (paper) (ink) 0.35))
  (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink))
  (draw-inner-shade canvas x y w h))

(defun draw-genera-scrollbar (style canvas x y h shown-fraction position-fraction state)
  "The bar of a scroll container, a lazy list or a list box: a raised thumb with a grip in a sunken
track, as a switch's knob is in its own; darker while it is held."
  (let ((w +bar-width+))
    (draw-track canvas x y w h)
    (multiple-value-bind (top bar)
        (style:scrollbar-thumb style h shown-fraction position-fraction :scroll)
      ;; Its shadow on the track, which does not reach out of the bar.
      (let ((below (min 3f0 (- h top bar))))
        (when (plusp below)
          (core:push-rounded-gradient canvas (+ x 1f0) (+ y top bar) (- w 2f0) below 0f0 (shade 120) (shade 30))))
      (draw-raised canvas x (+ y top) w bar :shadow 0 :fill (face (if (eq state :pressed) 0.3 0.05)))
      (draw-grip canvas x (+ y top) w bar))))

(defun draw-menu-bar (style canvas x y h shown-fraction position-fraction)
  "The bar of a menu with more rows than show, inside its frame."
  (let ((w +menu-bar-width+))
    (multiple-value-bind (track-top track) (style:style-scrollbar-track style h :menu)
      (draw-track canvas x (+ y track-top) w track))
    (multiple-value-bind (top bar)
        (style:scrollbar-thumb style h shown-fraction position-fraction :menu)
      (core:push-rect canvas x (+ y top) w bar (paper))
      (core:push-rounded-stroke canvas x (+ y top) w bar 0f0 1f0 (ink)))))

(style:define-style genera-style (style:default-style))

(defmethod style:style-scrollbar-inset ((style genera-style))
  (declare (ignore style))
  +bar-width+)

(defmethod style:style-metric ((style genera-style) metric)
  (case metric
    (:scrollbar-room (+ +bar-width+ 4f0))
    (t (call-next-method))))

(defmethod style:style-scrollbar-track ((style genera-style) h context)
  (declare (ignore style))
  (if (eq context :menu)
      (values 5f0 (- h 10f0) 12f0)
      (values 0f0 h 24f0)))

(defmethod style:paint-background ((style genera-style) canvas width height theme)
  (declare (ignore style))
  (let* ((bg (theme:theme-background theme))
         (dot (theme:mix-colors bg (theme:theme-text theme) 0.04)))
    (core:push-rect canvas 0 0 width height bg)
    (core:push-pattern canvas :checkerboard 0 0 width height 0 bg dot)))

(defmethod style:paint-scrim ((style genera-style) canvas x y w h)
  (declare (ignore style))
  (core:push-pattern canvas :checkerboard x y w h 0 #x00000070 #x00000000))

(defmethod style:paint-focus ((style genera-style) canvas x y w h &key radius)
  (declare (ignore style radius))
  (let* ((l (- x 2f0))
         (top (- y 2f0))
         (r (+ x w 2f0))
         (b (+ y h 2f0))
         (tw 1.5f0)
         (aw (min 6f0 (/ (+ w 4f0) 3f0)))
         (ah (min 6f0 (/ (+ h 4f0) 3f0)))
         (color (theme:theme-ring theme:*theme*)))
    (core:push-rect canvas l top aw tw color)
    (core:push-rect canvas l top tw ah color)
    (core:push-rect canvas (- r aw) top aw tw color)
    (core:push-rect canvas (- r tw) top tw ah color)
    (core:push-rect canvas l (- b tw) aw tw color)
    (core:push-rect canvas l (- b ah) tw ah color)
    (core:push-rect canvas (- r aw) (- b tw) aw tw color)
    (core:push-rect canvas (- r tw) (- b ah) tw ah color)))

(defmethod style:paint-caret ((style genera-style) canvas x y height color)
  (declare (ignore style))
  (let ((ch (max 4f0 height)))
    (core:push-rounded-stroke canvas x y 6f0 ch 0f0 1f0 color)
    (core:push-rect canvas x y 1.5f0 ch color)))

(defmethod style:style-button-text ((style genera-style) theme)
  (declare (ignore style))
  (ink theme))

(defmethod style:paint-button-chrome ((style genera-style) canvas x y w h &key (variant :primary) (state :normal) focused)
  (let ((theme theme:*theme*))
    (case variant
      (:primary (draw-key canvas x y w h state :fill (primary-face)))
      (:secondary (draw-key canvas x y w h state))
      (:plain (case state
                ((:hover :pressed) (draw-key canvas x y w h state :shadow 2))
                (:normal
                 (core:push-rounded-stroke canvas (+ x 2f0) (+ y h -2f0) (max 0f0 (- w 4f0)) 1f0
                                           0f0 1f0 (theme:theme-dim-text theme) 1f0 2f0)))))
    ;; Over the shadow.
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (if (eq state :disabled) (theme:theme-dim-text theme) (ink theme))))

(defmethod style:paint-field-chrome ((style genera-style) canvas x y w h &key focused invalid (enabled t))
  (let* ((theme theme:*theme*)
         (fill (cond ((not enabled) (theme:theme-field-disabled theme))
                     (invalid (theme:theme-field-invalid theme))
                     (t (theme:theme-field-fill theme)))))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (if invalid
        (core:push-pattern canvas :checkerboard x y w h 0f0 fill (theme:mix-colors fill (ink theme) 0.12))
        (core:push-rect canvas x y w h fill))
    (cond ((not enabled)
           (core:push-rounded-stroke canvas x y w h 0f0 1f0 (theme:theme-button-disabled theme) 2f0 2f0))
          ((or focused invalid)
           (core:push-rounded-stroke canvas x y w h 0f0 2f0 (theme:theme-field-border theme))
           (when focused
             (core:push-rect canvas x y 2f0 h (theme:theme-field-border theme))))
          (t
           (core:push-rounded-stroke canvas x y w h 0f0 1f0 (theme:theme-field-border theme))))))

(defmethod style:paint-gutter-chrome ((style genera-style) canvas x y width height)
  (declare (ignore style))
  (let ((theme theme:*theme*)
        (rule-x (+ x width)))
    (core:push-rect canvas x y width height (theme:theme-background theme))
    (core:push-rect canvas (- rule-x 2f0) y 1f0 height (theme:theme-field-border theme))
    (core:push-rect canvas rule-x y 1f0 height (theme:theme-field-border theme))))

(defmethod style:paint-slider ((style genera-style) canvas x y w h &key (value 0f0) (variant :bar) (state :normal) focused (enabled t))
  (let* ((theme theme:*theme*)
         (fg (ink theme))
         (thumb-x (+ x (/ style:+thumb-size+ 2f0) (* (max 1f0 (- w style:+thumb-size+)) value)))
         (middle (+ y (/ h 2f0))))
    (cond
      ((eq variant :line)
       (let* ((lfg (if enabled fg (theme:theme-dim-text theme)))
              (bar 5f0) (tall 15f0)
              (tx (- thumb-x (/ bar 2f0)))
              (ty (- middle (/ tall 2f0))))
         (core:push-rect canvas x (- middle 0.5f0) w 1f0 lfg)
         (core:push-rect canvas x (- middle 1f0) (max 0f0 (- thumb-x x)) 2f0 lfg)
         (draw-key canvas tx ty bar tall (cond ((not enabled) :disabled) ((eq state :hover) :hover) (t :normal))
                   :shadow 2)
         (when focused
           (style:paint-focus style canvas tx ty bar tall :radius 0f0))))
      (t
       (let ((track-top (- middle 4f0))
             (track-h 5f0))
         (core:push-pattern canvas :checkerboard x track-top w track-h 0f0
                            (paper theme) (theme:mix-colors (paper theme) fg 0.25))
         (when (> (- thumb-x x) 0f0)
           (core:push-rect canvas x track-top (- thumb-x x) track-h (theme:theme-thumb theme)))
         (core:push-rounded-stroke canvas x track-top w track-h 0f0 1f0 fg)
         (draw-inner-shade canvas x track-top w track-h)
         (dotimes (i 5)
           (let* ((tx (+ x (* (max 0f0 (- w 1f0)) (/ i 4f0))))
                  (th (if (or (zerop i) (= i 2) (= i 4)) 5f0 3f0)))
             (core:push-rect canvas tx (+ track-top track-h 1f0) 1f0 th fg))))
       (let* ((tw 12f0) (th 18f0)
              (tx (- thumb-x (/ tw 2f0)))
              (ty (- middle (/ th 2f0) 1.5f0)))
         (if enabled
             (draw-raised canvas tx ty tw th :hover (eq state :hover)
                                             :fill (face (if (eq state :pressed) 0.3 0.05)))
             (draw-key canvas tx ty tw th :disabled))
         (when enabled
           (dolist (left '(3f0 6f0))
             (draw-groove canvas (+ tx left) (+ ty 5f0) 1f0 (- th 10f0) :vertical t)))
         (when focused
           (style:paint-focus style canvas tx ty tw th :radius 0f0)))))))

(defmethod style:paint-progress ((style genera-style) canvas x y w h &key (value 0f0))
  (declare (ignore style))
  (let* ((filled (* w value))
         (theme theme:*theme*)
         (fg (ink theme))
         (bg (paper theme)))
    (core:push-pattern canvas :checkerboard x y w h 0f0 bg (theme:mix-colors bg fg 0.16))
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 fg)
    (core:push-rounded-stroke canvas (+ x 2f0) (+ y 2f0) (max 0f0 (- w 4f0)) (max 0f0 (- h 4f0))
                              0f0 1f0 fg)
    (when (> filled 0f0)
      (core:push-rect canvas (+ x 3f0) (+ y 3f0)
                      (max 0f0 (min (- w 6f0) (- filled 3f0)))
                      (max 0f0 (- h 6f0))
                      (theme:theme-thumb theme)))
    (loop :for i :from 1 :below 4
          :for tx := (+ x (* w (/ i 4f0)))
          :do (core:push-rect canvas tx (+ y h -4f0) 1f0 3f0 fg))))

(defmethod style:paint-segments-chrome ((style genera-style) canvas x y w h &key lefts widths count selected focused (enabled t))
  (let* ((theme theme:*theme*)
         (fg (ink theme)))
    (draw-key canvas x y w h (if enabled :normal :disabled))
    (dotimes (i count)
      (let ((left (+ x (svref lefts i)))
            (width (svref widths i)))
        (cond ((and enabled (= i selected))
               (draw-sunken canvas left y width h))
              ((= i selected)
               (core:push-rect canvas left y width h (theme:theme-field-disabled theme)))
              ((and enabled (plusp i) (/= (1- i) selected))
               (draw-groove canvas left (+ y 1f0) 1f0 (- h 2f0) :vertical t)))))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (values fg fg (theme:theme-dim-text theme))))

(defmethod style:paint-tabs-chrome ((style genera-style) canvas x y w h &key lefts widths count selected focused (enabled t) (rule t))
  (declare (ignore enabled))
  (let* ((theme theme:*theme*)
         (fg (ink theme))
         (bg (paper theme)))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (when rule
      (core:push-rect canvas x (+ y h -2f0) w 2f0 fg))
    (dotimes (i count)
      (let ((left (+ x (svref lefts i)))
            (width (svref widths i))
            (chosen (= i selected)))
        (cond
          ((not rule)
           (when chosen
             (draw-sunken canvas left y width h)))
          (chosen
           (core:push-rect canvas left y width h bg)
           (core:push-rect canvas left y width 3f0 fg)
           (core:push-rect canvas left y 1f0 h fg)
           (core:push-rect canvas (+ left width -1f0) y 1f0 h fg))
          (t
           (core:push-rounded-gradient canvas left (+ y 2f0) width (max 0f0 (- h 4f0)) 0f0
                                       (face 0.06) (face 0.24))
           (core:push-rect canvas (+ left 1f0) (+ y 3f0) (max 0f0 (- width 2f0)) 1f0 bg)
           (core:push-rect canvas left (+ y 2f0) width 1f0 fg)
           (core:push-rect canvas left (+ y 2f0) 1f0 (max 0f0 (- h 4f0)) fg)
           (core:push-rect canvas (+ left width -1f0) (+ y 2f0) 1f0 (max 0f0 (- h 4f0)) fg)))))
    (values fg fg (theme:theme-dim-text theme))))

(defmethod style:paint-radio-indicator ((style genera-style) canvas x y size &key selected (state :normal) focused (enabled t))
  (let* ((theme theme:*theme*)
         (radius (/ size 2f0))
         (cx (+ x radius))
         (cy (+ y radius))
         (fg (if enabled (ink theme) (theme:theme-dim-text theme))))
    (when (and focused selected)
      (style:paint-focus style canvas x y size size :radius 0f0))
    (draw-diamond canvas cx cy (1- radius) (paper theme) t)
    ;; The shade of its two upper edges.
    (loop :with r := (round (- radius 2f0))
          :for dy :from (- r) :below 0
          :for span := (- r (abs dy))
          :do (core:push-rect canvas (- cx span) (- (+ cy dy) 0.5f0) (1+ (* 2 span)) 1f0
                              (shade (if (< dy (- 2 r)) 70 18))))
    (draw-diamond canvas cx cy (if (and selected (eq state :pressed)) (- radius 2f0) (1- radius)) fg nil)
    (when selected
      (draw-diamond canvas cx cy (max 2f0 (- radius 4f0)) fg t))))

(defmethod style:paint-checkbox-indicator ((style genera-style) canvas x y size &key checked tick-style (state :normal) focused (enabled t))
  (let* ((theme theme:*theme*)
         (fg (if enabled (ink theme) (theme:theme-dim-text theme))))
    (when focused
      (style:paint-focus style canvas x y size size :radius 0f0))
    (cond
      ((and checked tick-style)
       (core:push-rect canvas x y size size
                       (if enabled (theme:theme-button theme) (theme:theme-button-disabled theme)))
       (values t (if enabled (theme:theme-button-text theme) (theme:theme-dim-text theme))))
      (t
       (core:push-rect canvas x y size size (paper theme))
       (core:push-rounded-stroke canvas x y size size 0f0 (if (eq state :pressed) 2f0 1f0) fg)
       (when enabled
         (draw-inner-shade canvas x y size size))
       (when checked
         (let ((inset 3.5f0))
           (core:push-rect canvas (+ x inset) (+ y inset)
                           (max 1f0 (- size (* 2f0 inset)))
                           (max 1f0 (- size (* 2f0 inset)))
                           fg)))
       (values nil nil)))))

(defmethod style:paint-switch-control ((style genera-style) canvas x y w h &key on (state :normal) focused (enabled t))
  (let* ((theme theme:*theme*)
         (knob h)
         (fg (if enabled (ink theme) (theme:theme-dim-text theme)))
         (kx (if on (+ x (- w knob)) x)))
    (cond (on
           (core:push-rect canvas x y w h fg))
          (t
           (draw-track canvas x y w h)))
    (if enabled
        (draw-raised canvas kx y knob knob :hover (eq state :hover) :shadow (if on 0 2)
                                           :fill (face (if (eq state :pressed) 0.3 0.05)))
        (draw-key canvas kx y knob knob :disabled))
    (when enabled
      (dolist (left '(-3f0 1f0))
        (draw-groove canvas (+ kx (ffloor knob 2f0) left) (+ y 4f0) 1f0 (- knob 8f0) :vertical t)))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))))

(defmethod style:paint-dropdown-chrome ((style genera-style) canvas x y w h &key (variant :popup) (state :normal) focused (enabled t) open double-arrow)
  (declare (ignore double-arrow))
  (let ((theme theme:*theme*)
        (cap-w 20f0))
    (case variant
      (:field
       (let ((fg (if enabled (ink theme) (theme:theme-dim-text theme))))
         (style:paint-field-chrome style canvas x y w h :focused focused :invalid nil :enabled enabled)
         (draw-key canvas (+ x w (- cap-w)) y cap-w h
                   (cond ((not enabled) :disabled) ((or open (eq state :pressed)) :pressed) (t state))
                   :shadow 0)
         (draw-triangle-down canvas (+ x w (- (/ cap-w 2f0))) (+ y (/ h 2f0) -2f0) fg)
         (values fg (+ x (theme:theme-field-padding-x theme)) (- w cap-w 10f0))))
      (:plain
       (when enabled
         (cond ((or open (eq state :pressed)) (draw-sunken canvas (- x 2f0) y (+ w 4f0) h))
               ((eq state :hover) (draw-raised canvas (- x 2f0) y (+ w 4f0) h :shadow 2))))
       (when focused
         (style:paint-focus style canvas (- x 2f0) y (+ w 4f0) h :radius 0f0))
       (values (if enabled (ink theme) (theme:theme-dim-text theme)) x w))
      (t
       (let ((fg (if enabled (ink theme) (theme:theme-dim-text theme))))
         (draw-key canvas x y w h (cond ((not enabled) :disabled) (open :pressed) (t state)))
         (when enabled
           (draw-groove canvas (+ x w (- cap-w)) (+ y 4f0) 1f0 (- h 8f0) :vertical t))
         (draw-triangle-down canvas (+ x w (- (/ cap-w 2f0))) (+ y (/ h 2f0) -2f0) fg)
         (when focused
           (style:paint-focus style canvas x y w h :radius 0f0))
         (values fg (+ x 8f0) (- w cap-w 12f0)))))))

(defmethod style:paint-menu-chrome ((style genera-style) canvas x y w h)
  (declare (ignore style))
  (let ((fg (ink)) (bg (paper)))
    (draw-stipple-shadow canvas x y w h 3f0)
    (core:push-rect canvas x y w h bg)
    (core:push-rounded-stroke canvas x y w h 0f0 2f0 fg)
    (core:push-rounded-stroke canvas (+ x 3f0) (+ y 3f0) (max 0f0 (- w 6f0)) (max 0f0 (- h 6f0))
                              0f0 1f0 fg)))

(defmethod style:paint-menu-item-chrome ((style genera-style) canvas x y w h &key highlighted)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (when highlighted
      (core:push-rect canvas x y w h (theme:theme-row-selected theme)))
    (let ((fg (if highlighted (theme:theme-button-text theme) (ink theme))))
      (values fg fg))))

(defmethod style:paint-scrollbar ((style genera-style) canvas x y w h &key (shown-fraction 1f0) (position-fraction 0f0) (context :scroll) (state :normal))
  (if (eq context :menu)
      (draw-menu-bar style canvas (+ x w -5f0 (- +menu-bar-width+)) y h shown-fraction position-fraction)
      (draw-genera-scrollbar style canvas (+ x w (- +bar-width+)) y h
                             shown-fraction position-fraction state)))

(defconstant +edge-shade+ 14f0 "How far the shade of an edge that something goes on past reaches.")

(defmethod style:paint-scroll-edges ((style genera-style) canvas x y w h &key above below)
  "What scrolls is in shade where it goes on under the edge."
  (declare (ignore style))
  (let ((reach (min +edge-shade+ (/ h 4f0))))
    (when above
      (core:push-rounded-gradient canvas x y w reach 0f0 (shade 66) (shade 0)))
    (when below
      (core:push-rounded-gradient canvas x (+ y h (- reach)) w reach 0f0 (shade 0) (shade 66)))))

(defmethod style:paint-list-row-chrome ((style genera-style) canvas x y w h &key index selected)
  (declare (ignore style index))
  (let ((theme theme:*theme*))
    (when selected
      (core:push-rect canvas x y w h (theme:theme-row-selected theme)))
    (if selected (theme:theme-button-text theme) (ink theme))))

(defmethod style:paint-tooltip-chrome ((style genera-style) canvas x y w h)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (draw-stipple-shadow canvas x y w h 2f0)
    (core:push-rect canvas x y w h (theme:theme-tooltip theme))
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink theme))
    (core:push-rect canvas x y 2f0 h (ink theme))
    (theme:theme-tooltip-text theme)))

(defmethod style:paint-toast-chrome ((style genera-style) canvas x y w h)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (draw-stipple-shadow canvas x y w h 2f0)
    (core:push-rect canvas x y w h (ink theme))
    (core:push-rounded-stroke canvas (+ x 2f0) (+ y 2f0) (max 0f0 (- w 4f0)) (max 0f0 (- h 4f0))
                              0f0 1f0 (paper theme))
    (paper theme)))

(defmethod style:paint-spinner ((style genera-style) canvas x y w h &key (step 0) (steps 8))
  (declare (ignore style))
  (let* ((size (min w h))
         (dot (max 2f0 (* size 0.22f0)))
         (radius (/ (- size dot) 2f0))
         (cx (+ x (/ w 2f0)))
         (cy (+ y (/ h 2f0)))
         (fg (ink)))
    (dotimes (i steps)
      (let* ((angle (* 2 pi (/ i steps)))
             (behind (mod (- step i) steps))
             (shade (theme:mix-colors fg (paper) (min 0.85 (* behind 0.12)))))
        (core:push-rect canvas (- (+ cx (* radius (float (sin angle) 1f0))) (/ dot 2f0))
                        (- (- cy (* radius (float (cos angle) 1f0))) (/ dot 2f0))
                        dot dot shade)))))

(defmethod style:paint-splitter ((style genera-style) canvas x y w h &key vertical (state :normal) focused)
  (declare (ignore style))
  (let* ((strong (or focused (member state '(:hover :pressed))))
         (cx (+ x (/ w 2f0)))
         (cy (+ y (/ h 2f0)))
         (fg (ink)))
    (if vertical
        (if strong
            (core:push-rect canvas (- cx 1f0) y 2f0 h fg)
            (progn
              (core:push-rect canvas (- cx 1.5f0) y 1f0 h fg)
              (core:push-rect canvas (+ cx 0.5f0) y 1f0 h fg)))
        (if strong
            (core:push-rect canvas x (- cy 1f0) w 2f0 fg)
            (progn
              (core:push-rect canvas x (- cy 1.5f0) w 1f0 fg)
              (core:push-rect canvas x (+ cy 0.5f0) w 1f0 fg))))
    ;; The handle to take it by, with grooves along the way it goes.
    (multiple-value-bind (across down) (if vertical (values 6f0 24f0) (values 24f0 6f0))
      (when (and (<= across w) (<= down h))
        (draw-raised canvas (- cx (/ across 2f0)) (- cy (/ down 2f0)) across down
                     :hover strong :shadow 1)
        (dolist (at '(-5f0 -1f0 3f0))
          (if vertical
              (draw-groove canvas (- cx 1f0) (+ cy at) 2f0 1f0)
              (draw-groove canvas (+ cx at) (- cy 1f0) 1f0 2f0 :vertical t)))))))

(defmethod style:paint-panel-chrome ((style genera-style) canvas x y w h &key radius color border-color (border-width 0f0) border-dash shadows)
  ;; Every corner is square, whatever radius the panel asks for.
  (declare (ignore style radius))
  (let ((theme theme:*theme*))
    (cond
      (color
       (core:push-rect canvas x y w h color)
       (style:paint-box-border canvas x y w h 0f0 border-color border-width border-dash))
      (t
       (unless shadows
         (draw-stipple-shadow canvas x y w h 2f0))
       (core:push-rect canvas x y w h (paper theme))
       (if (and border-color (plusp border-width))
           (style:paint-box-border canvas x y w h 0f0 border-color border-width border-dash)
           (progn
             (core:push-rounded-stroke canvas x y w h 0f0 1f0 (theme:theme-field-border theme))
             (core:push-rect canvas x y w 2f0 (ink theme))))))))

(defmethod style:paint-pressable-chrome ((style genera-style) canvas x y w h &key radius color selected selected-color button-like
                                           (state :normal) focused (enabled t)
                                           border-color (border-width 0f0) border-dash shadows)
  (declare (ignore radius shadows))
  (let ((state (if enabled state :disabled)))
    (cond
      (selected
       (draw-sunken canvas x y w h :fill (or selected-color (primary-face))))
      (button-like
       (draw-key canvas x y w h state :fill (primary-face)))
      ((null color)
       (draw-key canvas x y w h state))
      ;; A colour of the app's own has a shape too, unless what is under it shows through it.
      ((= (logand color #xFF) #xFF)
       (if enabled
           (draw-key canvas x y w h state :fill color)
           (core:push-rect canvas x y w h color)))
      (t
       (core:push-rect canvas x y w h (case state
                                        (:hover (theme:mix-colors color (ink) 0.08))
                                        (:pressed (theme:mix-colors color (ink) 0.18))
                                        (t color)))))
    (style:paint-box-border canvas x y w h 0f0 border-color border-width border-dash)
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))))

(defmethod style:paint-popover-chrome ((style genera-style) canvas x y w h)
  (declare (ignore style))
  (let ((fg (ink)) (bg (paper)))
    (draw-stipple-shadow canvas x y w h 3f0)
    (core:push-rect canvas x y w h bg)
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 fg)
    (core:push-rounded-stroke canvas (+ x 2f0) (+ y 2f0) (max 0f0 (- w 4f0)) (max 0f0 (- h 4f0))
                              0f0 1f0 fg)))

(defmethod style:paint-dialog-chrome ((style genera-style) canvas x y w h)
  (declare (ignore style))
  (let ((fg (ink)) (bg (paper)))
    (draw-stipple-shadow canvas x y w h 4f0)
    (core:push-rect canvas x y w h bg)
    (core:push-rounded-stroke canvas x y w h 0f0 2f0 fg)
    (core:push-rounded-stroke canvas (+ x 4f0) (+ y 4f0) (max 0f0 (- w 8f0)) (max 0f0 (- h 8f0))
                              0f0 1f0 fg)
    (core:push-rect canvas x y w 4f0 fg)))

(defmethod style:paint-divider ((style genera-style) canvas x y w h &key vertical color)
  (declare (ignore style vertical))
  (core:push-rect canvas x y w h (or color (ink))))

(defmethod style:paint-tree-focus ((style genera-style) canvas x y w h)
  (style:paint-focus style canvas x y w h :radius 0f0))

(defmethod style:paint-tree-row ((style genera-style) canvas x y w h &key selected (state :normal) (disclosure :none) disclosure-x)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (cond (selected
           (core:push-rect canvas x y w h (theme:theme-row-selected theme)))
          ((member state '(:hover :pressed))
           (core:push-rect canvas x y w h (theme:theme-row-hover theme))))
    (unless (eq disclosure :none)
      (let ((cx disclosure-x)
            (cy (+ y (/ h 2f0)))
            (color (if selected (theme:theme-button-text theme) (ink theme))))
        (if (eq disclosure :collapsed)
            (loop :for i :from 0 :below 4
                  :do (core:push-rect canvas (+ cx i) (- cy (- 3 i)) 1f0 (+ 1 (* 2 (- 3 i))) color))
            (loop :for i :from 0 :below 4
                  :do (core:push-rect canvas (- cx (- 3 i)) (+ cy i -1) (+ 1 (* 2 (- 3 i))) 1f0 color)))))))
