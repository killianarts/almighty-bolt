(defpackage #:almighty-bolt/ui/genera
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:style #:almighty-bolt/ui/style))
  (:export #:genera-style))

(in-package #:almighty-bolt/ui/genera)

;;; Symbolics Genera (1985-1993) Dynamic Windows monochrome Lisp Machine style. Zero rounded corners
;;; and zero blurred GPU shadows: uses translucent 50% checkerboard stipple drop shadows, corner
;;; L-bracket focus indicators, hollow block cursors, diamond radio buttons, inset-square
;;; checkboxes, ruler-ticked sliders, double-hairline frames, and arrow-free margin scrollbars.

(defconstant +scroll-width+ 10f0)

(defun ink (&optional (theme theme:*theme*))
  (theme:theme-text theme))

(defun paper (&optional (theme theme:*theme*))
  (theme:theme-panel theme))

(defun draw-stipple-shadow (canvas x y w h offset)
  (core:push-pattern canvas :checkerboard (+ x offset) (+ y offset) w h 0f0 #x00000000 (ink)))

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

(defun draw-primary-button-chrome (canvas x y w h state)
  (let* ((theme theme:*theme*)
         (disabled (eq state :disabled))
         (pressed (eq state :pressed))
         (hover (eq state :hover)))
    (unless (or disabled pressed)
      (draw-stipple-shadow canvas x y w h 2f0))
    (cond
      (disabled
       (core:push-rect canvas x y w h (paper theme))
       (core:push-rounded-stroke canvas x y w h 0f0 1f0 (theme:theme-button-disabled theme) 2f0 2f0))
      (pressed
       (core:push-rect canvas x y w h (paper theme))
       (core:push-rounded-stroke canvas x y w h 0f0 2f0 (theme:theme-button theme)))
      (t
       (core:push-rect canvas x y w h
                       (if hover (theme:theme-button-hover theme) (theme:theme-button theme)))
       (core:push-rounded-stroke canvas (+ x 2f0) (+ y 2f0)
                                 (max 0f0 (- w 4f0)) (max 0f0 (- h 4f0))
                                 0f0 1f0 (theme:theme-button-text theme))))))

(defun draw-secondary-button-chrome (canvas x y w h state)
  (let* ((theme theme:*theme*)
         (disabled (eq state :disabled))
         (pressed (eq state :pressed))
         (hover (eq state :hover))
         (border (if disabled (theme:theme-button-disabled theme) (ink theme))))
    (unless (or disabled pressed)
      (draw-stipple-shadow canvas x y w h 2f0))
    (core:push-rect canvas x y w h (if pressed (ink theme) (paper theme)))
    (core:push-rounded-stroke canvas x y w h 0f0 (if hover 2f0 1f0) border
                              (if disabled 2f0 0f0) (if disabled 2f0 0f0))))

(defun draw-genera-scrollbar (canvas x y h shown-fraction pos-fraction)
  (let* ((theme theme:*theme*)
         (w +scroll-width+)
         (fg (ink theme))
         (bg (paper theme))
         (stipple (theme:mix-colors bg fg 0.30))
         (bar (max 12f0 (* (max 1f0 (- h 4f0)) shown-fraction)))
         (travel (max 0f0 (- h 4f0 bar)))
         (pos (* travel pos-fraction)))
    (core:push-pattern canvas :checkerboard x y w h 0f0 bg stipple)
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 fg)
    (core:push-rect canvas (+ x 2f0) (+ y 2f0 pos) (- w 4f0) bar fg)))

(style:define-style genera-style (style:default-style))

(defmethod style:style-scrollbar-inset ((style genera-style))
  (declare (ignore style))
  +scroll-width+)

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

(defmethod style:paint-button-chrome ((style genera-style) canvas x y w h &key (variant :primary) (state :normal) focused)
  (let ((theme theme:*theme*))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (case variant
      (:primary (draw-primary-button-chrome canvas x y w h state))
      (:secondary (draw-secondary-button-chrome canvas x y w h state))
      (:plain (case state
                (:hover (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink theme)))
                (:pressed (core:push-rect canvas x y w h (ink theme)))
                (:normal
                 (core:push-rounded-stroke canvas (+ x 2f0) (+ y h -2f0) (max 0f0 (- w 4f0)) 1f0
                                           0f0 1f0 (theme:theme-dim-text theme) 1f0 2f0)))))
    (cond ((eq state :disabled) (theme:theme-dim-text theme))
          ((eq variant :primary)
           (if (eq state :pressed) (theme:theme-button theme) (theme:theme-button-text theme)))
          ((eq state :pressed) (theme:theme-button-text theme))
          (t (ink theme)))))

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
         (thumb-x (+ x (/ widgets:+thumb-size+ 2f0) (* (max 1f0 (- w widgets:+thumb-size+)) value)))
         (middle (+ y (/ h 2f0))))
    (cond
      ((eq variant :line)
       (let* ((lfg (if enabled fg (theme:theme-dim-text theme)))
              (bar 5f0) (tall 15f0)
              (tx (- thumb-x (/ bar 2f0)))
              (ty (- middle (/ tall 2f0))))
         (core:push-rect canvas x (- middle 0.5f0) w 1f0 lfg)
         (core:push-rect canvas x (- middle 1f0) (max 0f0 (- thumb-x x)) 2f0 lfg)
         (when focused
           (style:paint-focus style canvas tx ty bar tall :radius 0f0))
         (core:push-rect canvas tx ty bar tall (paper theme))
         (core:push-rounded-stroke canvas tx ty bar tall 0f0 1f0 lfg)))
      (t
       (let ((track-top (- middle 4f0))
             (track-h 5f0))
         (core:push-pattern canvas :checkerboard x track-top w track-h 0f0
                            (paper theme) (theme:mix-colors (paper theme) fg 0.25))
         (when (> (- thumb-x x) 0f0)
           (core:push-rect canvas x track-top (- thumb-x x) track-h (theme:theme-thumb theme)))
         (core:push-rounded-stroke canvas x track-top w track-h 0f0 1f0 fg)
         (dotimes (i 5)
           (let* ((tx (+ x (* (max 0f0 (- w 1f0)) (/ i 4f0))))
                  (th (if (or (zerop i) (= i 2) (= i 4)) 5f0 3f0)))
             (core:push-rect canvas tx (+ track-top track-h 1f0) 1f0 th fg))))
       (let* ((tw 10f0) (th 16f0)
              (tx (- thumb-x (/ tw 2f0)))
              (ty (- middle (/ th 2f0) 1.5f0))
              (pressed (eq state :pressed)))
         (when focused
           (style:paint-focus style canvas tx ty tw th :radius 0f0))
         (draw-stipple-shadow canvas tx ty tw th 2f0)
         (core:push-rect canvas tx ty tw th (if pressed (theme:theme-thumb theme) (paper theme)))
         (core:push-rounded-stroke canvas tx ty tw th 0f0 1f0 fg)
         (core:push-rect canvas (+ tx (/ tw 2f0) -0.5f0) (+ ty 3f0) 1f0 (- th 6f0)
                         (if pressed (paper theme) fg)))))))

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
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (core:push-rect canvas x y w h (paper theme))
    (dotimes (i count)
      (let ((left (+ x (svref lefts i)))
            (width (svref widths i)))
        (when (= i selected)
          (core:push-rect canvas left y width h
                          (if enabled (theme:theme-row-selected theme) (theme:theme-button-disabled theme))))
        (when (plusp i)
          (core:push-rect canvas left y 1f0 h fg))))
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 fg)
    (core:push-rect canvas x (+ y h -2f0) w 2f0 fg)
    (values fg (theme:theme-button-text theme) (theme:theme-dim-text theme))))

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
             (core:push-rect canvas left y width h (theme:theme-row-selected theme))))
          (chosen
           (core:push-rect canvas left y width h bg)
           (core:push-rect canvas left y width 3f0 fg)
           (core:push-rect canvas left y 1f0 h fg)
           (core:push-rect canvas (+ left width -1f0) y 1f0 h fg))
          (t
           (core:push-rect canvas left (+ y 2f0) width (max 0f0 (- h 4f0)) (theme:theme-background theme))
           (core:push-rect canvas left (+ y 2f0) width 1f0 fg)
           (core:push-rect canvas left (+ y 2f0) 1f0 (max 0f0 (- h 4f0)) fg)
           (core:push-rect canvas (+ left width -1f0) (+ y 2f0) 1f0 (max 0f0 (- h 4f0)) fg)))))
    (values fg (if rule fg (theme:theme-button-text theme)) (theme:theme-dim-text theme))))

(defmethod style:paint-radio-indicator ((style genera-style) canvas x y size &key selected (state :normal) focused (enabled t))
  (let* ((theme theme:*theme*)
         (radius (/ size 2f0))
         (cx (+ x radius))
         (cy (+ y radius))
         (fg (if enabled (ink theme) (theme:theme-dim-text theme))))
    (when (and focused selected)
      (style:paint-focus style canvas x y size size :radius 0f0))
    (draw-diamond canvas cx cy (1- radius) (paper theme) t)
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
       (when checked
         (let ((inset 3.5f0))
           (core:push-rect canvas (+ x inset) (+ y inset)
                           (max 1f0 (- size (* 2f0 inset)))
                           (max 1f0 (- size (* 2f0 inset)))
                           fg)))
       (values nil nil)))))

(defmethod style:paint-switch-control ((style genera-style) canvas x y w h &key on (state :normal) focused (enabled t))
  (declare (ignore state))
  (let* ((theme theme:*theme*)
         (knob (- h 2f0))
         (fg (if enabled (ink theme) (theme:theme-dim-text theme))))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (if on
        (core:push-rect canvas x y w h fg)
        (core:push-pattern canvas :checkerboard x y w h 0f0 (paper theme) (theme:mix-colors (paper theme) fg 0.35)))
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 fg)
    (let ((kx (if on (+ x w (- knob) -1f0) (+ x 1f0))))
      (core:push-rect canvas kx (+ y 1f0) knob knob (paper theme))
      (core:push-rounded-stroke canvas kx (+ y 1f0) knob knob 0f0 1f0 fg)
      (core:push-rect canvas (+ kx (/ knob 2f0) -2f0) (+ y 4f0) 1f0 (max 2f0 (- knob 6f0)) fg)
      (core:push-rect canvas (+ kx (/ knob 2f0) 1f0) (+ y 4f0) 1f0 (max 2f0 (- knob 6f0)) fg))))

(defmethod style:paint-dropdown-chrome ((style genera-style) canvas x y w h &key (variant :popup) (state :normal) focused (enabled t) open double-arrow)
  (declare (ignore double-arrow))
  (let ((theme theme:*theme*)
        (cap-w 20f0))
    (case variant
      (:field
       (let ((fg (if enabled (ink theme) (theme:theme-dim-text theme))))
         (style:paint-field-chrome style canvas x y w h :focused focused :invalid nil :enabled enabled)
         (core:push-rect canvas (+ x w (- cap-w)) y 1f0 h
                         (if enabled (ink theme) (theme:theme-button-disabled theme)))
         (draw-triangle-down canvas (+ x w (- (/ cap-w 2f0))) (+ y (/ h 2f0) -2f0) fg)
         (values fg (+ x (theme:theme-field-padding-x theme)) (- w cap-w 10f0))))
      (:plain
       (let ((inverted (and enabled (or (member state '(:hover :pressed)) open))))
         (when focused
           (style:paint-focus style canvas (- x 2f0) y (+ w 4f0) h :radius 0f0))
         (when inverted
           (core:push-rect canvas (- x 2f0) y (+ w 4f0) h (ink theme)))
         (values (cond ((not enabled) (theme:theme-dim-text theme))
                       (inverted (theme:theme-button-text theme))
                       (t (ink theme)))
                 x w)))
      (t
       (let* ((inverted (and enabled (or open (eq state :pressed))))
              (border (if enabled (ink theme) (theme:theme-button-disabled theme)))
              (fg (cond ((not enabled) (theme:theme-dim-text theme))
                        (inverted (theme:theme-button-text theme))
                        (t (ink theme)))))
         (when focused
           (style:paint-focus style canvas x y w h :radius 0f0))
         (when (and enabled (not inverted))
           (draw-stipple-shadow canvas x y w h 2f0))
         (core:push-rect canvas x y w h (if inverted (ink theme) (paper theme)))
         (core:push-rounded-stroke canvas x y w h 0f0 (if (eq state :hover) 2f0 1f0) border)
         (core:push-rect canvas (+ x w (- cap-w)) y 1f0 h (if inverted (paper theme) border))
         (draw-triangle-down canvas (+ x w (- (/ cap-w 2f0))) (+ y (/ h 2f0) -2f0) fg)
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

(defmethod style:paint-scrollbar ((style genera-style) canvas x y w h &key (shown-fraction 1f0) (position-fraction 0f0) (context :scroll))
  (declare (ignore style context))
  (draw-genera-scrollbar canvas (+ x w (- +scroll-width+)) y h shown-fraction position-fraction))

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
    (when strong
      (core:push-rect canvas (- cx 2.5f0) (- cy 2.5f0) 5f0 5f0 fg))))

(defmethod style:paint-panel-chrome ((style genera-style) canvas x y w h &key (radius 0f0) color border-color (border-width 0f0) border-dash shadows)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (cond
      (color
       (core:push-rounded-rect canvas x y w h radius color)
       (style:paint-box-border canvas x y w h radius border-color border-width border-dash))
      (t
       (unless shadows
         (draw-stipple-shadow canvas x y w h 2f0))
       (core:push-rect canvas x y w h (paper theme))
       (if (and border-color (plusp border-width))
           (style:paint-box-border canvas x y w h radius border-color border-width border-dash)
           (progn
             (core:push-rounded-stroke canvas x y w h 0f0 1f0 (theme:theme-field-border theme))
             (core:push-rect canvas x y w 2f0 (ink theme))))))))

(defmethod style:paint-pressable-chrome ((style genera-style) canvas x y w h &key (radius 0f0) color selected selected-color button-like
                                           (state :normal) focused (enabled t)
                                           border-color (border-width 0f0) border-dash shadows)
  (declare (ignore shadows))
  (let ((theme theme:*theme*))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (cond
      (selected
       (core:push-rect canvas x y w h (or selected-color (theme:theme-row-selected theme)))
       (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink theme)))
      (button-like
       (draw-primary-button-chrome canvas x y w h state))
      ((null color)
       (when (and enabled (not (eq state :pressed)))
         (draw-stipple-shadow canvas x y w h 2f0))
       (core:push-rect canvas x y w h (if (eq state :pressed) (ink theme) (paper theme)))
       (core:push-rounded-stroke canvas x y w h 0f0 (if (eq state :hover) 2f0 1f0)
                                 (if enabled (ink theme) (theme:theme-button-disabled theme))))
      (t
       (let ((fill (case state
                     (:hover (theme:mix-colors color (ink theme) 0.08))
                     (:pressed (theme:mix-colors color (ink theme) 0.18))
                     (t color))))
         (core:push-rounded-rect canvas x y w h radius fill))))
    (style:paint-box-border canvas x y w h radius border-color border-width border-dash)))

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
