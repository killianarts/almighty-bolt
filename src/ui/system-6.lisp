(defpackage #:almighty-bolt/ui/system-6
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:style #:almighty-bolt/ui/style))
  (:export #:system-6-style))

(in-package #:almighty-bolt/ui/system-6)

;;; Classic Macintosh System 6 (1988-1991) 1-bit QuickDraw widget style. Zero blurred GPU shadows:
;;; uses crisp hard-offset shadows, checkerboard stipples, double-ringed default buttons, X
;;; checkboxes, inverted selections, folder tabs, dBoxProc double-bordered dialogs, and 11pt
;;; arrow-capped scrollbars.

(defconstant +scroll-width+ 11f0)

(defun ink (&optional (theme theme:*theme*))
  (theme:theme-text theme))

(defun paper (&optional (theme theme:*theme*))
  (theme:theme-panel theme))

(defun draw-hard-shadow (canvas x y w h offset &optional (radius 0f0) color)
  (core:push-rounded-rect canvas (+ x offset) (+ y offset) w h radius (or color (ink))))

(defun draw-default-button-chrome (canvas x y w h radius state)
  (let* ((theme theme:*theme*)
         (r (min (float radius 1f0) (* 0.5f0 w) (* 0.5f0 h)))
         (disabled (eq state :disabled))
         (pressed (eq state :pressed))
         (ring-color (if disabled (theme:theme-button-disabled theme) (theme:theme-button theme)))
         (inner-stroke (if (eq state :hover) 1.5f0 1f0))
         (inset 3.5f0)
         (iw (max 2f0 (- w (* 2f0 inset))))
         (ih (max 2f0 (- h (* 2f0 inset))))
         (ir (min (max 1f0 (- r 3f0)) (* 0.5f0 iw) (* 0.5f0 ih))))
    (core:push-rounded-rect canvas x y w h r (paper theme))
    (core:push-rounded-stroke canvas x y w h r 2.5f0 ring-color)
    (core:push-rounded-rect canvas (+ x inset) (+ y inset) iw ih ir
                            (if pressed (theme:theme-button theme) (paper theme)))
    (core:push-rounded-stroke canvas (+ x inset) (+ y inset) iw ih ir inner-stroke ring-color)))

(defun draw-push-button-chrome (canvas x y w h radius state)
  (let* ((theme theme:*theme*)
         (r (min (float radius 1f0) (* 0.5f0 w) (* 0.5f0 h)))
         (disabled (eq state :disabled))
         (pressed (eq state :pressed))
         (border (if disabled (theme:theme-button-disabled theme) (theme:theme-field-border theme)))
         (stroke (if (eq state :hover) 1.5f0 1f0)))
    (core:push-rounded-rect canvas x y w h r (if pressed (theme:theme-button theme) (paper theme)))
    (core:push-rounded-stroke canvas x y w h r stroke border)))

(defun draw-system-6-x (canvas x top size color)
  (let ((steps (max 1 (round (- size 4f0)))))
    (dotimes (i steps)
      (let ((px (+ x 1.5f0 i))
            (py (+ top 1.5f0 i))
            (py2 (- (+ top size -3f0) i)))
        (core:push-rect canvas px py 1.5f0 1.5f0 color)
        (core:push-rect canvas px py2 1.5f0 1.5f0 color)))))

(defun draw-triangle-down (canvas cx cy color)
  (loop :for i :from 0 :below 4
        :do (core:push-rect canvas (- cx (- 3 i)) (+ cy i) (+ 1 (* 2 (- 3 i))) 1f0 color)))

(defun draw-triangle-up (canvas cx cy color)
  (loop :for i :from 0 :below 4
        :do (core:push-rect canvas (- cx i) (+ cy i) (+ 1 (* 2 i)) 1f0 color)))

(defun draw-system-6-scrollbar (canvas x y h shown-fraction pos-fraction)
  (let* ((theme theme:*theme*)
         (w +scroll-width+)
         (fg (ink theme))
         (bg (paper theme))
         (stipple (theme:mix-colors bg fg 0.45)))
    (core:push-pattern canvas :checkerboard x y w h 0f0 bg stipple)
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 fg)
    (if (>= h 44f0)
        (let* ((cap w)
               (track-y (+ y cap))
               (track-h (- h (* 2f0 cap)))
               (bar (max 12f0 (* track-h shown-fraction)))
               (travel (max 0f0 (- track-h bar)))
               (pos (* travel pos-fraction)))
          (core:push-rect canvas x y w cap bg)
          (core:push-rounded-stroke canvas x y w cap 0f0 1f0 fg)
          (draw-triangle-up canvas (+ x (/ w 2f0) -0.5f0) (+ y 3.5f0) fg)
          (core:push-rect canvas x (+ y h (- cap)) w cap bg)
          (core:push-rounded-stroke canvas x (+ y h (- cap)) w cap 0f0 1f0 fg)
          (draw-triangle-down canvas (+ x (/ w 2f0) -0.5f0) (+ y h (- cap) 4f0) fg)
          (core:push-rect canvas x (+ track-y pos) w bar bg)
          (core:push-rounded-stroke canvas x (+ track-y pos) w bar 0f0 1f0 fg))
        (let* ((bar (max 10f0 (* h shown-fraction)))
               (travel (max 0f0 (- h bar)))
               (pos (* travel pos-fraction)))
          (core:push-rect canvas x (+ y pos) w bar bg)
          (core:push-rounded-stroke canvas x (+ y pos) w bar 0f0 1f0 fg)))))

(style:define-style system-6-style (style:default-style))

(defmethod style:style-scrollbar-inset ((style system-6-style))
  (declare (ignore style))
  +scroll-width+)

(defmethod style:paint-background ((style system-6-style) canvas width height theme)
  (declare (ignore style))
  (let* ((bg (theme:theme-background theme))
         (dot (theme:mix-colors bg (theme:theme-text theme) 0.08)))
    (core:push-rect canvas 0 0 width height bg)
    (core:push-pattern canvas :checkerboard 0 0 width height 0 bg dot)))

(defmethod style:paint-scrim ((style system-6-style) canvas x y w h)
  (declare (ignore style))
  (core:push-pattern canvas :checkerboard x y w h 0 #x00000090 #x00000000))

(defmethod style:paint-focus ((style system-6-style) canvas x y w h &key (radius 0f0))
  (declare (ignore style))
  (core:push-rounded-stroke canvas (- x 2f0) (- y 2f0) (+ w 4f0) (+ h 4f0)
                            (+ (float radius 1f0) 2f0) 1f0
                            (theme:theme-ring theme:*theme*) 2f0 2f0))

(defmethod style:paint-button-chrome ((style system-6-style) canvas x y w h &key (variant :primary) (state :normal) focused)
  (let* ((theme theme:*theme*)
         (radius (float (theme:theme-radius theme) 1f0)))
    (when focused
      (style:paint-focus style canvas x y w h :radius radius))
    (case variant
      (:primary (draw-default-button-chrome canvas x y w h radius state))
      (:secondary (draw-push-button-chrome canvas x y w h radius state))
      (:plain (case state
                (:hover (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink theme) 2f0 2f0))
                (:pressed (core:push-rect canvas x y w h (theme:theme-button theme))))))
    (cond ((eq state :disabled) (theme:theme-dim-text theme))
          ((eq state :pressed) (theme:theme-button-text theme))
          ((eq variant :primary) (theme:theme-button theme))
          (t (ink theme)))))

(defmethod style:paint-field-chrome ((style system-6-style) canvas x y w h &key focused invalid (enabled t))
  (let ((theme theme:*theme*)
        (fill (cond ((not enabled) (theme:theme-field-disabled theme:*theme*))
                    (invalid (theme:theme-field-invalid theme:*theme*))
                    (t (theme:theme-field-fill theme:*theme*)))))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (if invalid
        (core:push-pattern canvas :checkerboard x y w h 0 fill (theme:mix-colors fill (ink theme) 0.10))
        (core:push-rect canvas x y w h fill))
    (cond ((not enabled)
           (core:push-rounded-stroke canvas x y w h 0f0 1f0 (theme:theme-button-disabled theme) 2f0 2f0))
          ((or focused invalid)
           (core:push-rounded-stroke canvas x y w h 0f0 2f0 (theme:theme-field-border theme)))
          (t
           (core:push-rounded-stroke canvas x y w h 0f0 1f0 (theme:theme-field-border theme))))))

(defmethod style:paint-gutter-chrome ((style system-6-style) canvas x y width height)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (core:push-rect canvas x y width height (paper theme))
    (core:push-rect canvas (+ x width) y 1f0 height (theme:theme-field-border theme))))

(defmethod style:paint-slider ((style system-6-style) canvas x y w h &key (value 0f0) (variant :bar) (state :normal) focused (enabled t))
  (let* ((theme theme:*theme*)
         (thumb-x (+ x (/ widgets:+thumb-size+ 2f0) (* (max 1f0 (- w widgets:+thumb-size+)) value)))
         (middle (+ y (/ h 2f0))))
    (cond
      ((eq variant :line)
       (let* ((fg (if enabled (ink theme) (theme:theme-dim-text theme)))
              (bar 5f0) (tall 16f0)
              (tx (- thumb-x (/ bar 2f0)))
              (ty (- middle (/ tall 2f0))))
         (core:push-rect canvas x (- middle 0.5f0) w 1f0 fg)
         (core:push-rect canvas x (- middle 1f0) (max 0f0 (- thumb-x x)) 2f0 fg)
         (when focused
           (style:paint-focus style canvas tx ty bar tall :radius 0f0))
         (core:push-rect canvas tx ty bar tall (paper theme))
         (core:push-rounded-stroke canvas tx ty bar tall 0f0 1f0 fg)))
      (t
       (core:push-pattern canvas :checkerboard x (- middle 3f0) w 6f0 0f0
                          (paper theme) (theme:mix-colors (paper theme) (ink theme) 0.45))
       (when (> (- thumb-x x) 0f0)
         (core:push-rect canvas x (- middle 3f0) (- thumb-x x) 6f0 (theme:theme-thumb theme)))
       (core:push-rounded-stroke canvas x (- middle 3f0) w 6f0 0f0 1f0 (theme:theme-field-border theme))
       (let* ((tw 12f0) (th 16f0)
              (tx (- thumb-x (/ tw 2f0)))
              (ty (- middle (/ th 2f0)))
              (pressed (eq state :pressed)))
         (when focused
           (style:paint-focus style canvas tx ty tw th :radius 0f0))
         (draw-hard-shadow canvas tx ty tw th 1f0)
         (core:push-rect canvas tx ty tw th (if pressed (theme:theme-thumb theme) (paper theme)))
         (core:push-rounded-stroke canvas tx ty tw th 0f0 1f0 (ink theme))
         (core:push-rect canvas (+ tx 5.5f0) (+ ty 3f0) 1f0 (- th 6f0)
                         (if pressed (paper theme) (ink theme))))))))

(defmethod style:paint-progress ((style system-6-style) canvas x y w h &key (value 0f0))
  (declare (ignore style))
  (let* ((filled (* w value))
         (theme theme:*theme*))
    (core:push-pattern canvas :checkerboard x y w h 0f0
                       (paper theme) (theme:mix-colors (paper theme) (ink theme) 0.24))
    (when (> filled 0f0)
      (core:push-rect canvas (+ x 1f0) (+ y 1f0)
                      (max 0f0 (min (- w 2f0) (- filled 1f0)))
                      (max 0f0 (- h 2f0))
                      (theme:theme-thumb theme)))
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink theme))))

(defmethod style:paint-segments-chrome ((style system-6-style) canvas x y w h &key lefts widths count selected focused (enabled t))
  (let ((theme theme:*theme*))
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
          (core:push-rect canvas left y 1f0 h (ink theme)))))
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink theme))
    (values (ink theme) (theme:theme-button-text theme) (theme:theme-dim-text theme))))

(defmethod style:paint-tabs-chrome ((style system-6-style) canvas x y w h &key lefts widths count selected focused (enabled t) (rule t))
  (declare (ignore enabled))
  (let* ((theme theme:*theme*)
         (stipple (theme:mix-colors (paper theme) (ink theme) 0.12)))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (when rule
      (core:push-rect canvas x (+ y h -1f0) w 1f0 (ink theme)))
    (dotimes (i count)
      (let ((left (+ x (svref lefts i)))
            (width (svref widths i))
            (chosen (= i selected)))
        (cond
          ((not rule)
           (when chosen
             (core:push-rect canvas left y width h (theme:theme-row-selected theme))))
          (chosen
           (core:push-rect canvas left y width h (paper theme))
           (core:push-rect canvas left y width 2f0 (ink theme))
           (core:push-rect canvas left y 1f0 h (ink theme))
           (core:push-rect canvas (+ left width -1f0) y 1f0 h (ink theme)))
          (t
           (core:push-pattern canvas :checkerboard left (+ y 2f0) width (max 0f0 (- h 3f0)) 0f0 (paper theme) stipple)
           (core:push-rect canvas left (+ y 2f0) width 1f0 (ink theme))
           (core:push-rect canvas left (+ y 2f0) 1f0 (max 0f0 (- h 3f0)) (ink theme))
           (core:push-rect canvas (+ left width -1f0) (+ y 2f0) 1f0 (max 0f0 (- h 3f0)) (ink theme))))))
    (values (ink theme)
            (if rule (ink theme) (theme:theme-button-text theme))
            (theme:theme-dim-text theme))))

(defmethod style:paint-radio-indicator ((style system-6-style) canvas x y size &key selected (state :normal) focused (enabled t))
  (let* ((theme theme:*theme*)
         (r (* 0.5f0 size))
         (ring (if enabled (ink theme) (theme:theme-dim-text theme))))
    (when (and focused selected)
      (style:paint-focus style canvas x y size size :radius r))
    (core:push-rounded-rect canvas x y size size r (paper theme))
    (core:push-rounded-stroke canvas x y size size r (if (and selected (eq state :pressed)) 2f0 1f0) ring)
    (when selected
      (core:push-rounded-rect canvas (+ x 4.5f0) (+ y 4.5f0) 7f0 7f0 3.5f0 ring))))

(defmethod style:paint-checkbox-indicator ((style system-6-style) canvas x y size &key checked tick-style (state :normal) focused (enabled t))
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
         (draw-system-6-x canvas x y size fg))
       (values nil nil)))))

(defmethod style:paint-switch-control ((style system-6-style) canvas x y w h &key on (state :normal) focused (enabled t))
  (declare (ignore state))
  (let* ((theme theme:*theme*)
         (knob (- h 2f0))
         (fg (if enabled (ink theme) (theme:theme-dim-text theme))))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))
    (if on
        (core:push-rect canvas x y w h fg)
        (core:push-pattern canvas :checkerboard x y w h 0f0 (paper theme) (theme:mix-colors (paper theme) fg 0.42)))
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 fg)
    (let ((kx (if on (+ x w (- knob) -1f0) (+ x 1f0))))
      (core:push-rect canvas kx (+ y 1f0) knob knob (paper theme))
      (core:push-rounded-stroke canvas kx (+ y 1f0) knob knob 0f0 1f0 fg))))

(defmethod style:paint-dropdown-chrome ((style system-6-style) canvas x y w h &key (variant :popup) (state :normal) focused (enabled t) open double-arrow)
  (declare (ignore double-arrow))
  (let ((theme theme:*theme*))
    (case variant
      (:field
       (let ((fg (if enabled (ink theme) (theme:theme-dim-text theme))))
         (style:paint-field-chrome style canvas x y w h :focused focused :invalid nil :enabled enabled)
         (draw-triangle-down canvas (+ x w -12f0) (+ y (/ h 2f0) -2f0) fg)
         (values fg (+ x (theme:theme-field-padding-x theme)) (- w 30f0))))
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
              (fg (cond ((not enabled) (theme:theme-dim-text theme))
                        (inverted (theme:theme-button-text theme))
                        (t (ink theme)))))
         (when focused
           (style:paint-focus style canvas x y w h :radius 0f0))
         (when enabled
           (draw-hard-shadow canvas x y w h 2f0))
         (core:push-rect canvas x y w h (if inverted (ink theme) (paper theme)))
         (core:push-rounded-stroke canvas x y w h 0f0 1f0
                                   (if enabled (ink theme) (theme:theme-button-disabled theme)))
         (draw-triangle-down canvas (+ x w -12f0) (+ y (/ h 2f0) -2f0) fg)
         (values fg (+ x 8f0) (- w 32f0)))))))

(defmethod style:paint-menu-chrome ((style system-6-style) canvas x y w h)
  (declare (ignore style))
  (draw-hard-shadow canvas x y w h 2f0)
  (core:push-rect canvas x y w h (paper))
  (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink)))

(defmethod style:paint-menu-item-chrome ((style system-6-style) canvas x y w h &key highlighted)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (when highlighted
      (core:push-rect canvas x y w h (theme:theme-row-selected theme)))
    (let ((fg (if highlighted (theme:theme-button-text theme) (ink theme))))
      (values fg fg))))

(defmethod style:paint-scrollbar ((style system-6-style) canvas x y w h &key (shown-fraction 1f0) (position-fraction 0f0) (context :scroll))
  (declare (ignore style context))
  (draw-system-6-scrollbar canvas (+ x w (- +scroll-width+)) y h shown-fraction position-fraction))

(defmethod style:paint-list-row-chrome ((style system-6-style) canvas x y w h &key index selected)
  (declare (ignore style index))
  (let ((theme theme:*theme*))
    (when selected
      (core:push-rect canvas x y w h (theme:theme-row-selected theme)))
    (if selected (theme:theme-button-text theme) (ink theme))))

(defmethod style:paint-tooltip-chrome ((style system-6-style) canvas x y w h)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (draw-hard-shadow canvas x y w h 2f0)
    (core:push-rect canvas x y w h (theme:theme-tooltip theme))
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink theme))
    (theme:theme-tooltip-text theme)))

(defmethod style:paint-toast-chrome ((style system-6-style) canvas x y w h)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (draw-hard-shadow canvas x y w h 2f0 0f0 (theme:theme-button-disabled theme))
    (core:push-rect canvas x y w h (ink theme))
    (core:push-rounded-stroke canvas (+ x 2f0) (+ y 2f0) (max 0f0 (- w 4f0)) (max 0f0 (- h 4f0))
                              0f0 1f0 (paper theme))
    (paper theme)))

(defmethod style:paint-spinner ((style system-6-style) canvas x y w h &key (step 0) (steps 8))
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

(defmethod style:paint-splitter ((style system-6-style) canvas x y w h &key vertical (state :normal) focused)
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (strong (or focused (member state '(:hover :pressed))))
         (thick (if strong 2f0 1f0))
         (cx (+ x (/ w 2f0)))
         (cy (+ y (/ h 2f0)))
         (fg (ink theme)))
    (if vertical
        (core:push-rect canvas (- cx (/ thick 2f0)) y thick h fg)
        (core:push-rect canvas x (- cy (/ thick 2f0)) w thick fg))
    (core:push-rect canvas (- cx 2.5f0) (- cy 2.5f0) 5f0 5f0 (if strong fg (paper theme)))
    (core:push-rounded-stroke canvas (- cx 2.5f0) (- cy 2.5f0) 5f0 5f0 0f0 1f0 fg)))

(defmethod style:paint-panel-chrome ((style system-6-style) canvas x y w h &key (radius 0f0) color border-color (border-width 0f0) border-dash shadows)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (cond
      (color
       (core:push-rounded-rect canvas x y w h radius color)
       (style:paint-box-border canvas x y w h radius border-color border-width border-dash))
      (t
       (unless shadows
         (draw-hard-shadow canvas x y w h 2f0))
       (core:push-rect canvas x y w h (paper theme))
       (if (and border-color (plusp border-width))
           (style:paint-box-border canvas x y w h radius border-color border-width border-dash)
           (core:push-rounded-stroke canvas x y w h 0f0 1f0 (theme:theme-field-border theme)))))))

(defmethod style:paint-pressable-chrome ((style system-6-style) canvas x y w h &key (radius 0f0) color selected selected-color button-like
                                           (state :normal) focused (enabled t)
                                           border-color (border-width 0f0) border-dash shadows)
  (declare (ignore shadows))
  (let ((theme theme:*theme*))
    (when focused
      (style:paint-focus style canvas x y w h :radius (if button-like (theme:theme-radius theme) 0f0)))
    (cond
      (selected
       (core:push-rect canvas x y w h (or selected-color (theme:theme-row-selected theme)))
       (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink theme)))
      (button-like
       (draw-default-button-chrome canvas x y w h (theme:theme-radius theme) state))
      ((null color)
       (when enabled
         (draw-hard-shadow canvas x y w h 1f0))
       (core:push-rect canvas x y w h (if (eq state :pressed) (ink theme) (paper theme)))
       (core:push-rounded-stroke canvas x y w h 0f0 (if (eq state :hover) 1.5f0 1f0)
                                 (if enabled (ink theme) (theme:theme-button-disabled theme))))
      (t
       (let ((fill (case state
                     (:hover (theme:mix-colors color (ink theme) 0.08))
                     (:pressed (theme:mix-colors color (ink theme) 0.18))
                     (t color))))
         (core:push-rounded-rect canvas x y w h radius fill))))
    (style:paint-box-border canvas x y w h radius border-color border-width border-dash)))

(defmethod style:paint-popover-chrome ((style system-6-style) canvas x y w h)
  (declare (ignore style))
  (draw-hard-shadow canvas x y w h 3f0)
  (core:push-rect canvas x y w h (paper))
  (core:push-rounded-stroke canvas x y w h 0f0 1f0 (ink)))

(defmethod style:paint-dialog-chrome ((style system-6-style) canvas x y w h)
  (declare (ignore style))
  (let ((fg (ink))
        (bg (paper)))
    (draw-hard-shadow canvas x y w h 3f0)
    (core:push-rect canvas x y w h bg)
    (core:push-rounded-stroke canvas x y w h 0f0 1f0 fg)
    (core:push-rounded-stroke canvas (+ x 3f0) (+ y 3f0) (max 0f0 (- w 6f0)) (max 0f0 (- h 6f0))
                              0f0 2f0 fg)))

(defmethod style:paint-divider ((style system-6-style) canvas x y w h &key vertical color)
  (declare (ignore style vertical))
  (core:push-rect canvas x y w h (or color (ink))))

(defmethod style:paint-tree-focus ((style system-6-style) canvas x y w h)
  (style:paint-focus style canvas x y w h :radius 0f0))

(defmethod style:paint-tree-row ((style system-6-style) canvas x y w h &key selected (state :normal) (disclosure :none) disclosure-x)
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
