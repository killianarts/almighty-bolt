(defpackage #:almighty-bolt/ui/studio
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:style #:almighty-bolt/ui/style))
  (:export #:studio-style))

(in-package #:almighty-bolt/ui/studio)

;;; The look of the studio's own widgets, for any app: hairlines in place of fills, small corners, what
;;; is chosen turned the other way round (the background's colour on the text's), tabs that are words
;;; over a line, sliders that are a line with an upright bar, chevrons, and soft shadows only under
;;; what floats.

(defun line-color (theme)
  "The colour of a line between parts, fainter than a control's edge."
  (theme:theme-row-hover theme))

(defun small-radius (theme)
  "The radius of what is just inside a control's edge."
  (max 0f0 (- (float (theme:theme-radius theme) 1f0) 1f0)))

(defun draw-box (canvas x y w h radius fill edge &optional (edge-width 1f0))
  (core:push-rounded-rect canvas x y w h radius fill)
  (core:push-rounded-stroke canvas x y w h radius edge-width edge))

(defun draw-floating-box (canvas x y w h)
  "What floats over the rest (a menu, a popover, a dialog): a panel with an edge and a soft shadow."
  (let* ((theme theme:*theme*)
         (radius (float (theme:theme-radius theme) 1f0)))
    (core:push-shadow canvas x (+ y 8f0) w h radius 24f0 #x00000073)
    (draw-box canvas x y w h radius (theme:theme-panel theme) (theme:theme-field-border theme))))

(defun draw-chevron (canvas cx cy color &optional right)
  "A chevron 9 points across with its middle at CX, CY, pointing down, or to the RIGHT."
  (loop :for i :from 0 :below 9
        :for along := (* i 0.5f0)
        :do (if right
                (let ((x (+ cx -2.25f0 along)))
                  (core:push-rect canvas x (+ cy -4.5f0 along) 0.5f0 1.5f0 color)
                  (core:push-rect canvas x (- cy -3f0 along) 0.5f0 1.5f0 color))
                (let ((y (+ cy -2.25f0 along)))
                  (core:push-rect canvas (+ cx -4.5f0 along) y 1.5f0 0.5f0 color)
                  (core:push-rect canvas (- cx -3f0 along) y 1.5f0 0.5f0 color)))))

(defun edge-color (theme state &key focused (enabled t))
  "The colour of the edge of a control in STATE."
  (cond ((not enabled) (line-color theme))
        (focused (theme:theme-ring theme))
        ((member state '(:hover :pressed)) (theme:theme-dim-text theme))
        (t (theme:theme-field-border theme))))

(defun strong-enough-p (color ground)
  "True if a line of COLOR can be made out on GROUND (WCAG's 3 to 1 for what is not text)."
  (>= (theme:contrast-ratio color ground) 3))

(style:define-style studio-style (style:default-style))

(defmethod style:paint-focus ((style studio-style) canvas x y w h &key (radius 0f0))
  (declare (ignore style))
  (core:push-rounded-stroke canvas (- x 2f0) (- y 2f0) (+ w 4f0) (+ h 4f0) (+ radius 2f0) 1f0
                            (theme:theme-ring theme:*theme*)))

(defmethod style:paint-button-chrome ((style studio-style) canvas x y w h &key (variant :primary) (state :normal) focused)
  (let* ((theme theme:*theme*)
         (radius (float (theme:theme-radius theme) 1f0))
         (disabled (eq state :disabled)))
    (when focused
      (style:paint-focus style canvas x y w h :radius radius))
    (ecase variant
      (:primary (core:push-rounded-rect canvas x y w h radius (theme:button-color theme state)))
      (:secondary
       (draw-box canvas x y w h radius
                 (case state
                   (:hover (theme:theme-row-hover theme))
                   (:pressed (theme:mix-colors (theme:theme-background theme)
                                               (theme:theme-text theme) 0.25))
                   (t (theme:theme-background theme)))
                 (if disabled (line-color theme) (theme:theme-field-border theme))))
      (:plain
       (when (member state '(:hover :pressed))
         (let ((side (theme:theme-button-padding-x theme))
               (thick (if (eq state :pressed) 2f0 1f0)))
           (core:push-rect canvas (+ x side) (+ y h -4f0) (max 0f0 (- w (* 2f0 side))) thick
                           (theme:theme-text theme))))))
    (cond (disabled (theme:theme-dim-text theme))
          ((eq variant :primary) (theme:theme-button-text theme))
          (t (theme:theme-text theme)))))

(defmethod style:paint-field-chrome ((style studio-style) canvas x y w h &key focused invalid (enabled t))
  (let* ((theme theme:*theme*)
         (radius (float (theme:theme-radius theme) 1f0))
         (fill (if enabled (theme:theme-field-fill theme) (theme:theme-field-disabled theme)))
         (wrong (theme:theme-field-invalid theme))
         (edged (and invalid (strong-enough-p wrong fill))))
    (when (and invalid focused)
      (style:paint-focus style canvas x y w h :radius radius))
    (draw-box canvas x y w h radius
              (if (and invalid (not edged)) wrong fill)
              (if edged wrong (edge-color theme :normal :focused focused :enabled enabled)))))

(defmethod style:paint-gutter-chrome ((style studio-style) canvas x y width height)
  (declare (ignore style))
  (core:push-rect canvas (+ x width) y 1f0 height (line-color theme:*theme*)))

(defmethod style:paint-slider ((style studio-style) canvas x y w h &key (value 0f0) (variant :bar) (state :normal) focused (enabled t))
  (declare (ignore variant))
  (let* ((theme theme:*theme*)
         (ink (if enabled (theme:theme-thumb theme) (theme:theme-dim-text theme)))
         (thumb-x (+ x (/ widgets:+thumb-size+ 2f0) (* (max 1f0 (- w widgets:+thumb-size+)) value)))
         (middle (+ y (/ h 2f0)))
         (bar (if (eq state :pressed) 5f0 3f0))
         (tall 16f0)
         (left (- thumb-x (/ bar 2f0)))
         (top (- middle (/ tall 2f0))))
    (core:push-rect canvas x (- middle 0.5f0) w 1f0 (theme:theme-field-border theme))
    (core:push-rect canvas x (- middle 1f0) (- thumb-x x) 2f0 ink)
    (when focused
      (style:paint-focus style canvas left top bar tall))
    (core:push-rect canvas left top bar tall ink)))

(defmethod style:paint-progress ((style studio-style) canvas x y w h &key (value 0f0))
  (declare (ignore style))
  (let ((theme theme:*theme*)
        (top (+ y (/ (- h 4f0) 2f0))))
    (core:push-rect canvas x top w 4f0 (line-color theme))
    (when (plusp value)
      (core:push-rect canvas x top (* w (min 1f0 value)) 4f0 (theme:theme-thumb theme)))))

(defmethod style:paint-checkbox-indicator ((style studio-style) canvas x y size &key checked tick-style (state :normal) focused (enabled t))
  (declare (ignore tick-style))
  (let* ((theme theme:*theme*)
         (radius (small-radius theme)))
    (when focused
      (style:paint-focus style canvas x y size size :radius radius))
    (cond
      (checked
       (core:push-rounded-rect canvas x y size size radius
                               (if enabled (theme:theme-button theme) (theme:theme-button-disabled theme)))
       (values t (if enabled (theme:theme-button-text theme) (theme:theme-dim-text theme))))
      (t
       (draw-box canvas x y size size radius
                 (if enabled (theme:theme-field-fill theme) (theme:theme-field-disabled theme))
                 (edge-color theme state :enabled enabled))
       (values nil nil)))))

(defmethod style:paint-radio-indicator ((style studio-style) canvas x y size &key selected (state :normal) focused (enabled t))
  (declare (ignore state))
  (let* ((theme theme:*theme*)
         (ink (if enabled (theme:theme-row-selected theme) (theme:theme-dim-text theme))))
    (when (and focused selected)
      (style:paint-focus style canvas x y size size :radius (/ size 2f0)))
    (draw-box canvas x y size size (/ size 2f0)
              (if enabled (theme:theme-field-fill theme) (theme:theme-field-disabled theme))
              (if selected ink (edge-color theme :normal :enabled enabled)))
    (when selected
      (core:push-rounded-rect canvas (+ x 4f0) (+ y 4f0) (- size 8f0) (- size 8f0)
                              (/ (- size 8f0) 2f0) ink))))

(defmethod style:paint-switch-control ((style studio-style) canvas x y w h &key on (state :normal) focused (enabled t))
  (let* ((theme theme:*theme*)
         (radius (min (/ h 2f0) (float (theme:theme-radius theme) 1f0)))
         (knob (- h 6f0)))
    (when focused
      (style:paint-focus style canvas x y w h :radius radius))
    (if on
        (core:push-rounded-rect canvas x y w h radius
                                (if enabled (theme:theme-button theme) (theme:theme-button-disabled theme)))
        (draw-box canvas x y w h radius
                  (if enabled (theme:theme-field-fill theme) (theme:theme-field-disabled theme))
                  (edge-color theme state :enabled enabled)))
    (core:push-rounded-rect canvas (if on (+ x w (- knob) -3f0) (+ x 3f0)) (+ y 3f0) knob knob
                            (max 0f0 (- radius 2f0))
                            (cond ((not enabled) (if on (theme:theme-dim-text theme)
                                                     (theme:theme-button-disabled theme)))
                                  (on (theme:theme-button-text theme))
                                  (t (theme:theme-dim-text theme))))))

(defmethod style:paint-segments-chrome ((style studio-style) canvas x y w h &key lefts widths count selected focused (enabled t))
  (let* ((theme theme:*theme*)
         (radius (float (theme:theme-radius theme) 1f0)))
    (when focused
      (style:paint-focus style canvas x y w h :radius radius))
    (draw-box canvas x y w h radius (theme:theme-background theme)
              (edge-color theme :normal :enabled enabled))
    (dotimes (i count)
      (let ((left (+ x (svref lefts i)))
            (width (svref widths i)))
        (cond ((= i selected)
               (core:push-rounded-rect canvas (+ left 2f0) (+ y 2f0) (- width 4f0) (- h 4f0)
                                       (max 0f0 (- radius 2f0))
                                       (if enabled (theme:theme-row-selected theme)
                                           (theme:theme-button-disabled theme))))
              ((and (plusp i) (/= (1- i) selected))
               (core:push-rect canvas left (+ y 6f0) 1f0 (- h 12f0) (line-color theme))))))
    (values (theme:theme-text theme) (theme:theme-button-text theme) (theme:theme-dim-text theme))))

(defmethod style:paint-tabs-chrome ((style studio-style) canvas x y w h &key lefts widths count selected focused (enabled t) (rule t))
  (let ((theme theme:*theme*))
    (when rule
      (core:push-rect canvas x (+ y h -1f0) w 1f0 (line-color theme)))
    (when (<= 0 selected (1- count))
      (let ((left (+ x (svref lefts selected)))
            (width (svref widths selected)))
        (core:push-rect canvas (+ left 4f0) (+ y h -2f0) (- width 8f0) 2f0
                        (if enabled (theme:theme-row-selected theme) (theme:theme-dim-text theme)))
        (when focused
          (style:paint-focus style canvas (+ left 4f0) (+ y 3f0) (- width 8f0) (max 0f0 (- h 9f0))
                             :radius 0f0))))
    (values (theme:theme-dim-text theme) (theme:theme-text theme) (theme:theme-dim-text theme))))

(defmethod style:paint-dropdown-chrome ((style studio-style) canvas x y w h &key (variant :popup) (state :normal) focused (enabled t) open double-arrow)
  (declare (ignore double-arrow))
  (let* ((theme theme:*theme*)
         (radius (float (theme:theme-radius theme) 1f0))
         (color (if enabled (theme:theme-text theme) (theme:theme-dim-text theme))))
    (case variant
      (:plain
       (when focused
         (style:paint-focus style canvas x y w h :radius 0f0))
       (when (and enabled (or open (member state '(:hover :pressed))))
         (core:push-rect canvas x (+ y h -1f0) w 1f0 color))
       (values color x w))
      (t
       (when focused
         (style:paint-focus style canvas x y w h :radius radius))
       (draw-box canvas x y w h radius
                 (if enabled (theme:theme-field-fill theme) (theme:theme-field-disabled theme))
                 (edge-color theme state :focused open :enabled enabled))
       (draw-chevron canvas (+ x w -16f0) (+ y (/ h 2f0)) color)
       (if (eq variant :field)
           (values color (+ x (theme:theme-field-padding-x theme)) (- w 40f0))
           (values color (+ x (theme:theme-button-padding-x theme)) (- w 44f0)))))))

(defmethod style:paint-menu-chrome ((style studio-style) canvas x y w h)
  (declare (ignore style))
  (draw-floating-box canvas x y w h))

(defmethod style:paint-menu-item-chrome ((style studio-style) canvas x y w h &key highlighted)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (when highlighted
      (core:push-rounded-rect canvas x y w h (max 0f0 (- (small-radius theme) 1f0))
                              (theme:theme-row-selected theme)))
    (let ((color (if highlighted (theme:theme-button-text theme) (theme:theme-text theme))))
      (values color color))))

(defmethod style:paint-list-row-chrome ((style studio-style) canvas x y w h &key index selected)
  (declare (ignore style index))
  (let ((theme theme:*theme*))
    (when selected
      (core:push-rounded-rect canvas x y w h (small-radius theme) (theme:theme-row-selected theme)))
    (if selected (theme:theme-button-text theme) (theme:theme-text theme))))

(defmethod style:paint-tooltip-chrome ((style studio-style) canvas x y w h)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (core:push-rounded-rect canvas x y w h (small-radius theme) (theme:theme-tooltip theme))
    (theme:theme-tooltip-text theme)))

(defmethod style:paint-toast-chrome ((style studio-style) canvas x y w h)
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (radius (float (theme:theme-radius theme) 1f0)))
    (core:push-shadow canvas x (+ y 8f0) w h radius 24f0 #x00000073)
    (core:push-rounded-rect canvas x y w h radius (theme:theme-tooltip theme))
    (theme:theme-tooltip-text theme)))

(defmethod style:paint-spinner ((style studio-style) canvas x y w h &key (step 0) (steps 8))
  (declare (ignore style))
  (let* ((size (min w h))
         (square (max 2f0 (- (/ size 3f0) 2f0)))
         (pitch (/ (- size square) 2f0))
         (left (+ x (/ (- w size) 2f0)))
         (top (+ y (/ (- h size) 2f0)))
         (ink (theme:theme-text theme:*theme*)))
    (loop :for (column . row) :in '((0 . 0) (1 . 0) (2 . 0) (2 . 1) (2 . 2) (1 . 2) (0 . 2) (0 . 1))
          :for i :from 0
          :for behind := (mod (- (floor (* step 8) steps) i) 8)
          :do (core:push-rect canvas (+ left (* column pitch)) (+ top (* row pitch)) square square
                              (theme:with-alpha ink (max 40 (- 255 (* behind 36))))))))

(defmethod style:paint-splitter ((style studio-style) canvas x y w h &key vertical (state :normal) focused)
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (strong (or focused (member state '(:hover :pressed))))
         (thick (if strong 2f0 1f0))
         (color (cond (focused (theme:theme-ring theme))
                      (strong (theme:theme-dim-text theme))
                      (t (theme:theme-field-border theme)))))
    (if vertical
        (core:push-rect canvas (+ x (/ (- w thick) 2f0)) y thick h color)
        (core:push-rect canvas x (+ y (/ (- h thick) 2f0)) w thick color))))

(defmethod style:paint-pressable-chrome ((style studio-style) canvas x y w h &key (radius 0f0) color selected selected-color button-like
                                           (state :normal) focused (enabled t)
                                           border-color (border-width 0f0) border-dash shadows)
  (declare (ignore enabled))
  (style:paint-box-shadows canvas x y w h radius shadows)
  (let* ((theme theme:*theme*)
         (base (or color (theme:theme-background theme)))
         (fill (cond (selected (or selected-color (theme:theme-row-selected theme)))
                     (button-like (theme:button-color theme state))
                     (t (case state
                          (:hover (theme:mix-colors base (theme:theme-text theme) 0.08))
                          (:pressed (theme:mix-colors base (theme:theme-text theme) 0.16))
                          (t base))))))
    (when focused
      (style:paint-focus style canvas x y w h :radius radius))
    (core:push-rounded-rect canvas x y w h radius fill)
    (cond (border-color
           (style:paint-box-border canvas x y w h radius border-color border-width border-dash))
          ((not (or color selected button-like))
           (core:push-rounded-stroke canvas x y w h radius 1f0 (line-color theme))))))

(defmethod style:paint-popover-chrome ((style studio-style) canvas x y w h)
  (declare (ignore style))
  (draw-floating-box canvas x y w h))

(defmethod style:paint-dialog-chrome ((style studio-style) canvas x y w h)
  (declare (ignore style))
  (draw-floating-box canvas x y w h))

(defmethod style:paint-divider ((style studio-style) canvas x y w h &key vertical color)
  (declare (ignore style vertical color))
  (core:push-rect canvas x y w h (line-color theme:*theme*)))

(defmethod style:paint-tree-focus ((style studio-style) canvas x y w h)
  (style:paint-focus style canvas x y w h :radius (float (theme:theme-radius theme:*theme*) 1f0)))

(defmethod style:paint-tree-row ((style studio-style) canvas x y w h &key selected (state :normal) (disclosure :none) disclosure-x)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (cond (selected
           (core:push-rounded-rect canvas x y w h (small-radius theme) (theme:theme-row-selected theme)))
          ((member state '(:hover :pressed))
           (core:push-rounded-rect canvas x y w h (small-radius theme) (theme:theme-row-hover theme))))
    (unless (eq disclosure :none)
      (draw-chevron canvas disclosure-x (+ y (/ h 2f0))
                    (if selected (theme:theme-button-text theme) (theme:theme-dim-text theme))
                    (eq disclosure :collapsed)))))
