(defpackage #:almighty-bolt/ui/aqua
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:style #:almighty-bolt/ui/style))
  (:export #:aqua-style))

(in-package #:almighty-bolt/ui/aqua)

;;; Classic Mac OS X Aqua widget style. Every colour ramp is derived from THEME:*THEME* so the
;;; built-in :aqua theme renders authentic Aqua blue while derived themes (e.g. Graphite Aqua with
;;; :accent "#6C7D8E") tint harmoniously.

(defconstant +white+ #xFFFFFFFF)
(defconstant +black+ #x000000FF)

(defun aqua-pinstripe-colors (theme)
  "Return the light and darker alternating pinstripe colours derived from THEME's background."
  (let* ((bg (theme:theme-background theme))
         (dark (< (theme:contrast-ratio bg +black+) (theme:contrast-ratio bg +white+))))
    (if dark
        (values (theme:mix-colors bg +white+ 0.04)
                (theme:mix-colors bg +black+ 0.14))
        (values (theme:mix-colors bg +white+ 0.30)
                (theme:mix-colors bg +black+ 0.045)))))

(defun draw-gloss-capsule (canvas x y w h r top-alpha bottom-alpha)
  "Draw the curved upper glass specular highlight inside an Aqua capsule."
  (let* ((inset-x (max 2.5f0 (* r 0.34f0)))
         (gw (max 0f0 (- w (* 2f0 inset-x))))
         (gh (max 2f0 (* 0.38f0 (- h 2f0))))
         (gr (min (max 1f0 (- r 1.5f0)) (* 0.5f0 gh))))
    (when (and (> gw 2f0) (> h 4f0))
      (core:push-rounded-gradient canvas (+ x inset-x) (+ y 1.25f0) gw gh gr
                                  (theme:with-alpha +white+ top-alpha)
                                  (theme:with-alpha +white+ bottom-alpha)))))

(defun draw-aqua-gel (canvas x y w h radius base state &key (shadow t))
  "Draw a glossy Mac OS X Aqua gel capsule filled from BASE in STATE."
  (let* ((r (min (float radius 1f0) (* 0.5f0 w) (* 0.5f0 h)))
         (theme theme:*theme*))
    (cond
      ((eq state :disabled)
       (let ((dis (theme:theme-button-disabled theme)))
         (core:push-rounded-gradient canvas x y w h r
                                     (theme:mix-colors dis +white+ 0.35)
                                     (theme:mix-colors dis +white+ 0.08))
         (draw-gloss-capsule canvas x y w h r 110 18)
         (core:push-rounded-stroke canvas x y w h r 1f0
                                   (theme:mix-colors dis +black+ 0.22))))
      (t
       (let* ((c (case state
                   (:hover (theme:mix-colors base +white+ 0.12))
                   (:pressed (theme:mix-colors base +black+ 0.18))
                   (t base)))
              (top (theme:mix-colors c +black+ 0.30))
              (bottom (theme:mix-colors c +white+ 0.34))
              (rim (theme:mix-colors c +black+ 0.44))
              (glow-h (max 2f0 (* 0.34f0 (- h 2f0))))
              (glow-w (max 0f0 (- w 3f0)))
              (glow-r (min (max 1f0 (- r 1.5f0)) (* 0.5f0 glow-h))))
         (when shadow
           (core:push-shadow canvas x (+ y 1f0) w h r 2.5f0 #x00000038))
         (core:push-rounded-gradient canvas x y w h r top bottom)
         (when (and (> glow-w 2f0) (> h 6f0))
           (core:push-rounded-gradient canvas (+ x 1.5f0) (- (+ y h) glow-h 1.25f0)
                                       glow-w glow-h glow-r
                                       (theme:with-alpha (theme:mix-colors c +white+ 0.50) 0)
                                       (theme:with-alpha (theme:mix-colors c +white+ 0.68) 92)))
         (draw-gloss-capsule canvas x y w h r (if (eq state :pressed) 130 180) 14)
         (core:push-rounded-stroke canvas x y w h r 1f0 rim))))))

(defun draw-aqua-pearl (canvas x y w h radius state &key (shadow t))
  "Draw a classic Mac OS X white/silver gel pearl control."
  (let* ((r (min (float radius 1f0) (* 0.5f0 w) (* 0.5f0 h)))
         (theme theme:*theme*))
    (cond
      ((eq state :pressed)
       (draw-aqua-gel canvas x y w h r (theme:theme-button theme) :pressed :shadow shadow))
      ((eq state :disabled)
       (let ((dis (theme:mix-colors (theme:theme-panel theme) (theme:theme-field-border theme) 0.14)))
         (core:push-rounded-gradient canvas x y w h r
                                     (theme:mix-colors dis +white+ 0.35)
                                     dis)
         (core:push-rounded-stroke canvas x y w h r 1f0 #xC4C8CEFF)))
      (t
       (let* ((hover (eq state :hover))
              (top #xFFFFFFFF)
              (bottom (if hover #xE8ECF4FF #xDFE3EAFF))
              (rim (if hover #x787F8AFF #x90959EFF))
              (glow-h (max 2f0 (* 0.40f0 (- h 2f0))))
              (glow-w (max 0f0 (- w 3f0)))
              (glow-r (min (max 1f0 (- r 1.5f0)) (* 0.5f0 glow-h))))
         (when shadow
           (core:push-shadow canvas x (+ y 1f0) w h r 2f0 #x00000028))
         (core:push-rounded-gradient canvas x y w h r top bottom)
         (when (and (> glow-w 2f0) (> h 6f0))
           (core:push-rounded-gradient canvas (+ x 1.5f0) (- (+ y h) glow-h 1.25f0)
                                       glow-w glow-h glow-r #xFFFFFF00 #xFFFFFFAA))
         (draw-gloss-capsule canvas x y w h r 232 42)
         (core:push-rounded-stroke canvas x y w h r 1f0 rim))))))

(defun draw-aqua-recessed-box (style canvas x y w h radius fill focused &key border-color)
  "Draw a classic Mac OS X sunken well for text inputs and list boxes."
  (let* ((theme theme:*theme*)
         (r (min (float radius 1f0) (* 0.5f0 w) (* 0.5f0 h)))
         (border (or border-color (theme:theme-field-border theme))))
    (when focused
      (style:paint-focus style canvas x y w h :radius r))
    (when (> w 4f0)
      (core:push-rect canvas (+ x 1f0) (+ y h) (- w 2f0) 1f0 #xFFFFFF98))
    (core:push-rounded-rect canvas x y w h r fill)
    (let ((sh (min 4.5f0 (max 0f0 (- h 2f0)))))
      (when (and (> w 4f0) (> sh 1f0))
        (core:push-rounded-gradient canvas (+ x 1f0) (+ y 1f0) (- w 2f0) sh (max 0f0 (- r 1f0))
                                    #x0000002C #x00000000)))
    (core:push-rounded-stroke canvas x y w h r 1f0 border)
    (when (> w (* 2f0 (+ r 1f0)))
      (core:push-rect canvas (+ x r) y (- w (* 2f0 r)) 1f0 (theme:mix-colors border +black+ 0.22)))))

(defun draw-joined-aqua-bar (style canvas x y w h radius lefts widths count selected focused enabled)
  (let* ((theme theme:*theme*)
         (bar-state (if enabled :normal :disabled)))
    (when focused
      (style:paint-focus style canvas x y w h :radius radius))
    (draw-aqua-pearl canvas x y w h radius bar-state)
    (when (<= 0 selected (1- count))
      (let ((sl (+ x (svref lefts selected)))
            (sw (svref widths selected)))
        (core:push-clip canvas sl y sw h)
        (draw-aqua-gel canvas x y w h radius (theme:theme-button theme) bar-state :shadow nil)
        (core:push-unclip canvas)))
    (dotimes (i count)
      (let ((left (+ x (svref lefts i)))
            (width (svref widths i)))
        (when (and (plusp i) (/= i selected) (/= (1- i) selected))
          (core:push-rect canvas left (+ y 2f0) 1f0 (max 0f0 (- h 4f0)) #xB4B9C2FF))
        (when (and (plusp i) (= i selected))
          (core:push-rect canvas left (+ y 1f0) 1f0 (max 0f0 (- h 2f0))
                          (theme:mix-colors (theme:theme-button theme) +black+ 0.32)))
        (when (and (< i (1- count)) (= i selected))
          (core:push-rect canvas (+ left width -1f0) (+ y 1f0) 1f0 (max 0f0 (- h 2f0))
                          (theme:mix-colors (theme:theme-button theme) +black+ 0.32)))))
    (values (theme:theme-text theme) (theme:theme-button-text theme) (theme:theme-dim-text theme))))

(defun draw-down-chevron (canvas cx cy color)
  (loop :for i :from 0 :below 4
        :do (core:push-rect canvas (- cx (- 3 i)) (+ cy i) 1.5f0 1f0 color)
            (core:push-rect canvas (+ cx (- 3 i) -0.5f0) (+ cy i) 1.5f0 1f0 color)))

(defun draw-double-chevrons (canvas cx cy color)
  (loop :for i :from 0 :below 4
        :do (core:push-rect canvas (- cx i) (- cy 2 (- 3 i)) (+ 1 (* 2 i)) 1f0 color)
            (core:push-rect canvas (- cx i) (+ cy 2 (- 3 i)) (+ 1 (* 2 i)) 1f0 color)))

(defun draw-aqua-scrollbar-thumb (canvas x y w h)
  (let* ((r (* 0.5f0 w))
         (base (theme:theme-thumb theme:*theme*)))
    (core:push-rounded-gradient canvas x y w h r
                                (theme:mix-colors base +white+ 0.34)
                                (theme:mix-colors base +black+ 0.08))
    (core:push-rounded-stroke canvas x y w h r 0.75f0 (theme:mix-colors base +black+ 0.32))))

(style:define-style aqua-style (style:default-style))

(defmethod style:style-scrollbar-inset ((style aqua-style))
  (declare (ignore style))
  10f0)

(defmethod style:paint-background ((style aqua-style) canvas width height theme)
  (declare (ignore style))
  (multiple-value-bind (light dark) (aqua-pinstripe-colors theme)
    (core:push-rect canvas 0 0 width height (theme:theme-background theme))
    (core:push-pattern canvas :pinstripe 0 0 width height 0 light dark)))

(defmethod style:paint-focus ((style aqua-style) canvas x y w h &key (radius 0f0))
  (declare (ignore style))
  (let ((ring (theme:theme-ring theme:*theme*)))
    (core:push-shadow canvas (- x 1f0) (- y 1f0) (+ w 2f0) (+ h 2f0) (+ radius 1f0)
                      4.5f0 (theme:with-alpha ring 185))
    (core:push-rounded-stroke canvas (- x 1.5f0) (- y 1.5f0) (+ w 3f0) (+ h 3f0)
                              (+ radius 1.5f0) 1.5f0 (theme:with-alpha ring 215))))

(defmethod style:paint-button-chrome ((style aqua-style) canvas x y w h &key (variant :primary) (state :normal) focused)
  (let* ((theme theme:*theme*)
         (radius (min (* 0.5f0 h) (max 9f0 (float (theme:theme-radius theme) 1f0)))))
    (when focused
      (style:paint-focus style canvas x y w h :radius radius))
    (case variant
      (:primary (draw-aqua-gel canvas x y w h radius (theme:theme-button theme) state))
      (:secondary (draw-aqua-pearl canvas x y w h radius state))
      (:plain (case state
                (:hover (draw-aqua-pearl canvas x y w h radius :normal :shadow nil))
                (:pressed (draw-aqua-gel canvas x y w h radius (theme:theme-button theme) :pressed :shadow nil)))))
    (cond ((eq state :disabled) (theme:theme-dim-text theme))
          ((or (eq variant :primary) (eq state :pressed)) (theme:theme-button-text theme))
          (t (theme:theme-text theme)))))

(defmethod style:paint-field-chrome ((style aqua-style) canvas x y w h &key focused invalid (enabled t))
  (let ((theme theme:*theme*))
    (draw-aqua-recessed-box style canvas x y w h
                            (min 3f0 (float (theme:theme-radius theme) 1f0))
                            (cond ((not enabled) (theme:theme-field-disabled theme))
                                  (invalid (theme:theme-field-invalid theme))
                                  (t (theme:theme-field-fill theme)))
                            focused
                            :border-color (and invalid #xC94A4AFF))))

(defmethod style:paint-gutter-chrome ((style aqua-style) canvas x y width height)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (core:push-rect canvas x y width height
                    (theme:mix-colors (theme:theme-field-fill theme) (theme:theme-accent theme) 0.05))
    (core:push-rect canvas (+ x width) y 1f0 height
                    (theme:mix-colors (theme:theme-field-border theme) (theme:theme-field-fill theme) 0.35))))

(defmethod style:paint-slider ((style aqua-style) canvas x y w h &key (value 0f0) (variant :bar) (state :normal) focused (enabled t))
  (let* ((theme theme:*theme*)
         (thumb-x (+ x (/ widgets:+thumb-size+ 2f0) (* (max 1f0 (- w widgets:+thumb-size+)) value)))
         (middle (+ y (/ h 2f0))))
    (cond
      ((eq variant :line)
       (let ((accent (if enabled (theme:theme-button theme) (theme:theme-dim-text theme)))
             (bar 5f0) (tall 16f0))
         (core:push-rounded-rect canvas x (- middle 1f0) w 2f0 1f0
                                 (theme:mix-colors (theme:theme-field-border theme) +black+ 0.12))
         (core:push-rounded-rect canvas x (- middle 1f0) (max 0f0 (- thumb-x x)) 2f0 1f0 accent)
         (when focused
           (style:paint-focus style canvas (- thumb-x (/ bar 2f0)) (- middle (/ tall 2f0)) bar tall :radius 2.5f0))
         (draw-aqua-pearl canvas (- thumb-x (/ bar 2f0)) (- middle (/ tall 2f0)) bar tall 2.5f0 state)))
      (t
       (core:push-rect canvas (+ x 3f0) (+ middle 3f0) (max 0f0 (- w 6f0)) 1f0 #xFFFFFFB0)
       (core:push-rounded-gradient canvas x (- middle 3f0) w 6f0 3f0
                                   (theme:mix-colors (theme:theme-track theme) +black+ 0.16)
                                   (theme:mix-colors (theme:theme-track theme) +white+ 0.40))
       (core:push-rounded-stroke canvas x (- middle 3f0) w 6f0 3f0 1f0
                                 (theme:mix-colors (theme:theme-field-border theme) +black+ 0.10))
       (let ((filled (- thumb-x x)))
         (when (> filled 4f0)
           (draw-aqua-gel canvas x (- middle 3f0) filled 6f0 3f0
                          (theme:theme-button theme) (if enabled :normal :disabled) :shadow nil)))
       (let* ((ts widgets:+thumb-size+)
              (tx (- thumb-x (/ ts 2f0)))
              (ty (- middle (/ ts 2f0)))
              (tr (/ ts 2f0)))
         (when focused
           (style:paint-focus style canvas tx ty ts ts :radius tr))
         (if (member state '(:hover :pressed))
             (draw-aqua-gel canvas tx ty ts ts tr (theme:theme-button theme) state)
             (draw-aqua-pearl canvas tx ty ts ts tr state))
         (core:push-rounded-rect canvas (+ tx 5.5f0) (+ ty 2.75f0) 5f0 2.5f0 1.25f0 #xFFFFFFC8))))))

(defmethod style:paint-progress ((style aqua-style) canvas x y w h &key (value 0f0))
  (declare (ignore style))
  (let* ((r (* 0.5f0 h))
         (filled (* w value))
         (theme theme:*theme*))
    (when (> w (* 2f0 r))
      (core:push-rect canvas (+ x r) (+ y h) (- w (* 2f0 r)) 1f0 #xFFFFFF90))
    (core:push-rounded-gradient canvas x y w h r #xCED3DCFF #xEFF2F7FF)
    (let ((sh (min 4f0 (max 0f0 (- h 2f0)))))
      (when (and (> w 4f0) (> sh 1f0))
        (core:push-rounded-gradient canvas (+ x 1f0) (+ y 1f0) (- w 2f0) sh (max 0f0 (- r 1f0))
                                    #x00000024 #x00000000)))
    (when (> filled 0f0)
      (core:push-clip canvas x y (min w filled) h)
      (draw-aqua-gel canvas x y (max filled h) h r (theme:theme-button theme) :normal :shadow nil)
      (core:push-pattern canvas :diagonal-stripe x y (max filled h) h r #xFFFFFF60 #x00389048)
      (draw-gloss-capsule canvas x y (max filled h) h r 165 14)
      (core:push-unclip canvas))
    (core:push-rounded-stroke canvas x y w h r 1f0 #x959AA4FF)))

(defmethod style:paint-checkbox-indicator ((style aqua-style) canvas x y size &key checked tick-style (state :normal) focused (enabled t))
  (declare (ignore tick-style))
  (let ((theme theme:*theme*)
        (r 3.5f0))
    (when focused
      (style:paint-focus style canvas x y size size :radius r))
    (cond
      (checked
       (draw-aqua-gel canvas x y size size r (theme:theme-button theme) (if enabled state :disabled))
       (values t (if enabled (theme:theme-button-text theme) (theme:theme-dim-text theme))))
      (t
       (draw-aqua-pearl canvas x y size size r state)
       (values nil nil)))))

(defmethod style:paint-radio-indicator ((style aqua-style) canvas x y size &key selected (state :normal) focused (enabled t))
  (declare (ignore state))
  (let ((theme theme:*theme*)
        (r (* 0.5f0 size)))
    (when (and focused selected)
      (style:paint-focus style canvas x y size size :radius r))
    (cond
      (selected
       (draw-aqua-gel canvas x y size size r (theme:theme-button theme) (if enabled :normal :disabled))
       (core:push-rounded-rect canvas (+ x 5.25f0) (+ y 5.25f0) 5.5f0 5.5f0 2.75f0
                               (if enabled (theme:theme-button-text theme) (theme:theme-dim-text theme))))
      (t
       (draw-aqua-pearl canvas x y size size r (if enabled :normal :disabled))))))

(defmethod style:paint-switch-control ((style aqua-style) canvas x y w h &key on (state :normal) focused (enabled t))
  (declare (ignore state))
  (let ((r (* 0.5f0 h))
        (knob (- h 2f0))
        (theme theme:*theme*))
    (when focused
      (style:paint-focus style canvas x y w h :radius r))
    (if on
        (draw-aqua-gel canvas x y w h r (theme:theme-button theme) (if enabled :normal :disabled) :shadow nil)
        (progn
          (core:push-rounded-gradient canvas x y w h r #xC5CAD3FF #xE6E9EFFF)
          (core:push-rounded-gradient canvas (+ x 1f0) (+ y 1f0) (- w 2f0) (min 4f0 (- h 2f0))
                                      (max 1f0 (- r 1f0)) #x00000024 #x00000000)
          (core:push-rounded-stroke canvas x y w h r 1f0 #x9499A3FF)))
    (draw-aqua-pearl canvas (if on (+ x w (- knob) -1f0) (+ x 1f0)) (+ y 1f0)
                     knob knob (* 0.5f0 knob) (if enabled :normal :disabled))))

(defmethod style:paint-segments-chrome ((style aqua-style) canvas x y w h &key lefts widths count selected focused (enabled t))
  (let ((radius (min (* 0.5f0 h) (max 6f0 (float (theme:theme-radius theme:*theme*) 1f0)))))
    (draw-joined-aqua-bar style canvas x y w h radius lefts widths count selected focused enabled)))

(defmethod style:paint-tabs-chrome ((style aqua-style) canvas x y w h &key lefts widths count selected focused (enabled t) (rule t))
  (let ((bar-w (if (plusp count)
                   (+ (svref lefts (1- count)) (svref widths (1- count)))
                   w))
        (radius (min (* 0.5f0 h) (max 7f0 (float (theme:theme-radius theme:*theme*) 1f0)))))
    (when rule
      (core:push-rect canvas x (+ y h -1f0) w 1f0 #xB8BCC4FF)
      (core:push-rect canvas x (+ y h) w 1f0 #xFFFFFF90))
    (draw-joined-aqua-bar style canvas x y bar-w h radius lefts widths count selected focused enabled)))

(defmethod style:paint-dropdown-chrome ((style aqua-style) canvas x y w h &key (variant :popup) (state :normal) focused (enabled t) open double-arrow)
  (let ((theme theme:*theme*))
    (case variant
      (:field
       (let* ((r (min 3f0 (float (theme:theme-radius theme) 1f0)))
              (cap-w 22f0)
              (cap-x (+ x w (- cap-w)))
              (color (if enabled (theme:theme-text theme) (theme:theme-dim-text theme))))
         (draw-aqua-recessed-box style canvas x y w h r
                                 (if enabled (theme:theme-field-fill theme) (theme:theme-field-disabled theme))
                                 focused)
         (core:push-clip canvas cap-x (+ y 1f0) (- cap-w 1f0) (- h 2f0))
         (draw-aqua-pearl canvas (+ cap-x -4f0) (+ y 1f0) (+ cap-w 3f0) (- h 2f0) (max 0f0 (- r 1f0))
                          (if enabled :normal :disabled) :shadow nil)
         (core:push-unclip canvas)
         (core:push-rect canvas cap-x (+ y 1f0) 1f0 (- h 2f0) (theme:theme-field-border theme))
         (draw-down-chevron canvas (+ cap-x (/ cap-w 2f0)) (+ y (/ h 2f0) -1.5f0) color)
         (values color (+ x (theme:theme-field-padding-x theme)) (- w 36f0))))
      (:plain
       (let ((color (if enabled (theme:theme-text theme) (theme:theme-dim-text theme))))
         (when focused
           (style:paint-focus style canvas (- x 2f0) y (+ w 4f0) h :radius 4f0))
         (when (or (member state '(:hover :pressed)) open)
           (core:push-rounded-rect canvas (- x 3f0) y (+ w 6f0) h 4f0
                                   (theme:with-alpha (theme:theme-accent theme) 30))
           (core:push-rect canvas x (- (+ y h) 1f0) w 1f0 color))
         (values color x w)))
      (t
       (let* ((r (min (* 0.5f0 h) (max 6f0 (float (theme:theme-radius theme) 1f0))))
              (cap-w (min 24f0 (* 0.4f0 w)))
              (cap-x (+ x w (- cap-w)))
              (arrow-color (if enabled (theme:theme-button-text theme) (theme:theme-dim-text theme))))
         (when focused
           (style:paint-focus style canvas x y w h :radius r))
         (draw-aqua-pearl canvas x y w h r (cond ((not enabled) :disabled)
                                               ((eq state :hover) :hover)
                                               (t :normal)))
         (core:push-clip canvas cap-x y cap-w h)
         (draw-aqua-gel canvas x y w h r (theme:theme-button theme)
                        (cond ((not enabled) :disabled) (open :pressed) (t state)) :shadow nil)
         (core:push-unclip canvas)
         (core:push-rect canvas cap-x (+ y 1f0) 1f0 (max 0f0 (- h 2f0))
                         (if enabled (theme:mix-colors (theme:theme-button theme) +black+ 0.34) #xC4C8CEFF))
         (let ((cx (+ cap-x (/ cap-w 2f0)))
               (cy (+ y (/ h 2f0))))
           (if double-arrow
               (draw-double-chevrons canvas cx cy arrow-color)
               (draw-down-chevron canvas cx (- cy 1.5f0) arrow-color)))
         (values (if enabled (theme:theme-text theme) (theme:theme-dim-text theme))
                 (+ x (theme:theme-button-padding-x theme) -4f0)
                 (- w cap-w 16f0)))))))

(defmethod style:paint-menu-chrome ((style aqua-style) canvas x y w h)
  (declare (ignore style))
  (core:push-shadow canvas x (+ y 5f0) w h 6f0 16f0 #x00000038)
  (core:push-shadow canvas x (+ y 1f0) w h 6f0 3f0 #x00000022)
  (core:push-rounded-rect canvas x y w h 6f0 #xFFFFFFFF)
  (core:push-rounded-stroke canvas x y w h 6f0 1f0 #xB2B6BFFF))

(defmethod style:paint-menu-item-chrome ((style aqua-style) canvas x y w h &key highlighted)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (when highlighted
      (let ((sel (theme:theme-row-selected theme)))
        (core:push-rounded-gradient canvas x y w h 3f0
                                    (theme:mix-colors sel +white+ 0.16)
                                    (theme:mix-colors sel +black+ 0.12))))
    (let ((fg (if highlighted (theme:theme-button-text theme) (theme:theme-text theme))))
      (values fg fg))))

(defmethod style:paint-scrollbar ((style aqua-style) canvas x y w h &key (shown-fraction 1f0) (position-fraction 0f0) (context :scroll))
  (declare (ignore style))
  (cond
    ((eq context :menu)
     (let* ((track (- h 8f0))
            (bar (max 12f0 (float (* track shown-fraction) 1f0)))
            (pos (float (* (- track bar) position-fraction) 1f0)))
       (draw-aqua-scrollbar-thumb canvas (+ x w -7f0) (+ y 4f0 pos) 5f0 bar)))
    (t
     (let* ((track (- h 8f0))
            (min-bar (if (eq context :list-box) 14f0 16f0))
            (bar (max min-bar (float (* track shown-fraction) 1f0)))
            (pos (float (* (- track bar) position-fraction) 1f0))
            (tx (+ x w -9f0)))
       (core:push-rounded-rect canvas tx (+ y 3f0) 6f0 (max 0f0 (- h 6f0)) 3f0 #xE4E7EDFF)
       (core:push-rounded-stroke canvas tx (+ y 3f0) 6f0 (max 0f0 (- h 6f0)) 3f0 0.75f0 #xC0C5CEFF)
       (draw-aqua-scrollbar-thumb canvas (+ tx 0.5f0) (+ y 4f0 pos) 5f0 bar)))))

(defmethod style:paint-list-row-chrome ((style aqua-style) canvas x y w h &key index selected)
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (zebra (theme:mix-colors (theme:theme-field-fill theme) (theme:theme-accent theme) 0.055)))
    (cond (selected
           (let ((sel (theme:theme-row-selected theme)))
             (core:push-rounded-gradient canvas x y w h 0f0
                                         (theme:mix-colors sel +white+ 0.14)
                                         (theme:mix-colors sel +black+ 0.12))))
          ((oddp index)
           (core:push-rect canvas x y w h zebra)))
    (if selected (theme:theme-button-text theme) (theme:theme-text theme))))

(defmethod style:paint-tooltip-chrome ((style aqua-style) canvas x y w h)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (core:push-shadow canvas x (+ y 2f0) w h 3f0 6f0 #x00000038)
    (core:push-rounded-rect canvas x y w h 3f0 (theme:theme-tooltip theme))
    (core:push-rounded-stroke canvas x y w h 3f0 1f0 #xBEB584FF)
    (theme:theme-tooltip-text theme)))

(defmethod style:paint-toast-chrome ((style aqua-style) canvas x y w h)
  (declare (ignore style))
  (core:push-shadow canvas x (+ y 4f0) w h 12f0 14f0 #x00000048)
  (core:push-rounded-gradient canvas x y w h 12f0 #x262B34DE #x141820E6)
  (draw-gloss-capsule canvas x y w h 12f0 34 4)
  (core:push-rounded-stroke canvas x y w h 12f0 1f0 #xFFFFFF30)
  +white+)

(defmethod style:paint-spinner ((style aqua-style) canvas x y w h &key (step 0) (steps 8))
  (declare (ignore style))
  (let* ((size (min w h))
         (dot (max 2f0 (* size 0.20f0)))
         (radius (/ (- size dot) 2f0))
         (cx (+ x (/ w 2f0)))
         (cy (+ y (/ h 2f0)))
         (base (theme:mix-colors (theme:theme-text theme:*theme*) #x4A4E57FF 0.5)))
    (dotimes (i steps)
      (let* ((angle (* 2 pi (/ i steps)))
             (behind (mod (- step i) steps))
             (alpha (max 38 (- 240 (* behind 28)))))
        (core:push-rounded-rect canvas (- (+ cx (* radius (float (sin angle) 1f0))) (/ dot 2f0))
                                (- (- cy (* radius (float (cos angle) 1f0))) (/ dot 2f0))
                                dot dot (/ dot 2f0) (theme:with-alpha base alpha))))))

(defmethod style:paint-splitter ((style aqua-style) canvas x y w h &key vertical (state :normal) focused)
  (declare (ignore style))
  (let* ((theme theme:*theme*)
         (strong (or focused (member state '(:hover :pressed))))
         (cx (+ x (/ w 2f0)))
         (cy (+ y (/ h 2f0)))
         (dot-color (if strong (theme:theme-ring theme) #x8E939CFF)))
    (if vertical
        (progn
          (core:push-rect canvas (- cx 1.5f0) y 3f0 h (if strong (theme:with-alpha (theme:theme-ring theme) 70) #xD8DCE2FF))
          (core:push-rect canvas (- cx 0.5f0) y 1f0 h (if strong (theme:theme-ring theme) #xAEB3BCFF)))
        (progn
          (core:push-rect canvas x (- cy 1.5f0) w 3f0 (if strong (theme:with-alpha (theme:theme-ring theme) 70) #xD8DCE2FF))
          (core:push-rect canvas x (- cy 0.5f0) w 1f0 (if strong (theme:theme-ring theme) #xAEB3BCFF))))
    (core:push-rounded-rect canvas (- cx 1.75f0) (- cy 1.25f0) 3.5f0 3.5f0 1.75f0 #xFFFFFFC0)
    (core:push-rounded-rect canvas (- cx 1.75f0) (- cy 1.75f0) 3.5f0 3.5f0 1.75f0 dot-color)))

(defmethod style:paint-panel-chrome ((style aqua-style) canvas x y w h &key (radius 0f0) color border-color (border-width 0f0) border-dash shadows)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (style:paint-box-shadows canvas x y w h radius shadows)
    (cond
      (color
       (core:push-rounded-rect canvas x y w h radius color)
       (style:paint-box-border canvas x y w h radius border-color border-width border-dash))
      (t
       (unless shadows
         (core:push-shadow canvas x (+ y 1f0) w h radius 4f0 #x00000018))
       (core:push-rounded-rect canvas x y w h radius (theme:theme-panel theme))
       (when (and (> w (* 2f0 (+ radius 1f0))) (> h 4f0))
         (core:push-rect canvas (+ x radius) (+ y 1f0) (- w (* 2f0 radius)) 1f0 #xFFFFFFC8))
       (if (and border-color (plusp border-width))
           (style:paint-box-border canvas x y w h radius border-color border-width border-dash)
           (core:push-rounded-stroke canvas x y w h radius 1f0
                                     (theme:mix-colors (theme:theme-field-border theme)
                                                       (theme:theme-panel theme) 0.45)))))))

(defmethod style:paint-pressable-chrome ((style aqua-style) canvas x y w h &key (radius 0f0) color selected selected-color button-like
                                           (state :normal) focused (enabled t)
                                           border-color (border-width 0f0) border-dash shadows)
  (let ((theme theme:*theme*))
    (style:paint-box-shadows canvas x y w h radius shadows)
    (when focused
      (style:paint-focus style canvas x y w h :radius radius))
    (cond
      (selected
       (draw-aqua-gel canvas x y w h radius (or selected-color (theme:theme-row-selected theme))
                      (if enabled state :disabled)))
      (button-like
       (draw-aqua-gel canvas x y w h radius (theme:theme-button theme) state))
      ((null color)
       (draw-aqua-pearl canvas x y w h radius state :shadow nil))
      (t
       (let ((tint (case state
                     (:hover (theme:mix-colors color (theme:theme-text theme) 0.08))
                     (:pressed (theme:mix-colors color (theme:theme-text theme) 0.16))
                     (t color))))
         (core:push-rounded-gradient canvas x y w h radius
                                     (theme:mix-colors tint +white+ 0.14)
                                     (theme:mix-colors tint +black+ 0.04)))))
    (style:paint-box-border canvas x y w h radius border-color border-width border-dash)))

(defmethod style:paint-popover-chrome ((style aqua-style) canvas x y w h)
  (declare (ignore style))
  (core:push-shadow canvas x (+ y 6f0) w h 8f0 18f0 #x00000038)
  (core:push-shadow canvas x (+ y 1f0) w h 8f0 4f0 #x00000022)
  (core:push-rounded-rect canvas x y w h 8f0 #xFFFFFFF8)
  (draw-gloss-capsule canvas x y w (min 24f0 h) 8f0 140 0)
  (core:push-rounded-stroke canvas x y w h 8f0 1f0 #xA8ACB4FF))

(defmethod style:paint-dialog-chrome ((style aqua-style) canvas x y w h)
  (declare (ignore style))
  (multiple-value-bind (light dark) (aqua-pinstripe-colors theme:*theme*)
    (core:push-shadow canvas x (+ y 10f0) w h 10f0 26f0 #x00000046)
    (core:push-shadow canvas x (+ y 2f0) w h 10f0 6f0 #x00000024)
    (core:push-pattern canvas :pinstripe x y w h 10f0 light dark)
    (core:push-clip canvas x y w (min 36f0 h))
    (core:push-rounded-gradient canvas x y w (min 36f0 h) 10f0 #xFFFFFF68 #xFFFFFF00)
    (core:push-unclip canvas)
    (core:push-rounded-stroke canvas x y w h 10f0 1f0 #x969AA2FF)))

(defmethod style:paint-divider ((style aqua-style) canvas x y w h &key vertical color)
  (declare (ignore style))
  (let ((c (or color (theme:theme-field-border theme:*theme*))))
    (core:push-rect canvas x y w h (theme:mix-colors c +black+ 0.08))
    (if vertical
        (core:push-rect canvas (+ x w) y 1f0 h #xFFFFFF90)
        (core:push-rect canvas x (+ y h) w 1f0 #xFFFFFF90))))

(defmethod style:paint-tree-focus ((style aqua-style) canvas x y w h)
  (style:paint-focus style canvas x y w h :radius (float (theme:theme-radius theme:*theme*) 1f0)))

(defmethod style:paint-tree-row ((style aqua-style) canvas x y w h &key selected (state :normal) (disclosure :none) disclosure-x)
  (declare (ignore style))
  (let ((theme theme:*theme*))
    (cond (selected
           (let ((sel (theme:theme-row-selected theme)))
             (core:push-rounded-gradient canvas x y w h 3f0
                                         (theme:mix-colors sel +white+ 0.14)
                                         (theme:mix-colors sel +black+ 0.12))))
          ((member state '(:hover :pressed))
           (core:push-rounded-rect canvas x y w h 3f0 (theme:theme-row-hover theme))))
    (unless (eq disclosure :none)
      (let ((cx disclosure-x)
            (cy (+ y (/ h 2f0)))
            (color (if selected (theme:theme-button-text theme) (theme:theme-dim-text theme))))
        (if (eq disclosure :collapsed)
            (loop :for i :from 0 :below 4
                  :do (core:push-rect canvas (+ cx i) (- cy (- 3 i)) 1f0 (+ 1 (* 2 (- 3 i))) color))
            (loop :for i :from 0 :below 4
                  :do (core:push-rect canvas (- cx (- 3 i)) (+ cy i -1) (+ 1 (* 2 (- 3 i))) 1f0 color)))))))
