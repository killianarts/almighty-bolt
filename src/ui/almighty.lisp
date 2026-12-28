(defpackage #:almighty-bolt/ui/almighty
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:style #:almighty-bolt/ui/style)
                    (#:genera #:almighty-bolt/ui/genera))
  (:export #:almighty-style))

(in-package #:almighty-bolt/ui/almighty)

;;; The Genera style with glossy faces. What can be pressed or dragged is a light, square face, lit
;;; from above: a gloss over the upper part of it that ends in a hard edge, a bright lip along the top
;;; and a dark foot along the bottom. Pressed, it is the same face with the light turned over. It casts
;;; no shadow on the page. A text field is flat, in the shade of its top and left edges, and a menu is a
;;; raised face without the gloss. What is not drawn here is drawn as GENERA-STYLE draws it.

(style:define-style almighty-style (genera:genera-style))

;;; --- colors ---

(defconstant +white+ #xFFFFFFFF)

(defun words-on-faces (&optional (theme theme:*theme*))
  "The color of words and marks on what can be pressed: the theme's ink, unless its :EXTRA has a
:FACE-TEXT, as that of a theme with light words on a dark page and dark words on light faces does."
  (genera:extra-color :face-text (genera:ink theme) theme))

(defun faces-apart-p (&optional (theme theme:*theme*))
  "True if THEME has words of another color on faces than on the page."
  (and (genera:extra-color :face-text nil theme) t))

(defun words-on-chosen (&optional (theme theme:*theme*))
  "The color of words and marks on the faces of what is primary or chosen, in a theme with a :FACE-TEXT:
the theme's own for words on its buttons."
  (theme:theme-button-text theme))

(defun words-on (color &optional (theme theme:*theme*))
  "What reads best on COLOR, one of the application's own: WORDS-ON-FACES or, if it is not enough, what the
theme has for words on something else."
  (let ((best (words-on-faces theme)))
    (dolist (other (if (faces-apart-p theme)
                       (list (genera:ink theme) (words-on-chosen theme))
                       (list (genera:paper theme)))
                   best)
      (when (> (theme:contrast-ratio color other) (theme:contrast-ratio color best))
        (setf best other)))))

(defun dark-p (words)
  "True if WORDS, a color, reads better on white than on black."
  (> (theme:contrast-ratio words +white+) (theme:contrast-ratio words #x000000FF)))

(defun dark-words-p ()
  "True if the words on the theme's faces are dark."
  (dark-p (words-on-faces)))

(defun dark-faces-p ()
  "True if the theme has dark faces with light words, and pale ones with dark words for what is primary or
chosen: its :FACE-TEXT is light."
  (and (faces-apart-p) (not (dark-words-p))))

(defun light-color (&optional (enabled t))
  "The light on a face: white, or where the words on it are light, the theme's paper, so that they can be
read on it."
  (let ((light (genera:extra-color :light (if (dark-words-p) +white+ (theme:with-alpha (genera:paper) 255)))))
    (if enabled light (genera:extra-color :light-disabled light))))

(defun shine (alpha &optional (light (light-color)))
  "ALPHA, 0 to 1, of LIGHT."
  (theme:with-alpha light (* alpha (logand light #xFF))))

(defun shade (alpha &optional (color (genera:extra-color :shade (genera:ink))))
  "The shade on a face, ALPHA of it, 0 to 1."
  (theme:with-alpha color (* 255 alpha)))

(defun gray (level &key (from (genera:paper)) (to (genera:ink)))
  "The color that is LEVEL (0 to 255) where FROM is white and TO is black: as far between them."
  (theme:mix-colors from to (- 1 (/ level 255))))

(defun button-color (&optional (theme theme:*theme*))
  "The button color of THEME (which is its accent, unless it is given), or NIL if that is a gray. A gray
leaves what has it light, or as dark as the theme's words; a color is drawn as it is."
  (let ((color (theme:theme-button theme)))
    (multiple-value-bind (r g b) (theme:unpack-color color)
      (when (> (- (max r g b) (min r g b)) 16)
        color))))

(defun words-on-button (&optional (theme theme:*theme*))
  "The color of words on the button color of THEME: its color for them, or if that cannot be read there and
the theme does not say what colors its faces have, its ink or its paper, whichever is easier to read."
  (let ((color (or (button-color theme) (genera:ink theme)))
        (words (theme:theme-button-text theme)))
    (flet ((contrast (words) (theme:contrast-ratio words color)))
      (cond ((faces-apart-p theme) (words-on-chosen theme))
            ((>= (contrast words) 3) words)
            ((> (contrast (genera:ink theme)) (contrast (genera:paper theme))) (genera:ink theme))
            (t (genera:paper theme))))))

(defun outline-color (enabled)
  (if enabled (genera:outline) (theme:theme-button-disabled theme:*theme*)))

;;; --- faces ---

(defparameter +tones+
  '((:light
     (:normal   #xEA #xDF 0.50 0.60 0.20)
     (:hover    #xF3 #xE9 0.75 0.80 0.20)
     (:pressed  #xD2 #xDC 0.40 0.40 0.25)
     (:disabled #xF6 #xF1 0.60 0.60 0.06))
    (:primary
     (:normal   #xD8 #xCD 0.30 0.30 0.20)
     (:hover    #xE4 #xD9 0.50 0.60 0.20)
     (:pressed  #xC2 #xCC 0.30 0.30 0.25)
     (:disabled #xF0 #xEB 0.50 0.50 0.08))
    ;; A thumb or a knob while it is dragged.
    (:held
     (:normal   #xCF #xC4 0.35 0.40 0.20))
    ;; A tick's box, the row of a menu that is chosen: light words on it.
    (:ink
     (:normal   #x40 #x24 0.20 0.20 0.50)
     (:pressed  #x1C #x30 0.14 0.14 0.60)
     (:disabled nil nil   0.25 0.20 0.06))
    ;; A handle a few points wide.
    (:small
     (:normal   #xEA #xDF 0.50 0.60 0.20)
     (:hover    #xF6 #xEC 0.75 0.80 0.20)
     (:disabled #xF6 #xF1 0.60 0.60 0.06)))
  "The faces, by tone and state: how light the top and the foot of the gradient are, from 0 for ink to
255 for paper, and how much of the light there is in the gloss and in the lip, and of the shade in the
foot (or, pressed, along the head and the side).")

(defparameter +dark-lights+
  '((:light
     (:normal   0.10 0.24 0.35 0.15 0.06)
     (:hover    0.08 0.32 0.35 0.15 0.06)
     (:pressed  0.08 0.16 0.45)
     (:disabled 0.03 0.06 0.15 0.03 0.03))
    (:held
     (:normal   0.07 0.16 0.35 0.15 0.06))
    (:small
     (:normal   0.10 0.24 0.35 0.15 0)
     (:hover    0.14 0.32 0.35 0.15 0)
     (:disabled 0.03 0.06 0.15 0.03 0))
    (:primary
     (:normal   0.30 0.30 0.20 0.50 0.20)
     (:hover    0.50 0.60 0.20 0.50 0.20)
     (:pressed  0.30 0.30 0.25)
     (:disabled 0.03 0.06 0.15 0.03 0.03))
    (:ink
     (:normal   0.20 0.20 0.20 0.50 0)
     (:pressed  0.14 0.14 0.25)
     (:disabled 0.03 0.06 0.15 0.03 0)))
  "The light on the faces of a theme with dark ones, where as much as +TONES+ has would leave them gray and
their words hard to read: how much there is of the light in the gloss and in the lip, of the shade, and of
the light in the glints at the left and at the right, which a pressed face has not.")

(defun row-of (table tone state)
  "What TABLE has for TONE in STATE, or for TONE at rest if it has none."
  (let ((rows (rest (assoc tone table))))
    (rest (or (assoc state rows) (assoc :normal rows)))))

(defun tone-row (tone state)
  (row-of +tones+ tone state))

(defparameter +face-colors+
  (let ((light '((:normal   :face-light-top :face-light-foot)
                 (:hover    :face-light-hover-top :face-light-hover-foot)
                 (:pressed  :face-light-pressed-top :face-light-pressed-foot)
                 (:disabled :face-light-disabled-top :face-light-disabled-foot))))
    `((:light ,@light)
      ;; Something so small can be of a gray of its own, where it would be lost in that of a button.
      (:small
       (:normal   (:face-small-top :face-light-top) (:face-small-foot :face-light-foot))
       (:hover    (:face-small-hover-top :face-light-hover-top) (:face-small-hover-foot :face-light-hover-foot))
       (:disabled :face-light-disabled-top :face-light-disabled-foot))
      (:primary
       (:normal   :face-primary-top :face-primary-foot)
       (:hover    :face-primary-hover-top :face-primary-hover-foot)
       (:pressed  :face-primary-pressed-top :face-primary-pressed-foot)
       (:disabled :face-primary-disabled-top :face-primary-disabled-foot))
      (:held
       (:normal   :face-held-top :face-held-foot))
      (:ink
       (:normal   :face-ink-top :face-ink-foot)
       (:pressed  :face-ink-pressed-top :face-ink-pressed-foot)
       (:disabled :face-ink-disabled-top :face-ink-disabled-foot))))
  "The names in a theme's :EXTRA of the colors of the top and the foot of a face, by tone and state, for a
theme whose faces are not between its ink and its paper. Of a list of names, the first that it has.")

(defun face-colors (tone state)
  "What the theme's :EXTRA has for the top and the foot of a face of TONE in STATE, or as TONE-ROW does, of
TONE at rest: two colors, either NIL if it has none."
  (flet ((own (names)
           (some #'genera:extra-color (if (listp names) names (list names)))))
    (destructuring-bind (top foot) (row-of +face-colors+ tone state)
      (values (own top) (own foot)))))

(defun tone-colors (tone state top foot)
  "The colors of the top and the foot of a face: the theme's own, or worked out from how light they are."
  (let ((theme theme:*theme*))
    (multiple-value-bind (own-top own-foot) (face-colors tone state)
      (multiple-value-bind (top foot)
          (cond ((null top)
                 (let ((disabled (theme:theme-button-disabled theme)))
                   (values (theme:mix-colors disabled (genera:paper) 0.08) disabled)))
                ((and (eq tone :primary) (not (eq state :disabled)))
                 (let ((button (theme:theme-button theme)))
                   (values (gray top :to button) (gray foot :to button))))
                (t (values (gray top) (gray foot))))
        (values (or own-top top) (or own-foot foot))))))

(defun face-button-color (tone)
  "The theme's button color, for a face of TONE that is to be drawn in it: NIL if that is a gray, or if
the theme says itself what colors a face of TONE has."
  (and (not (face-colors tone :normal)) (button-color)))

(defun own-colors (color state)
  "The colors of the top and the foot of a face of the application's own COLOR."
  ;; What darkens it is the color of words, unless that is light.
  (let ((ink (if (dark-faces-p) (shade 1) (words-on-faces))))
    (ecase state
      (:normal (values color (theme:mix-colors color ink 0.05)))
      (:hover (let ((lit (theme:mix-colors color (shine 1) 0.15)))
                (values lit (theme:mix-colors lit ink 0.05))))
      (:pressed (values (theme:mix-colors color ink 0.14) (theme:mix-colors color ink 0.07)))
      ;; Words that are not enabled are dim, for the page: they could not be read on the color itself.
      (:disabled (let ((faded (if (faces-apart-p)
                                  (theme:mix-colors color (theme:theme-button-disabled theme:*theme*)
                                                    (if (dark-faces-p) 0.85 0.75))
                                  color)))
                   (values faded faded))))))

(defun gloss-height (inside)
  "How far down the INSIDE of a face, that many points tall, its gloss goes: to a whole point, for its
edge is hard."
  (ffloor (+ (* inside 10/23) 1/2)))

(defun light-raised (canvas x y w h &key (gloss 0) lip foot (glint 0.5) (far-glint 0.2) (thick 2f0)
                                      (light (light-color)) (dark (shade 1)))
  "The light on a face that stands up, inside its outline: each the part of LIGHT or DARK there is. THICK
is how tall the lip and the foot are."
  (let ((across (- w 2f0)) (down (- h 2f0)))
    (when (and (plusp across) (plusp down))
      (let ((left (+ x 1f0)) (top (+ y 1f0)))
        (when (plusp gloss)
          (core:push-rect canvas left top across (gloss-height down) (shine gloss light)))
        (core:push-rect canvas left top across thick (shine lip light))
        (core:push-rect canvas left top 1f0 down (shine glint light))
        (when (plusp far-glint)
          (core:push-rect canvas (+ x w -2f0) top 1f0 down (shine far-glint light)))
        (core:push-rect canvas left (+ y h -1f0 (- thick)) across thick (shade foot dark))))))

(defun shade-inside (canvas x y w h alpha &key (edge 1f0) (dark (shade 1)))
  "The shade that the top and the left edge of what is sunk in throw into it, ALPHA of DARK, inside its
outline, which is EDGE wide."
  (let ((across (- w (* 2f0 edge))) (down (- h (* 2f0 edge))))
    (when (and (plusp across) (plusp down))
      (let ((left (+ x edge)) (top (+ y edge)))
        (core:push-rect canvas left (+ top 2f0) 1f0 (max 0f0 (- down 2f0)) (shade alpha dark))
        (core:push-rect canvas left top across 2f0 (shade alpha dark))))))

(defun light-sunken (canvas x y w h &key gloss lip head (light (light-color)) (dark (shade 1)))
  "The light on a face that is pressed in, inside its outline: that on a raised one turned over, with no
glints."
  (let ((across (- w 2f0)) (down (- h 2f0)))
    (when (and (plusp across) (plusp down))
      (let* ((left (+ x 1f0)) (bottom (+ y h -1f0)) (tall (gloss-height down)))
        (core:push-rect canvas left (- bottom tall) across tall (shine gloss light))
        (core:push-rect canvas left (- bottom 2f0) across 2f0 (shine lip light))))
    (shade-inside canvas x y w h head :dark dark)))

(defun face-light (tone state color)
  "The light on a face of TONE in STATE, or of COLOR lit as TONE is: how much of it there is in the gloss
and in the lip, how much of the shade, how much of the light in the glint at the left and in that at the
right, and the color of the shade."
  (if (dark-faces-p)
      (destructuring-bind (gloss lip shade &optional (glint 0) (far-glint 0)) (row-of +dark-lights+ tone state)
        ;; On a dark color there is little as it is.
        (values (if (and color (eq tone :primary)) (* gloss 0.4) gloss) lip shade glint far-glint (shade 1)))
      (destructuring-bind (gloss lip shade) (cddr (tone-row tone state))
        ;; Navy in the shade of yellow is a dirty green, so a face like that can have a brown of its own.
        (let ((warm (and (null color) (not (eq state :disabled)) (member tone '(:primary :ink))
                         (genera:extra-color :shade-warm)))
              (own (and (null color) (face-colors tone state))))
          ;; White shows more on a color than on a gray that is nearly white itself: with all of the gloss,
          ;; the upper part of the face would look like another color.
          (values (if color (* gloss 0.4) gloss)
                  lip
                  (cond ((null warm) shade) ((eq state :pressed) 0.40) (t 0.35))
                  ;; Little shows of it on ink.
                  (if (and (eq tone :ink) (not own)) 0.15 0.5)
                  (if (member tone '(:ink :small)) 0 0.2)
                  (or warm (shade 1)))))))

(defun draw-face (canvas x y w h tone state &key color)
  "A face of TONE in STATE (:normal, :hover, :pressed or :disabled), or of COLOR lit as TONE is."
  (destructuring-bind (top foot &rest light) (tone-row tone state)
    (declare (ignore light))
    (multiple-value-bind (top foot)
        (if color (own-colors color state) (tone-colors tone state top foot))
      (core:push-rounded-gradient canvas x y w h 0f0 top foot)))
  (multiple-value-bind (gloss lip shade glint far-glint dark) (face-light tone state color)
    (let* ((enabled (not (eq state :disabled)))
           (light (light-color enabled)))
      (core:push-rounded-stroke canvas x y w h 0f0 1f0 (outline-color enabled))
      (if (eq state :pressed)
          (light-sunken canvas x y w h :gloss gloss :lip lip :head shade :light light :dark dark)
          (light-raised canvas x y w h :gloss gloss :lip lip :foot shade :light light :dark dark
                                       :glint glint :far-glint far-glint
                                       :thick (if (eq tone :small) 1f0 2f0))))))

(defun tone-for (color)
  "The tone that lights COLOR: that of what is dark, if other words show on it better than those on faces
do. Where faces are dark, that is as what is primary is lit, if the words on it are dark."
  (let ((words (words-on color)))
    (cond ((dark-faces-p) (if (dark-p words) :primary :light))
          ((= words (words-on-faces)) :light)
          (t :ink))))

(defun draw-primary-face (canvas x y w h state)
  "The face of a primary button in STATE: in the theme's button color, if that is a color."
  (let ((color (and (not (eq state :disabled)) (face-button-color :primary))))
    (draw-face canvas x y w h (if color (tone-for color) :primary) state :color color)))

(defun draw-chosen-face (canvas x y w h state)
  "The face in STATE of what is chosen, with light words on it: in the theme's button color, if that is a
color, and as dark as ink if it is a gray."
  (let ((color (and (not (eq state :disabled)) (face-button-color :ink))))
    (draw-face canvas x y w h (if color (tone-for color) :ink) state :color color)))

(defun draw-handle (canvas x y w h state)
  "The face of something that is dragged, which is darker, and still raised, while it is held."
  (if (eq state :pressed)
      (draw-face canvas x y w h :held :normal)
      (draw-face canvas x y w h :light state)))

(defun draw-well (canvas x y w h &key invalid (enabled t) context)
  "What is typed in, a field of CONTEXT: flat, however tall it is, in the shade of its top and left edges."
  (let* ((theme theme:*theme*)
         (edge (if invalid 2f0 1f0)))
    (cond ((not enabled)
           (core:push-rect canvas x y w h (theme:theme-field-disabled theme)))
          (invalid
           (let ((wrong (theme:theme-field-invalid theme)))
             (core:push-pattern canvas :checkerboard x y w h 0f0 wrong (genera:invalid-stipple wrong t))))
          (t (core:push-rect canvas x y w h (theme:theme-field-fill theme))))
    (core:push-rounded-stroke canvas x y w h 0f0 edge
                              (if enabled (genera:field-border context invalid) (outline-color nil)))
    (let ((dark (genera:extra-color :well-shade)))
      ;; What is dark itself wants more of it to show.
      (shade-inside canvas x y w h (cond ((not enabled) 0.06) (dark 0.6) (t 0.2))
                    :edge edge :dark (or dark (shade 1))))))

;;; --- sizes, and where the words go ---

(defmethod style:style-metric ((style almighty-style) metric)
  (case metric
    ;; A tab is two points less tall than a button.
    (:tab-padding-y (max 0f0 (- (theme:theme-button-padding-y theme:*theme*) 1f0)))
    (:plain-dropdown-room 6f0)
    (t (call-next-method))))

(defun translucent-p (color)
  (and color (< (logand color #xFF) #xFF)))

(defmethod style:style-text-shift ((style almighty-style) widget &key variant state selected open color)
  "Capitals have as much of a face above them as below them, between its outline and its dark foot. A face
that is pressed has its shade at the top, so its words are lower."
  (declare (ignore color))
  (let ((pressed (eq state :pressed)))
    (flet ((down (rest sunken &optional (sunk pressed))
             (values 0f0 (if sunk sunken rest))))
      (case widget
        ;; The eighth is for a baseline that falls between two pixels: it goes to the lower one, which is
        ;; the one that has the words level with the icon.
        (:button (if pressed (values 1f0 1.125f0) (values 0f0 0.125f0)))
        (:button-icon (if pressed (values 1f0 0f0) (values 0f0 -1f0)))
        (:pressable (if pressed (values 1f0 1f0) (down 0f0 1f0 selected)))
        ((:dropdown :menu-button)
         (case variant
           (:field (values 0f0 0f0))
           (:plain (down 1f0 2f0 (or open pressed)))
           (t (down 0f0 1f0 (or open pressed)))))
        (:segment (down 0.5f0 1.5f0 (and selected (not (eq state :disabled)))))
        (:tab (values 0f0 1f0))
        ;; Level with the middle of the box, the diamond or the switch that they are beside.
        ((:checkbox :radio :switch) (values 0f0 1.5f0))
        (t (call-next-method))))))

;;; --- what has the keyboard ---

(defmethod style:paint-focus ((style almighty-style) canvas x y w h &key radius)
  "A thin line round what has the keyboard, a point away from its outline, which stays as it is."
  (declare (ignore radius))
  (core:push-rounded-stroke canvas (- x 2f0) (- y 2f0) (+ w 4f0) (+ h 4f0) 0f0 1f0
                            (theme:with-alpha (theme:theme-ring theme:*theme*) (* 255 0.6))))

;;; --- what is pressed ---

(defun words-color (enabled)
  "The color of words on the page, or in a field."
  (if enabled (genera:ink) (theme:theme-dim-text theme:*theme*)))

(defun face-words-color (enabled)
  "The color of words and marks on a face."
  (if enabled (words-on-faces) (theme:theme-dim-text theme:*theme*)))

(defun mark-color (enabled)
  "The color of what says that something is on: the mark in a box, the track of a switch."
  (cond ((not enabled) (words-color nil))
        ((faces-apart-p) (words-on-chosen))
        (t (or (button-color) (words-on-faces)))))

(defmethod style:style-button-text ((style almighty-style) theme)
  (if (or (faces-apart-p theme) (button-color theme))
      (words-on-button theme)
      (call-next-method)))

(defmethod style:style-pressable-text ((style almighty-style) theme outside &key color selected (enabled t))
  "What reads on the face that PAINT-PRESSABLE-CHROME draws, in a theme whose words on faces are not those
on its page. A toggle that is on keeps its color when it is not enabled, so its words do too."
  (cond ((or (not (faces-apart-p theme)) (and enabled (translucent-p color))) outside)
        ((not (or enabled selected)) (theme:theme-dim-text theme))
        ((null color) (words-on-faces theme))
        ((translucent-p color) outside)
        (t (words-on color theme))))

(defmethod style:paint-button-chrome ((style almighty-style) canvas x y w h &key (variant :primary) (state :normal) focused)
  (cond ((and (eq variant :plain) (member state '(:normal :disabled)))
         (call-next-method))
        (t
         (if (eq variant :primary)
             (draw-primary-face canvas x y w h state)
             (draw-face canvas x y w h :light state))
         (when focused
           (style:paint-focus style canvas x y w h :radius 0f0))
         (if (and (eq variant :primary) (not (eq state :disabled)))
             (style:style-button-text style theme:*theme*)
             (face-words-color (not (eq state :disabled)))))))

(defmethod style:paint-pressable-chrome ((style almighty-style) canvas x y w h &key radius color selected selected-color button-like
                                           (state :normal) focused (enabled t)
                                           border-color (border-width 0f0) border-dash shadows)
  (declare (ignore radius shadows))
  (let ((color (cond (selected selected-color)
                     (button-like nil)
                     (t color)))
        (state (cond (selected :pressed) (enabled state) (t :disabled))))
    (cond
      ((translucent-p color)
       (call-next-method))
      (t
       (cond (color (draw-face canvas x y w h (tone-for color) state :color color))
             ((or selected button-like) (draw-primary-face canvas x y w h state))
             (t (draw-face canvas x y w h :light state)))
       (style:paint-box-border canvas x y w h 0f0 border-color border-width border-dash)
       (when focused
         (style:paint-focus style canvas x y w h :radius 0f0))))))

(defconstant +cap-width+ 20f0 "How wide the part of a dropdown with the arrow on it is.")

(defmethod style:paint-dropdown-chrome ((style almighty-style) canvas x y w h &key (variant :popup) (state :normal) focused (enabled t) open double-arrow)
  (declare (ignore double-arrow))
  (let ((color (face-words-color enabled))
        (state (cond ((not enabled) :disabled) (open :pressed) (t state)))
        (cap-x (+ x w (- +cap-width+))))
    (flet ((arrow ()
             (genera:draw-triangle-down canvas (+ cap-x (/ +cap-width+ 2f0)) (+ y (/ h 2f0) -2f0) color)))
      (case variant
        (:field
         (draw-well canvas x y w h :enabled enabled)
         (draw-face canvas cap-x y +cap-width+ h :light state)
         (arrow)
         (when focused
           (style:paint-focus style canvas x y w h :radius 0f0))
         (values (words-color enabled) (+ x (theme:theme-field-padding-x theme:*theme*)) (- w +cap-width+ 10f0)))
        (:plain
         (let ((faced (member state '(:hover :pressed))))
           (when faced
             (draw-face canvas (- x 2f0) y (+ w 4f0) h :light state))
           (when focused
             (style:paint-focus style canvas (- x 2f0) y (+ w 4f0) h :radius 0f0))
           (values (if faced color (words-color enabled)) x w)))
        (t
         (draw-face canvas x y w h :light state)
         (when enabled
           (genera:draw-groove canvas cap-x (+ y 4f0) 1f0 (- h 8f0) :vertical t))
         (arrow)
         (when focused
           (style:paint-focus style canvas x y w h :radius 0f0))
         (values color (+ x 8f0) (- w +cap-width+ 12f0)))))))

(defmethod style:paint-segments-chrome ((style almighty-style) canvas x y w h &key lefts widths count selected focused (enabled t))
  (draw-face canvas x y w h :light (if enabled :normal :disabled))
  (dotimes (i count)
    (let ((left (+ x (svref lefts i)))
          (width (svref widths i)))
      (cond ((/= i selected)
             (when (and enabled (plusp i) (/= (1- i) selected))
               (genera:draw-groove canvas left (+ y 1f0) 1f0 (- h 2f0) :vertical t)))
            (enabled (draw-face canvas left y width h :light :pressed))
            (t (core:push-rect canvas left y width h (shade 0.08))))))
  (when focused
    (style:paint-focus style canvas x y w h :radius 0f0))
  (values (words-on-faces) (words-on-faces) (words-color nil)))

(defmethod style:paint-tabs-chrome ((style almighty-style) canvas x y w h &key lefts widths count selected focused (enabled t) (rule t))
  (when focused
    (style:paint-focus style canvas x y w h :radius 0f0))
  (when rule
    (core:push-rect canvas x (+ y h -2f0) w 2f0 (genera:extra-color :secondary (genera:ink))))
  (dotimes (i count)
    (let ((left (+ x (svref lefts i)))
          (width (svref widths i)))
      (cond ((not rule)
             (when (= i selected)
               (draw-face canvas left y width h :light (if enabled :pressed :disabled))))
            ((= i selected)
             (genera:draw-chosen-tab canvas left y width h))
            (t
             (draw-face canvas left (+ y 2f0) width (- h 3f0) :light (if enabled :normal :disabled))))))
  ;; With a rule the chosen one opens into the page and the others are faces, and without one it is the
  ;; other way round.
  (let ((page (words-color t)) (face (words-on-faces)))
    (if rule
        (values face page (words-color nil))
        (values page face (words-color nil)))))

(defmethod style:paint-checkbox-indicator ((style almighty-style) canvas x y size &key checked tick-style (state :normal) focused (enabled t))
  (let ((state (if enabled state :disabled))
        (ticked (and checked tick-style)))
    (cond (ticked (draw-chosen-face canvas x y size size state))
          ((and checked (faces-apart-p)) (draw-primary-face canvas x y size size state))
          (t (draw-face canvas x y size size :light state)))
    (when (and checked (not ticked))
      (let ((mark (max 1f0 (- size 7f0))))
        (core:push-rect canvas (+ x 3.5f0) (+ y 3.5f0) mark mark (mark-color enabled))))
    (when focused
      (style:paint-focus style canvas x y size size :radius 0f0))
    (if ticked
        ;; Among dark faces that of a ticked box is pale when it is not enabled too.
        (values t (cond (enabled (words-on-button))
                        ((dark-faces-p) (words-on-chosen))
                        (t (words-color nil))))
        (values nil nil))))

(defun draw-diamond-face (canvas cx cy radius levels keys)
  "A diamond whose upper half goes from the first of LEVELS, as GRAY has them, to the second, and whose
lower half goes from the third to the fourth, with a hard edge across its middle; or from color to color,
if the theme's :EXTRA has those that KEYS name."
  (let* ((rows (float radius 1f0))
         (own (and (genera:extra-color (first keys)) (mapcar #'genera:extra-color keys))))
    (destructuring-bind (upper-top upper-foot lower-top lower-foot) (or own levels)
      (flet ((bar (row top height color)
               (let ((span (- radius (abs row))))
                 (core:push-rect canvas (- cx span) top (1+ (* 2 span)) height color)))
             (between (from to fraction)
               (if own
                   (theme:mix-colors from to fraction)
                   (gray (+ from (* fraction (- to from)))))))
        (loop :for row :from (- radius) :to radius
              :for top := (- (+ cy row) 0.5f0)
              :do (cond ((minusp row)
                         (bar row top 1f0 (between upper-top upper-foot (/ (+ row rows) rows))))
                        ((plusp row)
                         (bar row top 1f0 (between lower-top lower-foot (/ row rows))))
                        ;; The middle row is half in each.
                        (t (bar 0 top 0.5f0 (between upper-foot upper-foot 0))
                           (bar 0 (+ top 0.5f0) 0.5f0 (between lower-top lower-top 0)))))))))

(defmethod style:paint-radio-indicator ((style almighty-style) canvas x y size &key selected (state :normal) focused (enabled t))
  ;; The state is that of all the options together, so only the chosen one looks pressed.
  (let* ((pressed (and selected enabled (eq state :pressed)))
         (radius (1- (floor size 2)))
         (cx (+ x 1f0 radius))
         (cy (+ y 1.5f0 radius))
         (color (cond ((faces-apart-p) (outline-color enabled))
                      (t (words-color enabled)))))
    (flet ((face (levels &rest keys)
             (draw-diamond-face canvas cx cy radius levels keys)))
      (cond ((not enabled)
             (face '(#xFB #xF9 #xF3 #xF1)
                   :diamond-disabled-top :diamond-disabled-upper :diamond-disabled-lower :diamond-disabled-foot))
            (pressed
             (face '(#xC4 #xCA #xE2 #xE6)
                   :diamond-pressed-top :diamond-pressed-upper :diamond-pressed-lower :diamond-pressed-foot)
             (genera:draw-diamond-shade canvas cx cy radius))
            ((and selected (faces-apart-p))
             (face '(#xF8 #xF2 #xDD #xCD)
                   :diamond-chosen-top :diamond-chosen-upper :diamond-chosen-lower :diamond-chosen-foot))
            (t
             (face '(#xF8 #xF2 #xDD #xCD) :diamond-top :diamond-upper :diamond-lower :diamond-foot))))
    (genera:draw-diamond canvas cx cy (if pressed (1- radius) radius) color nil)
    (when selected
      (genera:draw-diamond canvas cx cy (max 2 (- radius 3)) (mark-color enabled) t)
      (when focused
        (style:paint-focus style canvas x y size size :radius 0f0)))))

;;; --- what is dragged ---

(defmethod style:paint-switch-control ((style almighty-style) canvas x y w h &key on (state :normal) focused (enabled t))
  (let ((knob-x (if on (+ x (- w h)) x)))
    (cond ((not on)
           (genera:draw-track canvas x y w h))
          ((faces-apart-p)
           (core:push-rect canvas x y w h (if enabled
                                              (theme:theme-accent theme:*theme*)
                                              (genera:extra-color :face-ink-disabled-top (words-color nil))))
           (core:push-rounded-stroke canvas x y w h 0f0 1f0 (outline-color enabled)))
          (t
           (core:push-rect canvas x y w h (mark-color enabled))
           ;; A color stands out from the page less than ink does.
           (when (and enabled (button-color))
             (core:push-rounded-stroke canvas x y w h 0f0 1f0 (genera:ink)))))
    (draw-handle canvas knob-x y h h (if enabled state :disabled))
    (when enabled
      (dolist (left '(-3f0 1f0))
        (genera:draw-groove canvas (+ knob-x (ffloor h 2f0) left) (+ y 4f0) 1f0 (- h 8f0) :vertical t)))
    (when focused
      (style:paint-focus style canvas x y w h :radius 0f0))))

(defmethod style:paint-slider ((style almighty-style) canvas x y w h &key (value 0f0) (variant :bar) (state :normal) focused (enabled t))
  (let ((state (if enabled state :disabled))
        (at (+ x (/ style:+thumb-size+ 2f0) (* (max 1f0 (- w style:+thumb-size+)) value)))
        (middle (+ y (/ h 2f0))))
    (flet ((left-of (width)
             ;; The left of a thumb WIDTH wide, on a whole point, for its edges are sharp.
             (ffloor (+ (- at (/ width 2f0)) 0.5f0))))
      (cond
        ((eq variant :line)
         (let ((color (words-color enabled))
               (left (left-of 5f0))
               (top (ffloor (- middle 7.5f0))))
           (core:push-rect canvas x (- middle 0.5f0) w 1f0 color)
           (core:push-rect canvas x (- middle 1f0) (max 0f0 (- at x)) 2f0
                           (cond ((not enabled) color)
                                 ((faces-apart-p) (genera:extra-color :secondary color))
                                 (t (genera:extra-color :secondary (mark-color t)))))
           ;; It has no darker face to be held by.
           (draw-face canvas left top 5f0 15f0 :small (if (eq state :pressed) :normal state))
           (when focused
             (style:paint-focus style canvas left top 5f0 15f0 :radius 0f0))))
        (t
         (let ((left (left-of 12f0))
               (top (- middle 10f0)))
           (genera:draw-ruler canvas x (- middle 4f0) w 5f0 (- at x))
           (draw-handle canvas left top 12f0 18f0 state)
           (when enabled
             (dolist (groove '(4f0 7f0))
               (genera:draw-groove canvas (+ left groove) (+ top 5f0) 1f0 8f0 :vertical t)))
           (when focused
             (style:paint-focus style canvas left top 12f0 18f0 :radius 0f0))))))))

(defmethod style:paint-scrollbar ((style almighty-style) canvas x y w h &key (shown-fraction 1f0) (position-fraction 0f0) (context :scroll) (state :normal))
  (if (eq context :menu)
      (call-next-method)
      (let ((left (+ x (- w genera:+bar-width+))))
        (genera:draw-track canvas left y genera:+bar-width+ h)
        (multiple-value-bind (top tall)
            (style:scrollbar-thumb style h shown-fraction position-fraction context)
          (draw-handle canvas left (+ y top) genera:+bar-width+ tall (if (eq state :pressed) :pressed :normal))
          (genera:draw-grip canvas left (+ y top) genera:+bar-width+ tall)))))

(defmethod style:paint-scroll-edges ((style almighty-style) canvas x y w h &key above below)
  "Nothing: the bar says that there is more."
  (declare (ignore canvas x y w h above below))
  nil)

(defmethod style:paint-splitter ((style almighty-style) canvas x y w h &key vertical (state :normal) focused)
  (let ((strong (or focused (member state '(:hover :pressed))))
        (cx (+ x (/ w 2f0)))
        (cy (+ y (/ h 2f0))))
    (genera:draw-split-lines canvas x y w h :vertical vertical :strong strong)
    (multiple-value-bind (across down) (if vertical (values 6f0 24f0) (values 24f0 6f0))
      (when (and (<= across w) (<= down h))
        (draw-face canvas (- cx (/ across 2f0)) (- cy (/ down 2f0)) across down
                   :small (if strong :hover :normal))
        (genera:draw-split-grooves canvas cx cy vertical)))))

;;; --- what is typed in, and what floats ---

(defmethod style:paint-field-chrome ((style almighty-style) canvas x y w h &key focused invalid (enabled t) context)
  (if (eq context :list-box)
      (call-next-method style canvas x y w h :invalid invalid :enabled enabled)
      (draw-well canvas x y w h :invalid invalid :enabled enabled :context context))
  (when focused
    (style:paint-focus style canvas x y w h :radius 0f0)))

(defmethod style:paint-caret ((style almighty-style) canvas x y height color)
  (core:push-rect canvas x y (if (eq (theme:theme-caret-style theme:*theme*) :thick) 3f0 1.5f0) height color))

(defmethod style:paint-menu-chrome ((style almighty-style) canvas x y w h)
  (genera:draw-stipple-shadow canvas x y w h 3f0)
  (core:push-rounded-gradient canvas x y w h 0f0 (genera:extra-color :menu-top (gray #xF6))
                              (genera:extra-color :menu-foot (gray #xEC)))
  (core:push-rounded-stroke canvas x y w h 0f0 1f0 (genera:outline))
  (if (dark-faces-p)
      (light-raised canvas x y w h :lip 0.32 :foot 0.35 :glint 0.15 :far-glint 0.06)
      (light-raised canvas x y w h :lip 0.8 :foot 0.2)))

(defmethod style:paint-menu-item-chrome ((style almighty-style) canvas x y w h &key highlighted)
  (when highlighted
    (draw-chosen-face canvas x y w h :normal))
  (let ((color (if highlighted (words-on-button) (words-on-faces))))
    (values color color)))

(defmethod style:paint-dialog-chrome ((style almighty-style) canvas x y w h)
  (let ((line (genera:extra-color :rule (genera:ink))))
    (genera:draw-stipple-shadow canvas x y w h 4f0)
    (core:push-rect canvas x y w h (genera:paper))
    (core:push-rounded-stroke canvas x y w h 0f0 2f0 line)
    (core:push-rect canvas x y w 4f0 line)))
