(defpackage #:almighty-bolt/ui/paint
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:box #:almighty-bolt/ui/box)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:text-widgets #:almighty-bolt/ui/text-widgets)
                    (#:overlays #:almighty-bolt/ui/overlays)
                    (#:theme #:almighty-bolt/ui/theme))
  (:export #:paint-box))

(in-package #:almighty-bolt/ui/paint)

;;; Drawing the boxes of a frame. A box that is a thing to look at (a label, a button, a
;;; field, ...) is drawn into a list of its own, relative to itself, and what it drew is
;;; kept by its key together with the hash of what decided how it looked; the next frame
;;; that has the same box with the same hash puts the kept commands where the box now is and
;;; draws nothing. That is the cache of an immediate-mode interface: it is not told what
;;; changed, it compares what the interface said.

(defstruct (entry (:constructor make-entry ()))
  (hash -1 :type fixnum)
  ;; What layout made of the box besides its size (the lines of a paragraph).
  (salt 0 :type fixnum)
  ;; The size of the box when the fragment was drawn: a box that a flex has made wider is not
  ;; the box that was drawn, though it has the same hash.
  (width -1f0 :type single-float)
  (height -1f0 :type single-float)
  ;; Build stamp when this entry was last used, for periodic stale-entry eviction.
  (stamp 0 :type fixnum)
  (fragment (core:make-display-list :capacity 64)))

(declaim (inline snap-to-pixel))
(defun snap-to-pixel (position scale)
  (declare (type single-float position scale))
  (* (/ 1f0 scale)
     (round (the (single-float -1f6 1f6) (* scale position)))))

(defun look-state (box)
  "The look of BOX as :normal, :hover, :pressed or :disabled, and whether it has the keyboard."
  (let ((look (box:box-look box)))
    (values (case (mod look 4) (0 :normal) (1 :hover) (2 :pressed) (t :disabled))
            (>= look 4))))

;;; --- drawing one box, relative to itself ---

(defun draw-focus-ring (list x y w h radius)
  "Draw the theme's keyboard focus ring 2 points outside a box at X, Y of size W by H."
  (core:push-rounded-rect list (- x 2) (- y 2) (+ w 4) (+ h 4) (+ radius 2)
                          (theme:theme-ring theme:*theme*)))

(defun draw-outlined-box (list x y w h fill focused)
  (when focused
    (draw-focus-ring list x y w h (theme:theme-radius theme:*theme*)))
  (core:push-rounded-rect list x y w h (theme:theme-radius theme:*theme*) (theme:theme-field-border theme:*theme*))
  (core:push-rounded-rect list (+ x 1) (+ y 1) (- w 2) (- h 2) (- (theme:theme-radius theme:*theme*) 1) fill))

(defun line-metrics (context box)
  "How tall a line of BOX's text is, and how far down it its baseline is (see TEXT-METRICS)."
  (widgets:text-metrics context (widgets:ui-face box)))

(defun fit-text (context font string width)
  (let ((end (core:context-index-at-x context font string width)))
    (loop :while (and (plusp end) (> (core:context-caret-x context font string end) width))
          :do (decf end))
    (subseq string 0 end)))

(defun shown-selection (box)
  "The text state of the selectable text BOX if some of it is selected and it has the keyboard, which
is when its selection shows."
  (let ((selection (box:box-data box)))
    (and (= (box:box-n2 box) 1)
         (widgets:selection-state-p selection)
         (nth-value 1 (look-state box))
         (core:text-state-selection-p (widgets:selection-state-state selection))
         (widgets:selection-state-state selection))))

(defun draw-selection-on-line (context list font text start end state x top height)
  "The selection of STATE where it is on the line of TEXT from START to END, drawn at X, TOP."
  (let ((from (max start (core:text-state-selection-start state)))
        (to (min end (core:text-state-selection-end state))))
    (when (< from to)
      (let ((line (subseq text start end)))
        (flet ((x-at (index) (+ x (core:context-caret-x context font line (- index start)))))
          (core:push-rect list (x-at from) top (- (x-at to) (x-at from)) height
                          (theme:theme-selection theme:*theme*)))))))

(defun draw-label (box context list x y)
  (let* ((font (widgets:ui-font context box))
         (text (box:box-text box))
         (selected (shown-selection box)))
    (multiple-value-bind (step baseline) (line-metrics context box)
      (when selected
        (draw-selection-on-line context list font text 0 (length text) selected x y step))
      (let ((color (or (box:box-color box) (theme:theme-text theme:*theme*))))
        ;; Turned, the line's top is the box's left edge (up, read from the bottom) or its right
        ;; (down, read from the top).
        (case (round (box:box-n1 box))
          (0 (core:context-push-text context list font text x (+ y baseline) color))
          (1 (core:context-push-text context list font text (+ x baseline) (+ y (box:box-h box)) color :up))
          (2 (core:context-push-text context list font text (+ x (- step baseline)) y color :down)))))))

(defun draw-paragraph (box context list x y)
  (let* ((state (box:box-data box))
         (text (widgets:paragraph-state-text state))
         (strings (widgets:paragraph-state-line-strings state))
         (font (widgets:ui-font context box))
         (color (or (box:box-color box) (theme:theme-text theme:*theme*)))
         (selected (shown-selection box)))
    (multiple-value-bind (step baseline) (line-metrics context box)
      (loop :for (start end) :in (widgets:paragraph-state-lines state)
            :for line :from 0
            :for top = (+ y (* line step))
            :do (when selected
                  (draw-selection-on-line context list font text start end selected x top step))
                (core:context-push-text context list font
                                        (if (< line (length strings))
                                            (svref strings line)
                                            (subseq text start end))
                                        x (+ top baseline) color)))))

(defun draw-button (box context list x y)
  (let* ((w (box:box-w box)) (h (box:box-h box))
         (style (box:box-n3 box))
         (icon (box:box-data box))
         (text (box:box-text box))
         (radius (theme:theme-radius theme:*theme*)))
    (multiple-value-bind (state focused) (look-state box)
      (when focused
        (draw-focus-ring list x y w h radius))
      (let* ((fill (case style
                     (0 (theme:button-color theme:*theme* state))
                     (1 (case state
                          (:normal (theme:theme-panel theme:*theme*))
                          (:hover (theme:theme-row-hover theme:*theme*))
                          (:pressed (theme:mix-colors (theme:theme-panel theme:*theme*)
                                                      (theme:theme-text theme:*theme*) 0.2))
                          (:disabled (theme:theme-button-disabled theme:*theme*))))
                     (2 (case state
                          (:hover (theme:theme-row-hover theme:*theme*))
                          (:pressed (theme:mix-colors (theme:theme-background theme:*theme*)
                                                      (theme:theme-text theme:*theme*) 0.2))
                          (t nil)))))
             (fg (cond ((eq state :disabled) (theme:theme-dim-text theme:*theme*))
                       ((zerop style) (theme:theme-button-text theme:*theme*))
                       (t (theme:theme-text theme:*theme*)))))
        (when fill
          (core:push-rounded-rect list x y w h radius fill))
        (when (= style 1)
          (core:push-rounded-stroke list x y w h radius 1f0 (theme:theme-field-border theme:*theme*)))
        (let ((cursor-x (+ x (theme:theme-button-padding-x theme:*theme*))))
          (when icon
            (let ((iw (float (core:image-width icon) 1f0))
                  (ih (float (core:image-height icon) 1f0)))
              (core:context-push-image context list icon cursor-x (+ y (/ (- h ih) 2f0)) iw ih :tint fg)
              (incf cursor-x (+ iw 6f0))))
          (when (plusp (length text))
            (let ((font (widgets:ui-font context box)))
              (multiple-value-bind (width ascent descent) (core:context-measure context font text)
                (declare (ignore width))
                (core:context-push-text context list font text
                                        cursor-x
                                        (+ y (/ (- h (+ ascent descent)) 2f0) ascent)
                                        fg)))))))))

(defun draw-text-field (box context list x y)
  (let* ((w (box:box-w box)) (h (box:box-h box))
         (field (box:box-data box))
         (state (text-widgets:shown-text-state field (text-widgets:field-state-state field)))
         (font (widgets:ui-font context box))
         (string (core:text-state-string state))
         (start (text-widgets:field-state-view-start field))
         (focused (nth-value 1 (look-state box)))
         (enabled (box:box-enabled box)))
    (multiple-value-bind (height ascent) (line-metrics context box)
      (declare (ignore height))
      ;; A plain field is its text alone until it has the keyboard, or is invalid.
      (unless (and (eql (box:box-n2 box) 1f0) (not focused) (zerop (box:box-n3 box)))
        (draw-outlined-box list x y w h
                           (cond ((not enabled) (theme:theme-field-disabled theme:*theme*))
                                 ((plusp (box:box-n3 box)) (theme:theme-field-invalid theme:*theme*))
                                 (t (theme:theme-field-fill theme:*theme*)))
                           focused))
      (let* ((side (theme:theme-field-padding-x theme:*theme*))
             (pad (theme:theme-field-padding-y theme:*theme*))
             (inner (- w (* 2 side)))
             (shown (fit-text context font (subseq string start) inner))
             (end (+ start (length shown)))
             (left (+ x side (text-widgets:field-text-offset context font field inner))))
        (flet ((x-at (index)
                 (+ left (core:context-caret-x context font shown
                                               (max 0 (min (length shown) (- index start)))))))
          (when (and (core:text-state-selection-p state) focused)
            (let ((from (max start (core:text-state-selection-start state)))
                  (to (min end (core:text-state-selection-end state))))
              (when (< from to)
                (core:push-rect list (x-at from) (+ y pad -2) (- (x-at to) (x-at from))
                                (max 0f0 (- h (* 2 (- pad 2))))
                                (theme:theme-selection theme:*theme*)))))
          (core:context-push-text context list font shown left (+ y pad ascent)
                                  (if enabled (theme:theme-text theme:*theme*) (theme:theme-dim-text theme:*theme*)))
          ;; Empty, what it says to type there, dimmed.
          ;; In the middle of a field aligned :CENTER, as its text would be.
          (when (and (zerop (length string)) (plusp (length (text-widgets:field-state-placeholder field)))
                     (null (text-widgets:marked-range field (text-widgets:field-state-state field))))
            (let* ((placeholder (fit-text context font (text-widgets:field-state-placeholder field) inner))
                   (indent (if (eq (text-widgets:field-state-align field) :center)
                               (max 0f0 (/ (- inner (core:context-caret-x context font placeholder
                                                                          (length placeholder)))
                                           2f0))
                               0f0)))
              (core:context-push-text context list font placeholder (+ x side indent) (+ y pad ascent)
                                      (theme:theme-dim-text theme:*theme*))))
          ;; What the input method is composing, underlined, and the part it has selected more so.
          (multiple-value-bind (from to chosen-from chosen-to)
              (text-widgets:marked-range field (text-widgets:field-state-state field))
            (when from
              (flet ((underline (a b thickness)
                       (let ((a (max a start)) (b (min b end)))
                         (when (< a b)
                           (core:push-rect list (x-at a) (+ y pad ascent 2) (- (x-at b) (x-at a))
                                           thickness (theme:theme-text theme:*theme*))))))
                (underline from to 1f0)
                (underline chosen-from chosen-to 2f0))))
          (when (and focused (not (core:text-state-selection-p state))
                     (<= start (core:text-state-caret state) end))
            (core:push-rect list (x-at (core:text-state-caret state)) (+ y pad -1) 1.5f0
                            (max 0f0 (- h (* 2 (- pad 1))))
                            (theme:theme-caret theme:*theme*))))))))

(defun draw-text-area (box context list x y)
  (let* ((w (box:box-w box)) (h (box:box-h box))
         (area (box:box-data box))
         (state (text-widgets:shown-text-state area (text-widgets:area-state-state area)))
         (string (core:text-state-string state))
         (lines (text-widgets:area-state-lines area))
         (offset (text-widgets:area-state-offset area))
         (font (widgets:ui-font context box))
         (focused (nth-value 1 (look-state box)))
         (enabled (box:box-enabled box))
         (selecting (and focused (core:text-state-selection-p state)))
         (from (core:text-state-selection-start state))
         (to (core:text-state-selection-end state))
         (gutter (text-widgets:area-state-gutter area))
         (numbered (and (text-widgets:area-state-numbered area) (plusp gutter)))
         (marks (text-widgets:area-state-marks area))
         ;; The numbers end a gap (as wide as the padding) before the lines start.
         (numbers-right (+ x gutter))
         (left (+ x (theme:theme-field-padding-x theme:*theme*) gutter))
         (pad (theme:theme-field-padding-y theme:*theme*))
         (number 0))
    (multiple-value-bind (height ascent) (line-metrics context box)
      ;; A plain area is its text alone until it has the keyboard.
      (unless (and (>= (box:box-n2 box) 2f0) (not focused))
        (draw-outlined-box list x y w h
                           (if enabled (theme:theme-field-fill theme:*theme*) (theme:theme-field-disabled theme:*theme*))
                           focused))
      (core:push-clip list (+ x 1) (+ y 1) (- w 2) (- h 2))
      (when (and numbered (not (and (>= (box:box-n2 box) 2f0) (not focused))))
        ;; A rule between the numbers and the lines, halfway along the gap (a plain one has none
        ;; until it has the keyboard).
        (core:push-rect list (+ numbers-right (floor (theme:theme-field-padding-x theme:*theme*) 2)) (+ y 1)
                        1f0 (- h 2) (theme:theme-field-border theme:*theme*)))
      (loop :for line :across lines
            :for row :from 0
            :for top = (- (+ y pad (* row height)) offset)
            ;; A row that starts a line has its number; one where a long line goes on has none.
            :for starts = (or (zerop (car line))
                              (char= (char string (1- (car line))) #\Linefeed))
            :do (when starts (incf number))
            :when (and (< top (+ y h)) (> (+ top height) y))
              :do (let* ((start (car line))
                         (end (cdr line))
                         (text (subseq string start end))
                         (mark (and numbered (assoc number marks))))
                    (when mark
                      ;; The band behind the line, and a bar of the mark's colour at its left.
                      (core:push-rect list (+ x 1) top (- w 2) height (third mark))
                      (core:push-rect list (+ x 1) top 3f0 height (second mark)))
                    (when (and numbered starts)
                      (let ((digits (princ-to-string number)))
                        (core:context-push-text context list font digits
                                                (- numbers-right
                                                   (core:context-caret-x context font digits (length digits)))
                                                (+ top ascent)
                                                (if mark (theme:theme-text theme:*theme*) (theme:theme-dim-text theme:*theme*)))))
                    (flet ((x-at (index)
                             (+ left (core:context-caret-x context font text (- index start)))))
                      (when (and selecting (< from (1+ end)) (> to start))
                        (let* ((a (max from start))
                               (b (min to end))
                               ;; A selection that goes on past the end of the line takes a little
                               ;; more, for the line feed.
                               (more (if (> to end) 4f0 0f0)))
                          (when (or (< a b) (plusp more))
                            (core:push-rect list (x-at a) top (+ (- (x-at (max a b)) (x-at a)) more)
                                            height (theme:theme-selection theme:*theme*)))))
                      (core:context-push-text context list font text left (+ top ascent)
                                              (if enabled (theme:theme-text theme:*theme*) (theme:theme-dim-text theme:*theme*)))
                      ;; What the input method is composing, underlined where it is on this line.
                      (multiple-value-bind (marked-from marked-to chosen-from chosen-to)
                          (text-widgets:marked-range area (text-widgets:area-state-state area))
                        (when marked-from
                          (flet ((underline (a b thickness)
                                   (let ((a (max a start)) (b (min b end)))
                                     (when (< a b)
                                       (core:push-rect list (x-at a) (+ top ascent 2) (- (x-at b) (x-at a))
                                                       thickness (theme:theme-text theme:*theme*))))))
                            (underline marked-from marked-to 1f0)
                            (underline chosen-from chosen-to 2f0)))))))
      (when (and (zerop (length string))
                 (plusp (length (text-widgets:area-state-placeholder area)))
                 (null (text-widgets:marked-range area (text-widgets:area-state-state area))))
        (core:context-push-text context list font
                                (fit-text context font (text-widgets:area-state-placeholder area)
                                          (max 1f0 (- w (- left x) (theme:theme-field-padding-x theme:*theme*))))
                                left (+ y pad ascent) (theme:theme-dim-text theme:*theme*)))
      (when (and focused (not (text-widgets:area-state-read-only area))
                 (not (core:text-state-selection-p state)) (plusp (length lines)))
        (let* ((caret (core:text-state-caret state))
               (row (text-widgets:area-line-of lines caret))
               (line (svref lines row))
               (top (- (+ y pad (* row height)) offset)))
          (core:push-rect list (+ left (core:context-caret-x context font (subseq string (car line) (cdr line))
                                                             (- caret (car line))))
                          (+ top 1) 1.5f0 (- height 2) (theme:theme-caret theme:*theme*))))
      (core:push-unclip list))))

(defun draw-slider (box list x y)
  (let* ((w (box:box-w box)) (h (box:box-h box))
         (thumb-x (+ x (/ widgets:+thumb-size+ 2) (* (max 1f0 (- w widgets:+thumb-size+)) (box:box-n1 box))))
         (middle (+ y (/ h 2))))
    (when (= (box:box-n2 box) 1f0)
      (return-from draw-slider (draw-line-slider box list x thumb-x middle)))
    (core:push-rounded-rect list x (- middle 3) w 6 3 (theme:theme-track theme:*theme*))
    (core:push-rounded-rect list x (- middle 3) (- thumb-x x) 6 3 (theme:theme-row-selected theme:*theme*))
    (when (nth-value 1 (look-state box))
      (core:push-rounded-rect list (- thumb-x (/ widgets:+thumb-size+ 2) 2) (- middle (/ widgets:+thumb-size+ 2) 2)
                              (+ widgets:+thumb-size+ 4) (+ widgets:+thumb-size+ 4) (+ (/ widgets:+thumb-size+ 2) 2)
                              (theme:theme-ring theme:*theme*)))
    (core:push-rounded-rect list (- thumb-x (/ widgets:+thumb-size+ 2)) (- middle (/ widgets:+thumb-size+ 2))
                            widgets:+thumb-size+ widgets:+thumb-size+ (/ widgets:+thumb-size+ 2) (theme:theme-thumb theme:*theme*))))

(defun draw-line-slider (box list x thumb-x middle)
  "A slider of the :LINE style: a hairline in the field's border colour, drawn over in the text's
colour, thicker, from its start to the thumb, an upright bar in the text's colour, ringed when it has
the keyboard."
  (let ((text (if (box:box-enabled box) (theme:theme-text theme:*theme*) (theme:theme-dim-text theme:*theme*)))
        (bar 3f0) (tall 16f0))
    (core:push-rounded-rect list x (- middle 0.5f0) (box:box-w box) 1 0 (theme:theme-field-border theme:*theme*))
    (core:push-rounded-rect list x (- middle 1) (- thumb-x x) 2 0 text)
    (when (nth-value 1 (look-state box))
      (core:push-rounded-rect list (- thumb-x (/ bar 2) 3) (- middle (/ tall 2) 3) (+ bar 6) (+ tall 6) 2
                              (theme:theme-ring theme:*theme*)))
    (core:push-rounded-rect list (- thumb-x (/ bar 2)) (- middle (/ tall 2)) bar tall 0 text)))

(defun draw-progress (box list x y)
  (let* ((w (box:box-w box)) (h (box:box-h box))
         (filled (* w (box:box-n1 box))))
    (core:push-rounded-rect list x y w h (* 0.5f0 h) (theme:theme-track theme:*theme*))
    (when (> filled 0f0)
      (core:push-rounded-rect list x y (max filled h) h (* 0.5f0 h) (theme:theme-thumb theme:*theme*)))))

(defun draw-segments (box context list x y)
  "A choice drawn as joined segments: one rounded field, the chosen segment filled in the selected
row's colour with its words in the button's text colour, and a line between the others."
  (let* ((font (widgets:ui-font context box))
         (options (car (box:box-data box)))
         (state (cdr (box:box-data box)))
         (h (widgets:choice-state-option-height state))
         (w (box:box-w box))
         (radius (theme:theme-radius theme:*theme*))
         (selected (box:box-n3 box))
         (focused (nth-value 1 (look-state box))))
    (when focused
      (draw-focus-ring list x y w h radius))
    (core:push-rounded-rect list x y w h radius (theme:theme-field-border theme:*theme*))
    (core:push-rounded-rect list (+ x 1) (+ y 1) (- w 2) (- h 2) (max 0 (1- radius))
                            (theme:theme-field-fill theme:*theme*))
    (multiple-value-bind (height ascent) (line-metrics context box)
      (declare (ignore height))
      (loop :for option :in options
            :for i :from 0
            :do (let ((left (+ x (svref (widgets:choice-state-lefts state) i)))
                      (width (svref (widgets:choice-state-widths state) i)))
                  (cond ((= i selected)
                         (core:push-rounded-rect list (+ left 2) (+ y 2) (- width 4) (- h 4)
                                                 (max 0 (- radius 2)) (theme:theme-row-selected theme:*theme*)))
                        ;; A line between two segments, neither of them the chosen one.
                        ((and (plusp i) (/= (1- i) selected))
                         (core:push-rect list left (+ y 5) 1 (- h 10) (theme:theme-field-border theme:*theme*))))
                  (core:context-push-text context list font option
                                          (+ left (/ (- width (core:context-measure context font option)) 2))
                                          (+ y (/ (- h (+ ascent 4f0)) 2) ascent)
                                          (cond ((not (box:box-enabled box)) (theme:theme-dim-text theme:*theme*))
                                                ((= i selected) (theme:theme-button-text theme:*theme*))
                                                (t (theme:theme-text theme:*theme*)))))))))

(defun draw-choice (box context list x y)
  (case (box:box-main-align box)
    (:segmented (draw-segments box context list x y))
    (:tabs (draw-tabs box context list x y))
    (t (draw-radio-choice box context list x y))))

(defun draw-tabs (box context list x y)
  "The tabs of a tab bar: a hairline along the bottom (unless it was asked to have none), each tab's
words, dim but for the chosen one's, which has a bar of the selection's colour under it (the ring's
when the bar has the keyboard)."
  (let* ((font (widgets:ui-font context box))
         (options (car (box:box-data box)))
         (state (cdr (box:box-data box)))
         (h (widgets:choice-state-option-height state))
         (selected (box:box-n3 box))
         (focused (nth-value 1 (look-state box))))
    (unless (eql (box:box-n2 box) 1f0)
      (core:push-rect list x (+ y h -1) (box:box-w box) 1 (theme:theme-field-border theme:*theme*)))
    (multiple-value-bind (height ascent) (line-metrics context box)
      (declare (ignore height))
      (loop :for option :in options
            :for i :from 0
            :do (let ((left (+ x (svref (widgets:choice-state-lefts state) i)))
                      (width (svref (widgets:choice-state-widths state) i)))
                  (when (= i selected)
                    (core:push-rect list (+ left 4) (+ y h -3) (- width 8) 3
                                    (if focused (theme:theme-ring theme:*theme*) (theme:theme-row-selected theme:*theme*))))
                  (core:context-push-text context list font option
                                          (+ left (/ (- width (core:context-measure context font option)) 2))
                                          (+ y (/ (- h (+ ascent 4f0)) 2) ascent)
                                          (if (and (= i selected) (box:box-enabled box))
                                              (theme:theme-text theme:*theme*)
                                              (theme:theme-dim-text theme:*theme*))))))))

(defun draw-radio-choice (box context list x y)
  (let* ((font (widgets:ui-font context box))
         (options (car (box:box-data box)))
         (state (cdr (box:box-data box)))
         (h (widgets:choice-state-option-height state))
         (selected (box:box-n3 box))
         (focused (nth-value 1 (look-state box))))
    (multiple-value-bind (height ascent) (line-metrics context box)
      (declare (ignore height))
      (loop :for option :in options
            :for i :from 0
            :do (let* ((left (+ x (svref (widgets:choice-state-lefts state) i)))
                       (row (+ y (svref (widgets:choice-state-tops state) i)))
                       (top (+ row (/ (- h widgets:+dot-size+) 2))))
                  (when (and focused (= i selected))
                    (draw-focus-ring list left top widgets:+dot-size+ widgets:+dot-size+ (/ widgets:+dot-size+ 2)))
                  (core:push-rounded-rect list left top widgets:+dot-size+ widgets:+dot-size+ (/ widgets:+dot-size+ 2)
                                          (theme:theme-field-border theme:*theme*))
                  (core:push-rounded-rect list (+ left 1) (+ top 1) (- widgets:+dot-size+ 2) (- widgets:+dot-size+ 2)
                                          (/ (- widgets:+dot-size+ 2) 2) (theme:theme-field-fill theme:*theme*))
                  (when (= i selected)
                    (core:push-rounded-rect list (+ left 4) (+ top 4) (- widgets:+dot-size+ 8) (- widgets:+dot-size+ 8)
                                            (/ (- widgets:+dot-size+ 8) 2) (theme:theme-row-selected theme:*theme*)))
                  (core:context-push-text context list font option (+ left widgets:+dot-size+ 6f0)
                                          (+ row (/ (- h (+ ascent 4f0)) 2) ascent)
                                          (if (box:box-enabled box) (theme:theme-text theme:*theme*) (theme:theme-dim-text theme:*theme*))))))))

(defun draw-field-dropdown (box context list x y)
  "A dropdown drawn as a field: its edge and fill, its option in the text's colour, and an arrow down
at the right."
  (let ((w (box:box-w box)) (h (box:box-h box))
        (font (widgets:ui-font context box))
        (enabled (box:box-enabled box))
        (color (if (box:box-enabled box) (theme:theme-text theme:*theme*) (theme:theme-dim-text theme:*theme*))))
    (draw-outlined-box list x y w h
                       (if enabled (theme:theme-field-fill theme:*theme*) (theme:theme-field-disabled theme:*theme*))
                       (nth-value 1 (look-state box)))
    (multiple-value-bind (width ascent) (core:context-measure context font (box:box-text box))
      (declare (ignore width))
      (core:context-push-text context list font (fit-text context font (box:box-text box) (- w 40))
                              (+ x (theme:theme-field-padding-x theme:*theme*)) (+ y 7 ascent) color)
      ;; An arrow down, as a chevron's point.
      (let ((cx (+ x w -16)) (cy (+ y (/ h 2) -2)))
        (loop :for i :from 0 :below 4
              :do (core:push-rect list (- cx (- 3 i)) (+ cy i) 1.5 1 color)
                  (core:push-rect list (+ cx (- 3 i) -0.5) (+ cy i) 1.5 1 color))))))

(defun draw-plain-dropdown (box context list x y)
  "A dropdown drawn as its option's words alone: underlined while the pointer is on it or its menu is
open, and ringed while it has the keyboard."
  (let ((w (box:box-w box)) (h (box:box-h box))
        (font (widgets:ui-font context box))
        (color (if (box:box-enabled box) (theme:theme-text theme:*theme*) (theme:theme-dim-text theme:*theme*))))
    (multiple-value-bind (state focused) (look-state box)
      (when focused
        (core:push-rounded-rect list (- x 3) (- y 1) (+ w 6) (+ h 2) 3 (theme:theme-ring theme:*theme*))
        (core:push-rounded-rect list (- x 1) (+ y 1) (+ w 2) (- h 2) 2 (theme:theme-background theme:*theme*)))
      (multiple-value-bind (width ascent) (core:context-measure context font (box:box-text box))
        (declare (ignore width))
        (core:context-push-text context list font (fit-text context font (box:box-text box) w)
                                x (+ y 2 ascent) color))
      (when (or (member state '(:hover :pressed)) (eql (box:box-n3 box) 1))
        (core:push-rect list x (- (+ y h) 1) w 1 color)))))

(defun draw-dropdown (box context list x y)
  "A button that shows its option, with the arrows of a pop-up button at the right (or, its style
:field, a field: see DRAW-FIELD-DROPDOWN; :plain, its words: DRAW-PLAIN-DROPDOWN)."
  (when (eql (box:box-n2 box) 1f0)
    (return-from draw-dropdown (draw-field-dropdown box context list x y)))
  (when (eql (box:box-n2 box) 2f0)
    (return-from draw-dropdown (draw-plain-dropdown box context list x y)))
  (let ((w (box:box-w box)) (h (box:box-h box))
        (font (widgets:ui-font context box)))
    (multiple-value-bind (state focused) (look-state box)
      (when focused
        (draw-focus-ring list x y w h (theme:theme-radius theme:*theme*)))
      (core:push-rounded-rect list x y w h (theme:theme-radius theme:*theme*)
                              (theme:button-color theme:*theme* (if (eql (box:box-n3 box) 1) :pressed state)))
      (multiple-value-bind (width ascent) (core:context-measure context font (box:box-text box))
        (declare (ignore width))
        (core:context-push-text context list font (fit-text context font (box:box-text box) (- w 44))
                                (+ x (theme:theme-button-padding-x theme:*theme*))
                                (+ y (theme:theme-button-padding-y theme:*theme*) ascent)
                                (if (box:box-enabled box) (theme:theme-button-text theme:*theme*) (theme:theme-dim-text theme:*theme*)))
        ;; Two small arrows, one over the other.
        (let ((cx (+ x w -16)) (cy (+ y (/ h 2))))
          (loop :for i :from 0 :below 4
                :do (core:push-rect list (- cx i) (- cy 2 (- 3 i)) (+ 1 (* 2 i)) 1 (theme:theme-button-text theme:*theme*))
                    (core:push-rect list (- cx i) (+ cy 2 (- 3 i)) (+ 1 (* 2 i)) 1 (theme:theme-button-text theme:*theme*))))))))

(defun draw-menu-button (box context list x y)
  "A button whose words are followed by an arrow down, for the menu it opens."
  (let ((w (box:box-w box)) (h (box:box-h box))
        (font (widgets:ui-font context box)))
    (multiple-value-bind (state focused) (look-state box)
      (when focused
        (draw-focus-ring list x y w h (theme:theme-radius theme:*theme*)))
      (core:push-rounded-rect list x y w h (theme:theme-radius theme:*theme*)
                              (theme:button-color theme:*theme* (if (eql (box:box-n3 box) 1) :pressed state)))
      (multiple-value-bind (width ascent) (core:context-measure context font (box:box-text box))
        (declare (ignore width))
        (core:context-push-text context list font (box:box-text box)
                                (+ x (theme:theme-button-padding-x theme:*theme*))
                                (+ y (theme:theme-button-padding-y theme:*theme*) ascent)
                                (if (box:box-enabled box) (theme:theme-button-text theme:*theme*) (theme:theme-dim-text theme:*theme*)))
        (let ((cx (+ x w -16)) (cy (+ y (/ h 2) -1)))
          (loop :for i :from 0 :below 4
                :do (core:push-rect list (- cx (- 3 i)) (+ cy i) (+ 1 (* 2 (- 3 i))) 1
                                    (theme:theme-button-text theme:*theme*))))))))

(defun draw-tooltip (box context list x y)
  "Small words on a light background, with a thin edge."
  (let ((font (core:context-font context (theme:theme-font-name theme:*theme*) 13)))
    (core:push-rounded-rect list (- x 1) (- y 1) (+ (box:box-w box) 2) (+ (box:box-h box) 2) 5
                            (theme:theme-field-border theme:*theme*))
    (core:push-rounded-rect list x y (box:box-w box) (box:box-h box) 4 (theme:theme-tooltip theme:*theme*))
    (multiple-value-bind (width ascent) (core:context-measure context font (box:box-text box))
      (declare (ignore width))
      (core:context-push-text context list font (box:box-text box) (+ x (theme:spaced 8)) (+ y (theme:spaced 4) ascent)
                              (theme:theme-tooltip-text theme:*theme*)))))

(defun draw-toast (box context list x y)
  "Words on a light rounded background, as a tooltip but larger."
  (let ((font (widgets:ui-font context box)))
    (core:push-rounded-rect list x y (box:box-w box) (box:box-h box) 10 (theme:theme-tooltip theme:*theme*))
    (multiple-value-bind (width ascent) (core:context-measure context font (box:box-text box))
      (declare (ignore width))
      (core:context-push-text context list font (box:box-text box) (+ x (theme:spaced 16)) (+ y (theme:spaced 10) ascent)
                              (theme:theme-tooltip-text theme:*theme*)))))

(defun draw-menu-item (box context list x y)
  "A row of a menu: the highlight under it if it has it, the mark of the chosen one, and its words."
  (let ((font (widgets:ui-font context box))
        (highlighted (eql (box:box-n3 box) 1)))
    (when highlighted
      (core:push-rounded-rect list x y (box:box-w box) (box:box-h box) 4 (theme:theme-row-selected theme:*theme*)))
    (multiple-value-bind (height ascent) (line-metrics context box)
      (let ((baseline (+ y (/ (- (box:box-h box) height) 2) ascent)))
        (when (= (box:box-n2 box) 1f0)
          (core:context-push-text context list font "✓" (+ x 6) baseline (theme:theme-text theme:*theme*)))
        (core:context-push-text context list font (box:box-text box) (+ x overlays:+menu-check-width+) baseline
                                (if highlighted (theme:theme-button-text theme:*theme*) (theme:theme-text theme:*theme*)))))))

(defun draw-switch (box context list x y)
  "A track as wide as +SWITCH-WIDTH+ and half as tall, filled with the accent when on, and a knob at
the end it is at."
  (let* ((h (/ widgets:+switch-width+ 2))
         (top (+ y (/ (- (box:box-h box) h) 2)))
         (on (eql (box:box-n3 box) 1))
         (enabled (box:box-enabled box))
         (focused (nth-value 1 (look-state box)))
         (knob (- h 4)))
    (when focused
      (draw-focus-ring list x top widgets:+switch-width+ h (/ h 2)))
    (core:push-rounded-rect list x top widgets:+switch-width+ h (/ h 2)
                            (if on (theme:theme-row-selected theme:*theme*) (theme:theme-track theme:*theme*)))
    (core:push-rounded-rect list (if on (+ x widgets:+switch-width+ (- knob) -2) (+ x 2)) (+ top 2) knob knob
                            (/ knob 2) (if enabled (theme:theme-thumb theme:*theme*) (theme:theme-dim-text theme:*theme*)))
    (multiple-value-bind (height ascent) (line-metrics context box)
      (declare (ignore height))
      (core:context-push-text context list (widgets:ui-font context box) (box:box-text box) (+ x widgets:+switch-width+ 8f0)
                              (+ y (/ (- (box:box-h box) (+ ascent 4f0)) 2) ascent)
                              (if enabled (theme:theme-text theme:*theme*) (theme:theme-dim-text theme:*theme*))))))

(defun draw-spinner (box list x y)
  "+SPINNER-STEPS+ dots round a ring, the one at the step the spinner is at the brightest and those
behind it fading."
  (let* ((size (min (box:box-w box) (box:box-h box)))
         (dot (max 2f0 (* size 0.22f0)))
         (radius (/ (- size dot) 2))
         (cx (+ x (/ (box:box-w box) 2)))
         (cy (+ y (/ (box:box-h box) 2)))
         (step (box:box-n3 box)))
    (dotimes (i widgets:+spinner-steps+)
      (let* ((angle (* 2 pi (/ i widgets:+spinner-steps+)))
             (behind (mod (- step i) widgets:+spinner-steps+))
             (alpha (max 40 (- 255 (* behind 30)))))
        (core:push-rounded-rect list (- (+ cx (* radius (float (sin angle) 1f0))) (/ dot 2))
                                (- (- cy (* radius (float (cos angle) 1f0))) (/ dot 2))
                                dot dot (/ dot 2)
                                (logior (logand (theme:theme-text theme:*theme*) #xFFFFFF00) alpha))))))

(defun draw-list-box (box context list x y)
  (let* ((font (widgets:ui-font context box))
         (w (box:box-w box)) (h (box:box-h box))
         (items (car (box:box-data box)))
         (state (cdr (box:box-data box)))
         (top (widgets:list-state-top state))
         (rows (box:box-n3 box))
         (count (length items))
         (selected (round (box:box-n2 box)))
         (row-height (theme:theme-row-height theme:*theme*)))
    (multiple-value-bind (height ascent) (line-metrics context box)
      (declare (ignore height))
      (draw-outlined-box list x y w h (theme:theme-field-fill theme:*theme*) (nth-value 1 (look-state box)))
      (loop :for item :in (nthcdr top items)
            :for index :from top
            :for i :from 0 :below rows
            :do (let ((row-y (+ y 1 (* i row-height))))
                  (when (= index selected)
                    (core:push-rounded-rect list (+ x 3) row-y (- w 6 (if (> count rows) 8 0))
                                            row-height 4 (theme:theme-row-selected theme:*theme*)))
                  (core:context-push-text context list font (fit-text context font item (- w 24))
                                          (+ x 10) (+ row-y (/ (- row-height (+ ascent 4)) 2) ascent)
                                          ;; On the highlight, as a menu's highlighted row is.
                                          (if (= index selected)
                                              (theme:theme-button-text theme:*theme*)
                                              (theme:theme-text theme:*theme*)))))
      (when (> count rows)
        (let* ((track (- h 8))
               (bar (max 12f0 (* track (/ (float rows 1f0) count))))
               (travel (- track bar))
               (max-top (max 1 (- count rows)))
               (position (* travel (/ (float top 1f0) max-top))))
          (core:push-rounded-rect list (+ x w -8) (+ y 4 position) 4 bar 2 (theme:theme-field-border theme:*theme*)))))))

(defconstant +most-divider-dashes+ 4096
  "The most dashes a dashed divider is drawn in; one that would need more is drawn solid, as it
would look.")

(defun divider-dash (dash)
  "The length of a dash of a divider whose dash is DASH, (dash . gap) in points, and how far apart
the dashes start, as two values: each to the nearest quarter point, as a dashed stroke's are, the
dash at least a quarter; or NIL if the gap comes to nothing, and the divider is solid."
  (flet ((quarters (points) (/ (round (* 4 points)) 4f0)))
    (let ((on (max 0.25f0 (quarters (car dash))))
          (gap (quarters (cdr dash))))
      (if (zerop gap)
          nil
          (values on (+ on gap))))))

(defun draw-tick-box (context list x top focused enabled)
  "A check box of the :TICK style that is checked, at X, TOP: filled with the theme's button colour
(its accent) with a tick in the button's text colour, or, disabled, its disabled colour with the tick
dim, as a disabled button's words are; with the theme's corners, as the box is when it is not checked,
and ringed if FOCUSED."
  (let* ((size widgets:+dot-size+)
         (theme theme:*theme*)
         (radius (theme:theme-radius theme))
         (font (core:context-font context "System" 12 :bold))
         (tick (string (code-char #x2713))))
    (when focused
      (draw-focus-ring list x top size size radius))
    (core:push-rounded-rect list x top size size radius
                            (if enabled (theme:theme-button theme) (theme:theme-button-disabled theme)))
    (multiple-value-bind (width ascent descent) (core:context-measure context font tick)
      (core:context-push-text context list font tick
                              (+ x (/ (- size width) 2))
                              (+ top (/ (- size (+ ascent descent)) 2) ascent)
                              (if enabled (theme:theme-button-text theme) (theme:theme-dim-text theme))))))

(defun draw-checkbox (box context list x y)
  (let ((top (+ y (/ (- (box:box-h box) widgets:+dot-size+) 2)))
        (focused (nth-value 1 (look-state box))))
    (cond ((and (eql (box:box-n3 box) 1) (= (box:box-n2 box) 1f0))
           ;; :TICK, checked: the box filled with the accent, a tick in it.
           (draw-tick-box context list x top focused (box:box-enabled box)))
          (t
           (draw-outlined-box list x top widgets:+dot-size+ widgets:+dot-size+
                              (theme:theme-field-fill theme:*theme*) focused)
           (when (eql (box:box-n3 box) 1)
             (core:push-rounded-rect list (+ x 4) (+ top 4) (- widgets:+dot-size+ 8)
                                     (- widgets:+dot-size+ 8) 2f0
                                     (theme:theme-row-selected theme:*theme*)))))
    (multiple-value-bind (height ascent) (line-metrics context box)
      (declare (ignore height))
      (core:context-push-text context list (widgets:ui-font context box) (box:box-text box) (+ x widgets:+dot-size+ 6f0)
                              (+ y (/ (- (box:box-h box) (+ ascent 4f0)) 2) ascent)
                              (if (box:box-enabled box) (theme:theme-text theme:*theme*) (theme:theme-dim-text theme:*theme*))))))

(defun draw-leaf (box context list x y)
  (ecase (box:box-kind box)
    (:label (draw-label box context list x y))
    (:paragraph (draw-paragraph box context list x y))
    (:button (draw-button box context list x y))
    ((:text-field :combo-box) (draw-text-field box context list x y))
    (:text-area (draw-text-area box context list x y))
    (:slider (draw-slider box list x y))
    (:progress (draw-progress box list x y))
    (:image (core:context-push-image context list (box:box-data box) x y (box:box-w box) (box:box-h box)
                                     :tint (box:box-color box) :opacity (box:box-n1 box)))
    (:choice (draw-choice box context list x y))
    (:checkbox (draw-checkbox box context list x y))
    (:switch (draw-switch box context list x y))
    (:dropdown (draw-dropdown box context list x y))
    (:menu-button (draw-menu-button box context list x y))
    (:menu-item (draw-menu-item box context list x y))
    (:tooltip (draw-tooltip box context list x y))
    (:toast (draw-toast box context list x y))
    (:spinner (draw-spinner box list x y))
    (:splitter (draw-splitter box list x y))
    (:list-box (draw-list-box box context list x y))))

;; The divider of a split: a hairline down (or across) its middle, the ring's colour and wider under
;; the pointer, pressed, or with the keyboard.
(defun draw-splitter (box list x y)
  (multiple-value-bind (state focused) (look-state box)
    (let* ((w (box:box-w box)) (h (box:box-h box))
           (strong (or focused (member state '(:hover :pressed))))
           (thick (if strong 2f0 1f0))
           (color (if strong (theme:theme-ring theme:*theme*) (theme:theme-field-border theme:*theme*))))
      (if (zerop (box:box-n3 box))
          (core:push-rect list (+ x (/ (- w thick) 2)) y thick h color)
          (core:push-rect list x (+ y (/ (- h thick) 2)) w thick color)))))

(defun draw-menu-bar (box list x y)
  "The bar at the right edge of a menu that shows some of its rows, which says where they are among
them all: (BOX-N3 BOX) rows, (BOX-N2 BOX) shown from the row (BOX-N1 BOX)."
  (let ((count (box:box-n3 box))
        (shown (box:box-n2 box))
        (top (box:box-n1 box)))
    (when (< 0 shown count)
      (let* ((track (- (box:box-h box) 8))
             (bar (max 12f0 (* track (/ shown count))))
             (position (* (- track bar) (/ top (max 1 (- count shown))))))
        (core:push-rounded-rect list (+ x (box:box-w box) -6) (+ y 4 position) 3 bar 1.5
                                (theme:theme-field-border theme:*theme*))))))

(defun draw-scroll-bar (box list x y)
  "The bar at the right edge of the scroll container BOX that says how much of what is inside shows,
and where: drawn only when not all of it does."
  (let* ((state (box:box-data box))
         (h (box:box-h box))
         (content (widgets:scroll-state-content-height state)))
    (when (> content h)
      (let* ((track (- h 8))
             (bar (max 12f0 (float (* track (/ h content)) 1f0)))
             (position (float (* (- track bar) (/ (widgets:scroll-state-offset state) (- content h))) 1f0)))
        (core:push-rounded-rect list (+ x (box:box-w box) -8) (+ y 4 position) 4 bar 2
                                (theme:theme-field-border theme:*theme*))))))

;;; --- the cache ---

(defun prune-paint-cache (ui)
  "Drop paint-cache entries not used in the current build once the cache has grown far past the
live box count (e.g., scrolling a lazy-list with unique row keys)."
  (let ((cache (ui:ui-paint-cache ui))
        (stamp (ui:ui-build-stamp ui)))
    (when (> (hash-table-count cache) (+ 256 (* 2 (ui:ui-count ui))))
      (maphash (lambda (key entry)
                 (when (< (entry-stamp entry) (- stamp 16))
                   (remhash key cache)))
               cache))))

(defun paint-cached (ui box context list x y)
  "Draw the leaf BOX at X, Y: from what was kept for it if its hash is the same as when it was
kept, and otherwise afresh, which is then kept."
  (let* ((key (box:box-key box))
         (hash (box:box-paint-hash box))
         (cache (ui:ui-paint-cache ui))
         (entry (or (gethash key cache)
                    (progn
                      (prune-paint-cache ui)
                      (setf (gethash key cache) (make-entry)))))
         (salt (case (box:box-kind box)
                 (:paragraph (widgets:paragraph-state-generation (box:box-data box)))
                 (:text-area (text-widgets:area-state-generation (box:box-data box)))
                 (t 0)))
         (fragment (entry-fragment entry)))
    (setf (entry-stamp entry) (ui:ui-build-stamp ui))
    (unless (and (= (entry-hash entry) hash)
                 (= (entry-salt entry) salt)
                 (= (entry-width entry) (box:box-w box))
                 (= (entry-height entry) (box:box-h box)))
      (loop
        (core:clear-display-list fragment)
        (handler-case (progn (draw-leaf box context fragment 0f0 0f0)
                             (return))
          (core:display-list-full ()
            (setf fragment (core:make-display-list :capacity (* 2 (core:display-list-capacity fragment)))
                  (entry-fragment entry) fragment))))
      (setf (entry-hash entry) hash
            (entry-salt entry) salt
            (entry-width entry) (box:box-w box)
            (entry-height entry) (box:box-h box)))
    (let ((scale (core:context-scale context)))
      (core:append-display-list list fragment (snap-to-pixel x scale) (snap-to-pixel y scale)))))

(defun paint-box (ui box context list x y)
  "Draw BOX, whose parent is at X, Y in the window, and everything in it."
  (let ((theme:*theme* (box:box-theme box)))
    (let ((x (+ x (box:box-x box)))
          (y (+ y (box:box-y box))))
      (ecase (box:box-kind box)
        ((:label :paragraph :button :text-field :combo-box :text-area :slider :progress :image :choice :checkbox :switch :spinner
          :list-box :dropdown :menu-button :menu-item :tooltip
          :toast :splitter)
         (paint-cached ui box context list x y))
        (:canvas
         ;; Laid out at another size than it was painted at: the next frame paints it at this one.
         (when (or (/= (box:box-w box) (box:box-n1 box)) (/= (box:box-h box) (box:box-n2 box)))
           (core:request-frame context))
         (let ((scale (core:context-scale context))
               (fragment (box:box-data box)))
           (let ((x (snap-to-pixel x scale)) (y (snap-to-pixel y scale)))
             (core:push-clip list x y (box:box-w box) (box:box-h box))
             (core:append-display-list list fragment x y)
             (core:push-unclip list))))
        (:scrim
         (core:push-rect list x y (box:box-w box) (box:box-h box) (theme:theme-scrim theme:*theme*)))
        (:divider
         (let ((color (or (box:box-color box) (theme:theme-field-border theme:*theme*)))
               (dash (box:box-border-dash box))
               (w (box:box-w box))
               (h (box:box-h box)))
           (multiple-value-bind (on step) (and dash (divider-dash dash))
             (let* ((vertical (= (box:box-n3 box) 1))
                    (length (if vertical h w)))
               (if (or (null on) (> (/ length step) +most-divider-dashes+))
                   (core:push-rect list x y w h color)
                   ;; Dashes along its length, the first at its start, the last cut where it
                   ;; ends; each placed from its number, so that none drifts along a long one.
                   (loop :for i :from 0
                         :for at := (* i step)
                         :while (< at length)
                         :do (let ((piece (min on (- length at))))
                               (if vertical
                                   (core:push-rect list x (+ y at) w piece color)
                                   (core:push-rect list (+ x at) y piece h color)))))))))
        ((:catcher :spacer))
        (:toasts (paint-children ui box context list x y))
        ((:popover :dialog)
         (core:push-rounded-rect list (- x 1) (- y 1) (+ (box:box-w box) 2) (+ (box:box-h box) 2) 11
                                 (theme:theme-field-border theme:*theme*))
         (core:push-rounded-rect list x y (box:box-w box) (box:box-h box) 10 (theme:theme-panel theme:*theme*))
         (paint-children ui box context list x y))
        (:menu
         (core:push-rounded-rect list (- x 1) (- y 1) (+ (box:box-w box) 2) (+ (box:box-h box) 2) 7
                                 (theme:theme-field-border theme:*theme*))
         (core:push-rounded-rect list x y (box:box-w box) (box:box-h box) 6 (theme:theme-panel theme:*theme*))
         (paint-children ui box context list x y)
         (draw-menu-bar box list x y))
        ((:pane :stage)
         ;; A pane of a split, and a stage, cut what does not fit at their edges.
         (core:push-clip list x y (box:box-w box) (box:box-h box))
         (paint-contents ui box context list x y)
         (core:push-unclip list))
        ((:scroll :lazy-list)
         (let ((h (box:box-h box)))
           (core:push-clip list x y (box:box-w box) h)
           (if (eq (box:box-kind box) :scroll)
               (loop :for child :across (box:box-children box)
                     :for cy = (box:box-y child)
                     :unless (or (< (+ cy (box:box-h child) 8f0) 0f0)
                                 (> (- cy 8f0) h))
                       :do (paint-box ui child context list x y))
               (paint-children ui box context list x y))
           (core:push-unclip list)
           (paint-ring-past-edges ui box context list x y)
           (draw-scroll-bar box list x y)))
        (:outline
         (let ((w (box:box-w box)) (h (box:box-h box)) (color (box:box-color box)))
           (if (eql (box:box-n1 box) 1f0)
               ;; Corner brackets, two points wide, just outside the edges, each arm ten long
               ;; (or a third of a side that is short).
               (let* ((l (- x 2)) (top (- y 2)) (r (+ x w)) (b (+ y h))
                      (across (min 10f0 (/ (+ w 4) 3))) (down (min 10f0 (/ (+ h 4) 3))))
                 (core:push-rect list l top across 2 color)
                 (core:push-rect list l top 2 down color)
                 (core:push-rect list (- (+ r 2) across) top across 2 color)
                 (core:push-rect list r top 2 down color)
                 (core:push-rect list l b across 2 color)
                 (core:push-rect list l (- (+ b 2) down) 2 down color)
                 (core:push-rect list (- (+ r 2) across) b across 2 color)
                 (core:push-rect list r (- (+ b 2) down) 2 down color))
               ;; A frame two points wide, inside the edges.
               (progn
                 (core:push-rect list x y w 2 color)
                 (core:push-rect list x (+ y h -2) w 2 color)
                 (core:push-rect list x y 2 h color)
                 (core:push-rect list (+ x w -2) y 2 h color)))))
        (:panel
         (draw-shadows box list x y)
         (core:push-rounded-rect list x y (box:box-w box) (box:box-h box) (box:box-n1 box)
                                 (or (box:box-color box) (theme:theme-panel theme:*theme*)))
         (draw-border box list x y)
         (paint-contents ui box context list x y))
        (:tree
         (when (nth-value 1 (look-state box))
           (core:push-rounded-stroke list (- x 2) (- y 2) (+ (box:box-w box) 4) (+ (box:box-h box) 4)
                                     (theme:theme-radius theme:*theme*) 2 (theme:theme-ring theme:*theme*)))
         (paint-contents ui box context list x y))
        (:tree-row
         (draw-tree-row box list x y)
         (paint-contents ui box context list x y))
        (:pressable
         (draw-shadows box list x y)
         (draw-pressable box list x y)
         (draw-border box list x y)
         (paint-contents ui box context list x y))
        ((:column :row :padding :sized :center :stack :context-area :grid :surface :drag-source :split)
         (paint-contents ui box context list x y))))))

;; A row of a tree view: the selection's colour if its item is selected, the hover colour under the
;; pointer, and before its words the mark of an item with children, pointing right while they are
;; hidden and down while they are shown.
(defun draw-tree-row (box list x y)
  (let ((w (box:box-w box)) (h (box:box-h box))
        (state (look-state box)))
    (cond ((= (box:box-n3 box) 1)
           (core:push-rounded-rect list x y w h 4 (theme:theme-row-selected theme:*theme*)))
          ((member state '(:hover :pressed))
           (core:push-rounded-rect list x y w h 4 (theme:theme-row-hover theme:*theme*))))
    (unless (zerop (box:box-n2 box))
      (let ((cx (+ x (box:box-pad-left box) -10)) (cy (+ y (/ h 2)))
            (color (theme:theme-dim-text theme:*theme*)))
        (if (= (box:box-n2 box) 1)
            (loop :for i :from 0 :below 4
                  :do (core:push-rect list (+ cx i) (- cy (- 3 i)) 1 (+ 1 (* 2 (- 3 i))) color))
            (loop :for i :from 0 :below 4
                  :do (core:push-rect list (- cx (- 3 i)) (+ cy i -1) (+ 1 (* 2 (- 3 i))) 1 color)))))))

(defun draw-pressable (box list x y)
  "The background of a pressable: its selected colour (the theme's selected row if none) for a toggle
that is on, a button's colours
for the look of a button, or its own colour (the panel's if none), mixed toward the text colour under
the pointer and more so pressed; with the ring when it has the keyboard."
  (multiple-value-bind (state focused) (look-state box)
    (let* ((w (box:box-w box)) (h (box:box-h box)) (radius (box:box-n1 box))
           (fill (cond ((= (box:box-n3 box) 2)
                        (let ((aux (box:box-aux box)))
                          (if (and aux (plusp (aref aux 0)))
                              (round (1- (aref aux 0)))
                              (theme:theme-row-selected theme:*theme*))))
                       ((= (box:box-n2 box) 1f0) (theme:button-color theme:*theme* state))
                       (t (let ((base (or (box:box-color box) (theme:theme-panel theme:*theme*))))
                            (case state
                              (:hover (theme:mix-colors base (theme:theme-text theme:*theme*) 0.08))
                              (:pressed (theme:mix-colors base (theme:theme-text theme:*theme*) 0.16))
                              (t base)))))))
      (when focused
        (draw-focus-ring list x y w h radius))
      (core:push-rounded-rect list x y w h radius fill))))

(defun draw-shadows (box list x y)
  "The shadows of a panel or a pressable, under it: each its rounded rectangle moved, grown by its
spread (and its corners with it), and blurred."
  (loop :for (dx dy blur spread color) :in (box:box-shadows box)
        :do (core:push-shadow list (+ x dx (- spread)) (+ y dy (- spread))
                              (max 0f0 (+ (box:box-w box) spread spread)) (max 0f0 (+ (box:box-h box) spread spread))
                              (max 0f0 (+ (box:box-n1 box) spread)) blur color)))

(defun draw-border (box list x y)
  "The edge of a panel or a pressable given a :border-color, inside it, dashed if it is given a
:border-dash."
  (when (and (box:box-border-color box) (plusp (box:box-border-width box)))
    (let ((dash (box:box-border-dash box)))
      (core:push-rounded-stroke list x y (box:box-w box) (box:box-h box) (box:box-n1 box) (box:box-border-width box)
                                (box:box-border-color box) (car dash) (cdr dash)))))

(defun paint-contents (ui box context list x y)
  "Draw what is in the container BOX. One given a greatest size (:height, :max-width ...) cuts off
what overflows its edges, and skips emitting GPU clip commands when its content fits."
  (if (and (or (>= (box:box-max-w box) 0f0) (>= (box:box-max-h box) 0f0))
           (box:box-overflows box))
      (progn
        (core:push-clip list x y (box:box-w box) (box:box-h box))
        (paint-children ui box context list x y)
        (core:push-unclip list))
      (paint-children ui box context list x y)))

;;; A scroll container or a lazy list clips what is in it to its edges, so that what is out of its
;;; window does not show; but the ring round what has the keyboard is drawn +RING-REACH+ points
;;; outside it, and at an edge that would be cut off. So after what is inside, the one that has the
;;; keyboard is drawn again, clipped to the band +RING-REACH+ wide just outside each edge that it is
;;; wholly inside of: nothing else of it can be there, so what shows there is its ring. An edge it
;;; reaches past (it is scrolled half out of the window) gets nothing, as the ring is cut off with
;;; the rest of it. The kept drawing is used, so this draws nothing new.

(defun focused-inside (box x y)
  "The box under BOX, whose parent is at X, Y, that has the keyboard, and the X and Y of its parent,
or NIL. A scroll container or a lazy list inside is not looked in, as it draws its own band."
  (loop :for child :across (box:box-children box)
        :do (when (nth-value 1 (look-state child))
              (return-from focused-inside (values child x y)))
            (unless (member (box:box-kind child) '(:scroll :lazy-list))
              (multiple-value-bind (found fx fy)
                  (focused-inside child (+ x (box:box-x child)) (+ y (box:box-y child)))
                (when found (return-from focused-inside (values found fx fy))))))
  nil)

(defun paint-ring-past-edges (ui box context list x y)
  "Draw the ring of what has the keyboard inside BOX, a scroll container or a lazy list at X, Y in the
window, where it reaches past BOX's edges."
  (when (zerop (ui:ui-focus ui))
    (return-from paint-ring-past-edges nil))
  (multiple-value-bind (focused px py) (focused-inside box x y)
    (when focused
      (let* ((r widgets:+ring-reach+)
             (w (box:box-w box)) (h (box:box-h box))
             (fx (+ px (box:box-x focused))) (fy (+ py (box:box-y focused)))
             (fw (box:box-w focused)) (fh (box:box-h focused))
             ;; Only emit a band on an edge when the focused widget's ring actually reaches it.
             (left (and (>= fx x) (< (- fx r) x)))
             (right (and (<= (+ fx fw) (+ x w)) (> (+ fx fw r) (+ x w))))
             (top (and (>= fy y) (< (- fy r) y)))
             (bottom (and (<= (+ fy fh) (+ y h)) (> (+ fy fh r) (+ y h))))
             ;; The bands above and below reach round the corners on a side the ring shows at.
             (band-left (if left (- x r) x))
             (band-width (- (if right (+ x w r) (+ x w)) band-left)))
        (flet ((band (bx by bw bh)
                 (core:push-clip list bx by bw bh)
                 (paint-box ui focused context list px py)
                 (core:push-unclip list)))
          (when top (band band-left (- y r) band-width r))
          (when bottom (band band-left (+ y h) band-width r))
          (when left (band (- x r) y r h))
          (when right (band (+ x w) y r h)))))))

(defun paint-children (ui box context list x y)
  (loop :for child :across (box:box-children box)
        :do (paint-box ui child context list x y)))
