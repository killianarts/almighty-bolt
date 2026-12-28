(defpackage #:almighty-bolt-theme-designer
  (:use #:cl)
  (:local-nicknames (#:bolt #:almighty-bolt))
  (:export #:make-designer
           #:designer-parts
           #:open-designer
           #:theme-source
           #:+readability+
           #:*heading*
           #:*row*
           #:*small-font*
           #:*code-font*
           #:*verdict-color*))

(in-package #:almighty-bolt-theme-designer)

;;; A theme designer: the settings of a theme, and some of every kind of widget drawn in it, as they
;;; are changed. A theme starts as one there is (one of a design system that is loaded, or one defined), picked
;;; from the bar of themes; its three seeds (the background, the text and the accent) are picked by
;;; hue, saturation and lightness or typed as #rrggbb; its font, size, corners and spacing are typed;
;;; and any colour worked out from the seeds can be given instead. It says how readable the text is,
;;; and writes the theme down as a DEFINE-THEME form, to copy or to save in a file. It uses the public
;;; package only: a tool that shows its parts (the studio) gives its own headings and rows (see
;;; *HEADING* and *ROW*).
;;;
;;;   (almighty-bolt-theme-designer:open-designer)

;;; --- colours as hue, saturation and lightness ---

(defun rgb-to-hsl (color)
  "The hue (0 to 360), saturation and lightness (0 to 100) of the packed COLOR."
  (let* ((r (/ (ldb (byte 8 24) color) 255d0))
         (g (/ (ldb (byte 8 16) color) 255d0))
         (b (/ (ldb (byte 8 8) color) 255d0))
         (high (max r g b)) (low (min r g b))
         (l (/ (+ high low) 2))
         (d (- high low)))
    (if (zerop d)
        (values 0d0 0d0 (* 100 l))
        (let ((s (/ d (- 1 (abs (- (* 2 l) 1)))))
              (h (cond ((= high r) (mod (/ (- g b) d) 6))
                       ((= high g) (+ (/ (- b r) d) 2))
                       (t (+ (/ (- r g) d) 4)))))
          (values (* 60 h) (* 100 s) (* 100 l))))))

(defun hsl-to-rgb (h s l)
  "The packed colour of hue H (0 to 360), saturation S and lightness L (0 to 100)."
  (let* ((s (/ s 100d0)) (l (/ l 100d0))
         (c (* (- 1 (abs (- (* 2 l) 1))) s))
         (h (/ (mod h 360d0) 60))
         (x (* c (- 1 (abs (- (mod h 2) 1)))))
         (m (- l (/ c 2))))
    (multiple-value-bind (r g b)
        (cond ((< h 1) (values c x 0)) ((< h 2) (values x c 0)) ((< h 3) (values 0 c x))
              ((< h 4) (values 0 x c)) ((< h 5) (values x 0 c)) (t (values c 0 x)))
      (flet ((byte-of (v) (max 0 (min 255 (round (* 255 (+ v m)))))))
        (bolt:pack-color (byte-of r) (byte-of g) (byte-of b))))))

;;; --- the design ---

(defun base-of (theme-name)
  "The name of the theme that the one called THEME-NAME was made from, or NIL if from none."
  (getf (third (bolt:theme-form (bolt:find-theme theme-name))) :base))

(defun bases ()
  "The names of the themes to start a design on, which is then a theme of its own: those that windows are
drawn in, light first, and those that are made from no other, as a design system's are. Any other theme is
one of these with some settings given, and picked, is what is designed."
  (let ((names (bolt:theme-names)))
    (remove-if-not (lambda (name) (member name names))
                   (remove-duplicates
                    (list* (bolt:theme-name (bolt:window-theme :light))
                           (bolt:theme-name (bolt:window-theme :dark))
                           (remove-if #'base-of names))
                    :from-end t))))

(defparameter +derived-settings+
  (remove-if (lambda (setting) (member setting bolt:+theme-seeds+)) bolt:+theme-colors+)
  "The colours a theme works out from its seeds, which can be given instead.")

(defparameter +typed-settings+ '(:font-name :font-size :radius :style :spacing)
  "The settings of a design other than its seeds and the colours it gives: its type, style and size.")

(defparameter +readability+
  '(("Text on the background" :text :background 4.5)
    ("Text on a panel" :text :panel 4.5)
    ("Dim text on a panel" :dim-text :panel 3)
    ("Words on a button" :button-text :button 4.5)
    ("Words on a chosen row" :button-text :row-selected 4.5)
    ("Text in a field" :text :field-fill 4.5)
    ("A tooltip" :tooltip-text :tooltip 4.5))
  "Pairs of a theme's colours that text is read in, and the contrast each needs: 4.5 for text, 3 for
text that is less important (WCAG's level AA).")

(defstruct (seed-editor (:constructor make-seed-editor (seed id hex hue saturation lightness)))
  "What the editor of one seed holds: the hue, saturation and lightness the sliders are at (kept,
so that a grey does not lose its hue), and what its field says, which can be a colour half typed."
  (seed :accent :read-only t)
  (id :accent :read-only t)
  (hex "" :type string)
  (hue 0d0) (saturation 0d0) (lightness 0d0))

(defun set-editor-color (editor color)
  (multiple-value-bind (h s l) (rgb-to-hsl color)
    (setf (seed-editor-hue editor) h
          (seed-editor-saturation editor) s
          (seed-editor-lightness editor) l
          (seed-editor-hex editor) (bolt:color-hex color))))

(defun editor-color (editor)
  (hsl-to-rgb (seed-editor-hue editor) (seed-editor-saturation editor)
              (seed-editor-lightness editor)))

(defun editors-of (theme)
  "An editor for each seed, at THEME's colour."
  (loop :for seed :in bolt:+theme-seeds+
        :collect (let ((editor (make-seed-editor seed seed "" 0d0 0d0 0d0)))
                   (set-editor-color editor (bolt:theme-setting (bolt:find-theme theme) seed))
                   editor)))

(defun theme-keyword (name)
  "The keyword a theme called NAME (what was typed) is defined as."
  (let ((clean (string-trim "-" (substitute-if #\- (lambda (c) (not (alphanumericp c)))
                                               (string-downcase name)))))
    (intern (string-upcase (if (string= clean "") "my-theme" clean)) :keyword)))

(defun design-theme (name base editors changed font-name font-size radius style spacing overrides)
  "The theme the design describes: BASE, with the seeds in CHANGED, the font, its size, the radius,
the widget style and the SPACING (a percentage) where they are not BASE's, and the OVERRIDES (a
property list of settings given)."
  (let ((base-theme (bolt:find-theme base)))
    (apply #'bolt:make-theme
           :name (theme-keyword name) :base base
           (append (loop :for editor :in editors
                         :when (member (seed-editor-seed editor) changed)
                           :collect (seed-editor-seed editor)
                           :and :collect (editor-color editor))
                   (unless (string= font-name (bolt:theme-setting base-theme :font-name))
                     (list :font-name font-name))
                   (unless (= font-size (bolt:theme-setting base-theme :font-size))
                     (list :font-size font-size))
                   (unless (= radius (bolt:theme-setting base-theme :radius))
                     (list :radius radius))
                   (unless (eq style (bolt:theme-setting base-theme :style))
                     (list :style style))
                   (unless (= spacing (spacing-percent base-theme))
                     (list :spacing (/ spacing 100f0)))
                   overrides))))

;;; A design is changed in place (the editors are structures the sliders move), so undo keeps a copy
;;; of the whole of it as it was before each step: a list of the design's parts, editors copied.

(defun design-copy (name base editors changed font-name font-size radius style spacing overrides)
  (list name base (mapcar #'copy-seed-editor editors) (copy-list changed) font-name font-size radius
        style spacing (copy-list overrides)))

(defun design-of (theme-name)
  "The design of the theme THEME-NAME, as DESIGN-COPY makes one, with the name NIL: its base (itself, if
it is one of BASES), its seeds, its type, style and size, and the other settings it gives."
  (let* ((theme (bolt:find-theme theme-name))
         (form (bolt:theme-form theme))
         (itself (member theme-name (bases)))
         (base (if itself
                   theme-name
                   (let ((given (base-of theme-name)))
                     ;; Made from one that has no name, or that is not defined any more.
                     (if (member given (bolt:theme-names)) given (first (bases))))))
         (base-theme (bolt:find-theme base)))
    (list nil base (editors-of theme)
          (remove-if (lambda (seed) (= (bolt:theme-setting theme seed)
                                       (bolt:theme-setting base-theme seed)))
                     bolt:+theme-seeds+)
          (bolt:theme-setting theme :font-name) (bolt:theme-setting theme :font-size)
          (bolt:theme-setting theme :radius) (bolt:theme-setting theme :style)
          (spacing-percent theme)
          (unless itself
            (loop :for (key value) :on (cdddr form) :by #'cddr
                  :unless (or (member key bolt:+theme-seeds+) (member key +typed-settings+))
                    :collect key
                    :and :collect (if (and (consp value) (eq (first value) 'quote))
                                      (second value)
                                      value))))))

(defun spacing-percent (theme)
  "THEME's spacing as a percentage, a whole number."
  (round (* 100 (bolt:theme-setting theme :spacing))))

(defun theme-source (theme)
  "THEME written down as the DEFINE-THEME form that defines it again, as text that reads back in any
package: its base under its name, and a setting to a line."
  (destructuring-bind (operator name (&key base) &rest settings) (bolt:theme-form theme)
    (declare (ignore operator))
    (with-output-to-string (out)
      (let ((*print-case* :downcase))
        (format out "(almighty-bolt:define-theme ~s~%    (:base ~s)" name base)
        (loop :for (key value) :on settings :by #'cddr
              :do (format out "~%  ~s ~s" key value))
        (format out ")")))))

(defun whole-number (text low high)
  "The whole number TEXT says (a percent sign after it allowed), if it is from LOW to HIGH, or NIL."
  (let ((number (ignore-errors (parse-integer (string-trim " %" text)))))
    (and number (<= low number high) number)))

(defun shown-themes (hide)
  "The names of the themes to pick from: BASES first, then the others in order, leaving out those HIDE is
true of."
  (remove-if hide (remove-duplicates (append (bases) (bolt:theme-names)) :from-end t)))

;;; --- what a tool that shows the parts can change ---

(defvar *small-font* :label
  "The font of the small words: the seeds' names, the keys of rows, and what each row comes from.")

(defvar *code-font* :code
  "The font the theme is written down in.")

(defun plain-heading (id title &optional count)
  "A heading as the designer draws it alone: TITLE, larger, with the label ID, and COUNT after it."
  (bolt:row (:id (list id :heading-row) :gap 8 :cross-align :center)
    (bolt:label title :id id :size 17)
    (when count
      (bolt:label (princ-to-string count) :id (list id :count) :color :dim-text))))

(defvar *heading* 'plain-heading
  "What draws the heading of one of the designer's parts, called with its id, its title and the
count of what it heads (or words to say there, or NIL). A tool that shows the parts (the studio)
gives one of its own.")

(defun plain-row (id key draw)
  "A row of settings as the designer draws it alone: KEY in a column of its own, then what DRAW (a
function) draws. Returns what DRAW returns."
  (let ((result nil))
    (bolt:row (:id id :gap 10 :cross-align :center :fill t)
      (bolt:padding (:id :key-room :width 110)
        (bolt:label key :id :key :font *small-font* :color :dim-text))
      (setf result (funcall draw)))
    result))

(defvar *row* 'plain-row
  "What draws a row of settings, called with its id, its key (words) and a function that draws the
rest of it, whose value it returns; the key's label is :KEY, which a field in the row is labelled
by. A tool that shows the parts gives one of its own.")

(defun plain-verdict-color (verdict)
  (bolt:parse-color (ecase verdict (:ok "#2fbf71") (:warn "#e8b23a"))))

(defvar *verdict-color* 'plain-verdict-color
  "The colour of the dot by a pair of colours that is easy to read (:OK) or not (:WARN).")

;;; --- pieces of the screen ---

(defun swatch (color id)
  "A small square of COLOR."
  (bolt:canvas 28 22 (lambda (list context width height)
                       (declare (ignore context))
                       (bolt:push-rounded-rect list 0 0 width height 4
                                               (bolt:pack-color 128 128 128))
                       (bolt:push-rounded-rect list 1 1 (- width 2) (- height 2) 3 color))
               :id id))

(defun id (&rest parts)
  "A keyword made of PARTS, for the id of one of several alike things."
  (intern (string-upcase (format nil "~{~a~^-~}" parts)) :keyword))

(defun seed-section (editor)
  "The editor of a seed: its colour, its name and the colour typed, and a slider for each of its hue,
saturation and lightness. Returns true if its colour changed."
  (let ((seed (seed-editor-seed editor))
        (changed nil))
    (bolt:column (:gap 6 :id seed :fill t :cross-align :stretch)
      (bolt:row (:id (id seed "head") :gap 12 :cross-align :center :fill t)
        (swatch (editor-color editor) (id seed "swatch"))
        (bolt:label (string-upcase (string seed)) :id (id seed "name") :font *small-font*)
        (bolt:spacer)
        (multiple-value-bind (text edited)
            (bolt:text-field (seed-editor-hex editor) :id (id seed "hex") :width 100
                                                      :labelled-by (id seed "name")
                                                      :invalid (not (ignore-errors (bolt:parse-color
                                                                                    (seed-editor-hex editor)))))
          (when edited
            (setf (seed-editor-hex editor) text)
            (let ((color (ignore-errors (bolt:parse-color text))))
              (when color
                (multiple-value-bind (h s l) (rgb-to-hsl color)
                  (setf (seed-editor-hue editor) h (seed-editor-saturation editor) s
                        (seed-editor-lightness editor) l))
                (setf changed t))))))
      (flet ((slider (letter title value maximum part)
               ;; The new value if the person moved it, or NIL.
               (let ((result nil))
                 (bolt:row (:id (id seed part "row") :gap 10 :cross-align :center :fill t)
                   (bolt:padding (:id (id seed part "room") :width 14)
                     (bolt:label letter :id (id seed part "name") :font *small-font* :color :dim-text))
                   (multiple-value-bind (new moved)
                       (bolt:slider value 0 maximum :id (id seed part) :width 120 :flex 1 :style :line
                                                    :tooltip (format nil "~a ~d" title (round value)))
                     (when moved
                       (setf changed t
                             result new))))
                 result)))
        (let ((hue (slider "H" "Hue" (seed-editor-hue editor) 360 "hue"))
              (saturation (slider "S" "Saturation" (seed-editor-saturation editor) 100 "saturation"))
              (lightness (slider "L" "Lightness" (seed-editor-lightness editor) 100 "lightness")))
          (when hue (setf (seed-editor-hue editor) (float hue 1d0)))
          (when saturation (setf (seed-editor-saturation editor) (float saturation 1d0)))
          (when lightness (setf (seed-editor-lightness editor) (float lightness 1d0)))
          (when (or hue saturation lightness)
            (setf (seed-editor-hex editor) (bolt:color-hex (editor-color editor)))))))
    changed))

(defun preview (theme base state)
  "Some of every kind of widget, in THEME, made on BASE: a form to sign in with first, as the apps a
theme is for have, then the rest. STATE is a vector of what they hold."
  (bolt:with-theme (theme)
    (bolt:column (:id :preview :gap 14 :fill t :cross-align :stretch)
      (bolt:label (format nil "~s" base) :id :preview-base :font :label :color :dim-text)
      (bolt:label "Sign in" :id :preview-title :font :heading :size 30)
      (bolt:label "Name" :id :sample-field-label :font :label :color :dim-text)
      (setf (aref state 1) (bolt:text-field (aref state 1) :id :sample-field :width 200
                                                           :labelled-by :sample-field-label))
      (bolt:label "Password" :id :sample-invalid-label :font :label :color :dim-text)
      (bolt:text-field "too short" :id :sample-invalid :invalid t :width 200
                                   :labelled-by :sample-invalid-label)
      (setf (aref state 2) (bolt:checkbox "Remember me" (aref state 2) :id :sample-check))
      (bolt:row (:id :sample-buttons :gap 10 :cross-align :center)
        (when (bolt:button "Sign in" :id :sample-button)
          (incf (aref state 0)))
        (bolt:button "Not enabled" :id :sample-disabled :enabled nil)
        (bolt:label (format nil "Pressed ~d times." (aref state 0)) :id :sample-presses
                                                                    :color :dim-text))
      (setf (aref state 7) (bolt:list-box '("ann" "bo" "cy") (aref state 7) :id :sample-list :rows 3
                                                                             :width 200))
      (bolt:panel (:id :sample-rule :color :field-border :radius 0 :height 1))
      (bolt:text-field "Not enabled" :id :sample-field-disabled :enabled nil :width 200)
      (bolt:row (:id :sample-switches :gap 16 :cross-align :center)
        (setf (aref state 3) (bolt:switch "A switch" (aref state 3) :id :sample-switch))
        (setf (aref state 6) (bolt:dropdown '("Apple" "Banana" "Cherry") (aref state 6)
                                            :id :sample-dropdown)))
      (setf (aref state 4) (bolt:choice '("Small" "Medium" "Large") (aref state 4)
                                        :id :sample-choice))
      (setf (aref state 5) (bolt:slider (aref state 5) 0 100 :id :sample-slider))
      (bolt:progress (/ (aref state 5) 100) :id :sample-progress)
      (setf (aref state 8) (bolt:text-area (aref state 8) :id :sample-area :width 300 :rows 3)))))

(defun designer-parts ()
  "The theme designer's parts, all of one design and its history, as a property list of functions
that each draw one:
- :SEEDS, the editors of the seeds; :TYPE, the font, its size, the corners, the spacing and the
  height of a row; :WORKED-OUT, each colour worked out from the seeds, to give one instead;
  :READABILITY, how easy the text is to read on what it is on; :DEFINITION, the name and the theme
  written down, to save; and :SETTINGS, all of them, one under another, in a scroll;
- :PREVIEW, the widgets drawn in the theme;
- :THEMES, the themes there are, to start from one, and Undo and Redo (called with :HIDE, a function
  true of the names of themes to leave out);
- :KEYS, the shortcuts (Command-Z and Command-Shift-Z), described after the part that has the
  keyboard, so that a text field undoes its own typing first;
- :THEME, which draws nothing and returns the theme being made.
MAKE-DESIGNER puts them in a window; the studio puts them in panes."
  (let* ((start (first (bases)))
         (theme (bolt:find-theme start)))
    (bolt:session-let ((name "my-theme")
                       (base start)
                       (editors (editors-of start))
                       (changed '())
                       (font-name (bolt:theme-setting theme :font-name))
                       (font-size (bolt:theme-setting theme :font-size))
                       (radius (bolt:theme-setting theme :radius))
                       (style (bolt:theme-setting theme :style))
                       (spacing (spacing-percent theme))
                       (overrides '())
                       ;; What is typed in a row's field, by its setting, while it is not a value.
                       (drafts (make-hash-table))
                       (saving nil)
                       (saved "Not saved yet.")
                       (samples (vector 0 "Ann" t nil 1 40d0 0 1
                                        (format nil "Several lines~%of text.")))
                       ;; The designs before this one, the last first, and those undone, the next
                       ;; first; the design as it was after the last step; and what that step
                       ;; changed (a seed, a slider, a field), since more changes to it are the same
                       ;; step.
                       (undo '())
                       (redo '())
                       (now nil)
                       (last-edit nil))
      ;; The theme, worked out from the design when it changes (and so not state: it is made again
      ;; with the code).
      (let ((theme nil))
        (labels ((ensure ()
                   (unless theme
                     (setf theme (design-theme name base editors changed font-name font-size
                                               radius style spacing overrides)))
                   (unless now
                     (setf now (design-copy name base editors changed font-name font-size radius
                                            style spacing overrides))))
                 (changed-by (what)
                   ;; A step that Undo takes back, unless it goes on changing what the last one did;
                   ;; the theme is worked out again for what is drawn after it.
                   (unless (equal what last-edit)
                     (push now undo))
                   (setf redo '()
                         last-edit what
                         now (design-copy name base editors changed font-name font-size radius style
                                          spacing overrides)
                         theme nil)
                   (ensure)
                   (bolt:ask-for-frame))
                 (go-to (design)
                   ;; Show DESIGN, a copy from the history, keeping it as it is.
                   (destructuring-bind (n b e c fn fs r st sp o) design
                     (setf name n base b editors (mapcar #'copy-seed-editor e) changed (copy-list c)
                           font-name fn font-size fs radius r style st spacing sp
                           overrides (copy-list o)
                           now design last-edit nil theme nil))
                   (clrhash drafts)
                   (ensure)
                   (bolt:ask-for-frame))
                 (step-back ()
                   (when undo
                     (push now redo)
                     (go-to (pop undo))))
                 (step-forward ()
                   (when redo
                     (push now undo)
                     (go-to (pop redo))))
                 (start-from (theme-name)
                   ;; The design of THEME-NAME; one of the bases keeps the name the design has.
                   (destructuring-bind (n b e c fn fs r st sp o) (design-of theme-name)
                     (setf name (or n (if (member theme-name (bases))
                                          name
                                          (string-downcase (symbol-name theme-name))))
                           base b editors e changed c font-name fn font-size fs radius r style st
                           spacing sp overrides o))
                   (clrhash drafts)
                   (changed-by (list :start-from theme-name)))
                 (source-word (key given clear &optional (otherwise "DEFAULT"))
                   ;; Where a row's value comes from: given, which pressed is taken back (CLEAR),
                   ;; or OTHERWISE.
                   (if given
                       (when (bolt:pressable (:id (id key "given") :radius 2 :all 2 :color :background
                                              :name (format nil "~(~a~) given: use the ~:[base's~;worked-out~]"
                                                            key (string= otherwise "WORKED OUT"))
                                              :tooltip "Given: press to take it back")
                               (bolt:label "GIVEN" :id :given-words :font *small-font* :color :dim-text))
                         (funcall clear)
                         (remhash key drafts)
                         (changed-by (list :take-back key)))
                       (bolt:label otherwise :id (id key "source") :font *small-font* :color :dim-text)))
                 (typed-row (key words shown given parse apply clear &optional (otherwise "DEFAULT"))
                   ;; A row of a setting typed in: what it is (SHOWN, unless something is half typed),
                   ;; set by APPLY when PARSE makes a value of what is typed; and where it comes from.
                   (funcall *row* (list :row key) words
                            (lambda ()
                              (let ((draft (gethash key drafts)))
                                (multiple-value-bind (text edited)
                                    (bolt:text-field (or draft shown) :id key :width 60 :flex 1 :plain t
                                                                      :labelled-by :key
                                                                      :invalid (and draft (null (funcall parse draft))))
                                  (when edited
                                    (setf (gethash key drafts) text)
                                    (let ((value (funcall parse text)))
                                      (when value
                                        (funcall apply value)
                                        (changed-by key))))))
                              (source-word key given clear otherwise))))
                 (base-setting (key)
                   (bolt:theme-setting (bolt:find-theme base) key))
                 (seeds-part ()
                   (ensure)
                   (bolt:column (:id :seeds-part :gap 22 :fill t :cross-align :stretch)
                     (funcall *heading* :seeds-heading "Seeds" (length editors))
                     (dolist (editor editors)
                       (when (seed-section editor)
                         (pushnew (seed-editor-seed editor) changed)
                         (changed-by (seed-editor-seed editor))))))
                 (type-part ()
                   (ensure)
                   (bolt:column (:id :type-part :gap 0 :fill t :cross-align :stretch)
                     (funcall *heading* :type-heading "Type and size" 11)
                     (typed-row :font-name "FONT-NAME" font-name (string/= font-name (base-setting :font-name))
                                (lambda (text) (and (plusp (length (string-trim " " text))) text))
                                (lambda (text) (setf font-name text))
                                (lambda () (setf font-name (base-setting :font-name))))
                     (typed-row :font-size "FONT-SIZE" (princ-to-string font-size)
                                (/= font-size (base-setting :font-size))
                                (lambda (text) (whole-number text 6 72))
                                (lambda (size) (setf font-size size))
                                (lambda () (setf font-size (base-setting :font-size))))
                     (typed-row :radius "RADIUS" (princ-to-string radius) (/= radius (base-setting :radius))
                                (lambda (text) (whole-number text 0 40))
                                (lambda (size) (setf radius size))
                                (lambda () (setf radius (base-setting :radius))))
                     (funcall *row* '(:row :style) "STYLE"
                              (lambda ()
                                (multiple-value-bind (picked changed)
                                    (bolt:dropdown bolt:+widget-styles+ style :id :style :style :field
                                                   :key #'identity
                                                   :label (lambda (s) (string-upcase (format nil "~s" s)))
                                                   :labelled-by :key :flex 1)
                                  (when changed
                                    (setf style picked)
                                    (changed-by :style)))
                                (source-word :style (not (eq style (base-setting :style)))
                                             (lambda () (setf style (base-setting :style))))))
                     (typed-row :border-width "BORDER-WIDTH"
                                (princ-to-string (bolt:theme-setting theme :border-width))
                                (getf overrides :border-width)
                                (lambda (text) (whole-number text 0 8))
                                (lambda (width) (setf (getf overrides :border-width) width))
                                (lambda () (remf overrides :border-width)))
                     (dolist (spec `((:shadow-style "SHADOW-STYLE" ,bolt:+shadow-styles+)
                                     (:focus-style "FOCUS-STYLE" ,bolt:+focus-styles+)
                                     (:caret-style "CARET-STYLE" ,bolt:+caret-styles+)
                                     (:surface-pattern "SURFACE-PATTERN" ,bolt:+surface-patterns+)))
                       (destructuring-bind (key label allowed) spec
                         (funcall *row* (list :row key) label
                                  (lambda ()
                                    (let ((current (bolt:theme-setting theme key)))
                                      (multiple-value-bind (picked changed)
                                          (bolt:dropdown allowed current :id key :style :field
                                                         :key #'identity
                                                         :label (lambda (s) (string-upcase (format nil "~s" s)))
                                                         :labelled-by :key :flex 1)
                                        (when changed
                                          (setf (getf overrides key) picked)
                                          (changed-by key)))
                                      (source-word key (not (null (getf overrides key)))
                                                   (lambda () (remf overrides key))))))))
                     ;; How much room there is in and round the controls.
                     (typed-row :spacing "SPACING" (format nil "~d%" spacing)
                                (/= spacing (spacing-percent (bolt:find-theme base)))
                                (lambda (text) (whole-number text 25 400))
                                (lambda (percent) (setf spacing percent))
                                (lambda () (setf spacing (spacing-percent (bolt:find-theme base)))))
                     (typed-row :row-height "ROW-HEIGHT" (princ-to-string (round (bolt:theme-setting theme :row-height)))
                                (getf overrides :row-height)
                                (lambda (text) (whole-number text 8 96))
                                (lambda (size) (setf (getf overrides :row-height) size))
                                (lambda () (remf overrides :row-height))
                                "WORKED OUT")))
                 (worked-out-part ()
                   (ensure)
                   (bolt:column (:id :worked-out-part :gap 0 :fill t :cross-align :stretch)
                     (funcall *heading* :worked-out-heading "Worked out" (length +derived-settings+))
                     (dolist (setting +derived-settings+)
                       (let* ((color (bolt:theme-setting theme setting))
                              (given (getf overrides setting))
                              ;; A colour worked out as one of the seeds is said to be it.
                              (seed (and (not given)
                                         (find color bolt:+theme-seeds+
                                               :key (lambda (seed) (bolt:theme-setting theme seed))))))
                         (typed-row (id setting "hex") (string-upcase (string setting))
                                    (if seed (format nil "= ~(~a~)" seed) (bolt:color-hex color))
                                    given
                                    (lambda (text) (ignore-errors (bolt:parse-color text)))
                                    (lambda (color) (setf (getf overrides setting) color))
                                    (lambda () (remf overrides setting))
                                    "WORKED OUT")))))
                 (readability-part ()
                   (ensure)
                   (bolt:column (:id :readability-part :gap 10 :fill t :cross-align :stretch)
                     (funcall *heading* :readability-heading "Readability" (length +readability+))
                     (loop :for (title foreground background need) :in +readability+
                           :for i :from 0
                           :do (let* ((ratio (bolt:contrast-ratio (bolt:theme-setting theme foreground)
                                                                  (bolt:theme-setting theme background)))
                                      (easy (>= ratio need)))
                                 (bolt:row (:id (id "contrast-row" i) :gap 10 :cross-align :center)
                                   (bolt:panel (:id :verdict :radius 4 :width 8 :height 8
                                                :color (funcall *verdict-color* (if easy :ok :warn))))
                                   (bolt:label (format nil "~a  ~,1f~:[  ■  ~,1f wanted~;~]"
                                                       title ratio easy need)
                                               :id (id "contrast" i)))))))
                 (definition-part ()
                   (ensure)
                   (bolt:column (:id :definition-part :gap 12 :fill t :cross-align :stretch)
                     (funcall *heading* :definition-heading "Definition" "LISP")
                     (funcall *row* :name-row "NAME"
                              (lambda ()
                                (multiple-value-bind (text edited)
                                    (bolt:text-field name :id :name :width 120 :flex 1 :plain t
                                                          :labelled-by :key)
                                  (when edited
                                    (setf name text)
                                    (changed-by :name)))))
                     ;; Its lines and a row to spare, for the first, which can be long.
                     (let ((source (theme-source theme)))
                       ;; In a row, to be as wide as there is room for.
                       (bolt:row (:id :source-row :fill t)
                         (bolt:text-area source :id :source :width 200 :flex 1 :font *code-font*
                                                :plain t :rows (+ 2 (count #\Newline source)))))
                     (bolt:row (:id :save-row :gap 12 :cross-align :center)
                       (when (bolt:button "Save theme" :id :save)
                         (setf saving t))
                       (bolt:label saved :id :saved :color :dim-text))
                     (let ((path (bolt:save-file-dialog :id :save-panel :show saving :types '("lisp")
                                                        :name (format nil "~(~a~).lisp"
                                                                      (bolt:theme-name theme)))))
                       (setf saving nil)
                       (when path
                         (with-open-file (out path :direction :output :if-exists :supersede)
                           (format out ";;; A theme made with the theme designer of almighty-bolt.~%~a~%"
                                   (theme-source theme)))
                         (setf saved (format nil "Saved to ~a." path)))))))
          (list
           :seeds #'seeds-part
           :type #'type-part
           :worked-out #'worked-out-part
           :readability #'readability-part
           :definition #'definition-part
           :settings (lambda ()
                       (bolt:scroll (:id :settings :flex 1)
                         (bolt:padding (:id :settings-room :all 18)
                           (bolt:column (:id :settings-column :gap 28 :fill t :cross-align :stretch)
                             (seeds-part)
                             (type-part)
                             (worked-out-part)
                             (readability-part)
                             (definition-part)))))
           :preview (lambda ()
                      (ensure)
                      (funcall *heading* :preview-heading "Preview" "EVERY WIDGET")
                      ;; On the panel's grey, the widgets on the theme's background, framed.
                      (bolt:panel (:id :preview-pane-back :color :panel :radius 0 :flex 1)
                        (bolt:scroll (:id :preview-page :flex 1)
                          (bolt:padding (:id :preview-room :all 24)
                            (bolt:column (:id :preview-column :gap 16)
                              (bolt:panel (:id :preview-back :color (bolt:theme-setting theme :background)
                                           :border-color (bolt:theme-setting theme :field-border)
                                           :radius 0 :all 28 :width 470)
                                (preview theme base samples))
                              (bolt:paragraph "A change to the theme redraws the widgets here at once. They work: press, type and drag."
                                              :id :preview-intro :color :dim-text))))))
           :themes (lambda (&key (hide (constantly nil)))
                     (ensure)
                     (let* ((names (shown-themes hide))
                            (chosen (or (position (bolt:theme-name theme) names)
                                        (position base names)
                                        0)))
                       (bolt:row (:id :themes-row :gap 16 :cross-align :center :fill t)
                         (bolt:label "THEMES" :id :themes-heading :font *small-font* :weight :bold)
                         (multiple-value-bind (index moved)
                             (bolt:tabs (mapcar (lambda (name) (format nil "~s" name)) names) chosen
                                        :id :themes :font *small-font* :rule nil
                                        :labelled-by :themes-heading)
                           (when moved
                             (start-from (nth index names))))
                         (bolt:spacer)
                         (when (bolt:pressable (:id :undo :enabled (and undo t) :radius 2 :all 4
                                                :color :background :name "Undo" :tooltip "Undo (⌘Z)")
                                 (bolt:label (format nil "UNDO ~d" (length undo)) :id :undo-words
                                                                                   :font *small-font*
                                                                                   :color :dim-text))
                           (step-back))
                         (when (bolt:pressable (:id :redo :enabled (and redo t) :radius 2 :all 4
                                                :color :background :name "Redo" :tooltip "Redo (⇧⌘Z)")
                                 (bolt:label (format nil "REDO ~d" (length redo)) :id :redo-words
                                                                                   :font *small-font*
                                                                                   :color :dim-text))
                           (step-forward)))))
           :keys (lambda ()
                   (when (bolt:shortcut #\z :shortcut)
                     (step-back))
                   (when (bolt:shortcut #\z :shortcut :shift)
                     (step-forward)))
           :theme (lambda () (ensure) theme)))))))

(defun make-designer ()
  "The theme designer in a window of its own: the themes along the top, the settings on the left
and the preview on the right."
  (let ((parts (designer-parts)))
    (lambda ()
      (bolt:column (:id :designer :fill t :cross-align :stretch)
        (bolt:padding (:id :themes-room :left 18 :right 18 :top 8 :bottom 8)
          (funcall (getf parts :themes)))
        (bolt:row (:id :designer-body :flex 1 :fill t :cross-align :stretch)
          (bolt:panel (:id :settings-back :color :background :radius 0 :width 460)
            (funcall (getf parts :settings)))
          (bolt:column (:id :preview-side :flex 1 :fill t :cross-align :stretch)
            (funcall (getf parts :preview))))
        ;; After everything, so that a text field with the keyboard undoes its own typing first.
        (funcall (getf parts :keys))))))

(defun open-designer ()
  "Open the theme designer in a window, from the REPL."
  (bolt:open-app 'make-designer :title "Theme designer" :width 1180 :height 860))
