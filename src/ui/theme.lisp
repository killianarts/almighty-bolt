(defpackage #:almighty-bolt/ui/theme
  (:use #:cl)
  (:local-nicknames (#:core #:almighty-bolt/internals)
                    (#:hash #:almighty-bolt/ui/hash))
  (:export #:theme
           #:theme-p
           #:make-theme
           #:define-theme
           #:find-theme
           #:theme-name
           #:theme-id
           #:theme-names
           #:+theme-settings+
           #:+theme-seeds+
           #:+theme-colors+
           #:+theme-sizes+
           #:+widget-styles+
           #:+shadow-styles+
           #:+focus-styles+
           #:+caret-styles+
           #:+surface-patterns+
           #:register-widget-style
           #:unregister-widget-style
           #:theme-setting
           #:theme-style
           #:theme-border-width
           #:theme-shadow-style
           #:theme-focus-style
           #:theme-caret-style
           #:theme-surface-pattern
           #:theme-color
           #:theme-extra
           #:theme-form
           #:current-theme
           #:change-theme-setting
           #:theme-background
           #:theme-panel
           #:theme-text
           #:theme-dim-text
           #:theme-button-text
           #:theme-accent
           #:theme-ring
           #:theme-field-border
           #:theme-field-fill
           #:theme-field-invalid
           #:theme-field-disabled
           #:theme-selection
           #:theme-caret
           #:theme-track
           #:theme-thumb
           #:theme-row-selected
           #:theme-row-hover
           #:theme-scrim
           #:theme-tooltip
           #:theme-tooltip-text
           #:theme-button
           #:theme-button-hover
           #:theme-button-pressed
           #:theme-button-disabled
           #:theme-font-name
           #:theme-font-size
           #:+font-roles+
           #:typeface
           #:face
           #:face-p
           #:face-family
           #:face-weight
           #:face-size
           #:face-tracking
           #:face-line-height
           #:face-id
           #:face-variant
           #:theme-face
           #:resolve-face
           #:theme-radius
           #:theme-spacing
           #:spaced
           #:theme-button-padding-x
           #:theme-button-padding-y
           #:theme-field-padding-x
           #:theme-field-padding-y
           #:theme-row-height
           #:theme-menu-padding
           #:theme-popover-padding
           #:theme-popover-gap
           #:theme-dialog-padding
           #:theme-dialog-gap
           #:theme-option-gap
           #:theme-option-row-gap
           #:theme-control-height
           #:theme-slider-height
           #:theme-progress-height
           #:button-color
           #:parse-color
           #:unpack-color
           #:color-hex
           #:mix-colors
           #:with-alpha
           #:contrast-ratio
           #:*theme-defined-hook*
           #:*theme*))

(in-package #:almighty-bolt/ui/theme)

;;; How the widgets look. A theme is a value: its colours, the font and its size, how round the
;;; corners of a control are, and how much room there is in and round the controls. A theme is made
;;; from a few seeds (the background, the text and the accent), from which the other colours are
;;; worked out, and one more (the spacing) from which the sizes are; any of those can be given as well.
;;; Themes have names, and a part of a screen is drawn in the theme it was described in. A theme
;;; has an id, a hash of everything in it, worked out when it is made, so that what was drawn in
;;; one theme is not kept for another.

;;; --- colours ---

(defun parse-color (designator)
  "The packed colour of DESIGNATOR: a packed colour (an integer, as PACK-COLOR makes), or a string
\"#rrggbb\" or \"#rrggbbaa\"."
  (etypecase designator
    ((unsigned-byte 32) designator)
    (string
     (let ((digits (string-left-trim "#" designator)))
       (unless (and (member (length digits) '(6 8))
                    (every (lambda (c) (digit-char-p c 16)) digits))
         (error "~s is not a colour: write it as #rrggbb or #rrggbbaa." designator))
       (let ((value (parse-integer digits :radix 16)))
         (if (= (length digits) 6) (logior (ash value 8) 255) value))))))

(defun color-hex (color)
  "COLOR as \"#rrggbb\", or \"#rrggbbaa\" if it is not opaque."
  (if (= (ldb (byte 8 0) color) 255)
      (format nil "#~(~6,'0x~)" (ash color -8))
      (format nil "#~(~8,'0x~)" color)))

(defun channels (color)
  (values (ldb (byte 8 24) color) (ldb (byte 8 16) color) (ldb (byte 8 8) color)
          (ldb (byte 8 0) color)))

(defun unpack-color (color)
  "The red, green, blue and alpha channels (0 to 255) of the packed colour COLOR, as four values."
  (channels color))

(defun mix-colors (a b fraction)
  "The colour FRACTION of the way from A to B (0 is A, 1 is B), alpha too."
  (multiple-value-bind (r1 g1 b1 a1) (channels a)
    (multiple-value-bind (r2 g2 b2 a2) (channels b)
      (flet ((between (x y) (round (+ x (* fraction (- y x))))))
        (core:pack-color (between r1 r2) (between g1 g2) (between b1 b2) (between a1 a2))))))

(defun with-alpha (color alpha)
  "COLOR with its alpha channel replaced by ALPHA (clamped to 0..255)."
  (dpb (max 0 (min 255 (round alpha))) (byte 8 0) color))

(defun luminance (color)
  "The relative luminance of COLOR, as WCAG defines it: 0 for black, 1 for white."
  (flet ((linear (channel)
           (let ((c (/ channel 255d0)))
             (if (<= c 0.04045d0) (/ c 12.92d0) (expt (/ (+ c 0.055d0) 1.055d0) 2.4d0)))))
    (multiple-value-bind (r g b) (channels color)
      (+ (* 0.2126d0 (linear r)) (* 0.7152d0 (linear g)) (* 0.0722d0 (linear b))))))

(defun contrast-ratio (a b)
  "The WCAG contrast ratio of the colours A and B, from 1 (the same) to 21 (black and white). Text
is easy to read at 4.5 and above, and large text at 3."
  (let ((la (luminance a)) (lb (luminance b)))
    (/ (+ (max la lb) 0.05d0) (+ (min la lb) 0.05d0))))

(defparameter +white+ (core:pack-color 255 255 255))
(defparameter +black+ (core:pack-color 0 0 0))
(defparameter +red+ (core:pack-color 210 60 70))

;;; --- the theme ---

(defmacro define-theme-schema (&body entries)
  "Define +THEME-SEEDS+, +THEME-SETTINGS+, +THEME-COLORS+, +THEME-SIZES+, +THEME-DEFAULTS+,
+DERIVED-FROM+, the THEME struct, THEME-SETTING, and DERIVE from one declarative specification."
  (let ((seeds '())
        (colors '())
        (sizes '())
        (defaults '())
        (derived-from '())
        (all-keys '())
        (struct-slots '())
        (setting-cases '())
        (derive-pairs '()))
    (dolist (entry entries)
      (destructuring-bind (kind key &rest rest) entry
        (let* ((slot (intern (symbol-name key) '#:almighty-bolt/ui/theme))
               (accessor (intern (format nil "THEME-~a" (symbol-name key))
                                 '#:almighty-bolt/ui/theme)))
          (push key all-keys)
          (push `(,key (,accessor theme)) setting-cases)
          (ecase kind
            (:seed
             (push key seeds)
             (push key colors)
             (push `(,slot 0 :type (unsigned-byte 32) :read-only t) struct-slots))
            (:derived-color
             (destructuring-bind (deps formula) rest
               (push key colors)
               (push (cons key deps) derived-from)
               (push key derive-pairs)
               (push formula derive-pairs)
               (push `(,slot 0 :type (unsigned-byte 32) :read-only t) struct-slots)))
            (:string
             (destructuring-bind (default type) rest
               (push key defaults)
               (push default defaults)
               (push `(,slot ,default :type ,type :read-only t) struct-slots)))
            (:integer
             (destructuring-bind (default type) rest
               (push key defaults)
               (push default defaults)
               (push `(,slot ,default :type ,type :read-only t) struct-slots)))
            (:keyword
             (destructuring-bind (default type) rest
               (push key defaults)
               (push default defaults)
               (push `(,slot ,default :type ,type :read-only t) struct-slots)))
            (:role-font
             (push `(,slot nil :read-only t) struct-slots))
            (:spacing
             (destructuring-bind (default) rest
               (push key defaults)
               (push default defaults)
               (push `(,slot ,(float default 1f0) :type single-float :read-only t) struct-slots)))
            (:size
             (destructuring-bind (points) rest
               (push (list key points) sizes)
               (push `(,slot 0f0 :type single-float :read-only t) struct-slots)))))))
    (setf seeds (nreverse seeds)
          colors (nreverse colors)
          sizes (nreverse sizes)
          defaults (nreverse defaults)
          derived-from (nreverse derived-from)
          all-keys (nreverse all-keys)
          struct-slots (nreverse struct-slots)
          setting-cases (nreverse setting-cases)
          derive-pairs (nreverse derive-pairs))
    `(progn
       (defparameter +theme-seeds+ ',seeds
         "The colours a theme is worked out from.")
       (defparameter +theme-settings+ ',all-keys
         "Everything a theme sets, in order: the seeds, the colours worked out from them, the font and its
size, the fonts of each role (see +FONT-ROLES+), the corner radius, then the spacing and the sizes
worked out from it.")
       (defparameter +theme-colors+ ',colors
         "The settings that are colours: the seeds and the colours worked out from them.")
       (defparameter +theme-sizes+ ',sizes
         "The sizes a theme works out from its spacing, in points, and what each is at a spacing of 1:
- the padding of a button, a menu button and a dropdown, at the sides and at the top and bottom;
- the padding of a text field, a combo box and a text area, at the sides and at the top and bottom;
- the height of a row of a list box or a menu, and the padding round the rows of a menu;
- the padding inside a popover and a dialog, and the gap between what is in them;
- the gap between the options of a choice, side by side and one under another;
- the height of a checkbox, a switch and an option of a choice, of a slider, and of a progress bar.")
       (defparameter +theme-defaults+ ',defaults
         "What a theme with no base is if it does not give these.")
       (defparameter +derived-from+ ',derived-from
         "Each colour worked out from the seeds, and the seeds it is worked out from: a theme that gives a
seed works out again the colours that come from it, and keeps its base's others.")
       (defstruct (theme (:constructor %make-theme) (:copier nil))
         (name nil :type symbol :read-only t)
         ,@struct-slots
         ;; Extra custom colour tokens (a plist of keyword to packed colour), inherited from the base.
         (extra '() :type list :read-only t)
         ;; What was given rather than worked out, for writing the theme down again (THEME-FORM).
         (given '() :type list :read-only t)
         ;; A hash of everything above, for the hashes of the boxes drawn in it.
         (id 0 :type (unsigned-byte 62) :read-only t)
         ;; The fonts worked out in it, by what they were asked as (see RESOLVE-FACE), so that a frame
         ;; that asks again makes nothing.
         (faces (make-hash-table :test 'equal #+sbcl :synchronized #+sbcl t) :read-only t)
         ;; The face of each role, in the order of +FONT-ROLES+, once worked out.
         (role-faces (make-array 5 :initial-element nil) :read-only t))
       (defun theme-setting (theme setting)
         "The value of SETTING (one of +THEME-SETTINGS+) in THEME."
         (ecase setting ,@setting-cases))
       (defun derive (background text accent)
         "The colours worked out from the seeds BACKGROUND, TEXT and ACCENT, as a property list. (Whether
the theme is dark, which some depend on, is from the background and the text.)"
         (let ((dark (< (luminance background) (luminance text))))
           (list ,@derive-pairs))))))

(define-theme-schema
  ;; The seeds.
  (:seed :background)
  (:seed :text)
  (:seed :accent)
  ;; Colours worked out from the seeds unless given.
  (:derived-color :panel (:background :text)
                  (if dark (mix-colors background text 0.07) (mix-colors background +white+ 0.75)))
  (:derived-color :dim-text (:background :text)
                  (mix-colors text background 0.45))
  (:derived-color :button-text (:accent)
                  (if (>= (contrast-ratio +white+ accent) (contrast-ratio +black+ accent))
                      +white+ +black+))
  ;; The ring round what has the keyboard.
  (:derived-color :ring (:background :text :accent)
                  (if dark (mix-colors accent +white+ 0.5) (mix-colors accent background 0.3)))
  (:derived-color :field-border (:background :text)
                  (mix-colors background text 0.3))
  (:derived-color :field-fill (:background :text)
                  (if dark (mix-colors background +black+ 0.33) (mix-colors background +white+ 0.8)))
  (:derived-color :field-invalid (:background)
                  (mix-colors background +red+ 0.35))
  (:derived-color :field-disabled (:background :text)
                  (mix-colors background text 0.03))
  (:derived-color :selection (:accent)
                  (with-alpha accent 160))
  (:derived-color :caret (:text)
                  text)
  (:derived-color :track (:background :text)
                  (if dark (mix-colors background +black+ 0.33) (mix-colors background text 0.15)))
  (:derived-color :thumb (:accent)
                  (mix-colors accent +white+ 0.25))
  (:derived-color :row-selected (:accent)
                  accent)
  (:derived-color :row-hover (:background :text)
                  (mix-colors background text 0.12))
  (:derived-color :scrim (:background :text)
                  (with-alpha +black+ (if dark 130 90)))
  (:derived-color :tooltip (:text)
                  text)
  (:derived-color :tooltip-text (:background)
                  background)
  (:derived-color :button (:accent)
                  accent)
  (:derived-color :button-hover (:accent)
                  (mix-colors accent +white+ 0.12))
  (:derived-color :button-pressed (:accent)
                  (mix-colors accent +black+ 0.18))
  (:derived-color :button-disabled (:background :text)
                  (mix-colors background text (if dark 0.15 0.08)))
  ;; Typography & corners.
  (:string :font-name "Helvetica" simple-string)
  (:integer :font-size 15 (integer 1 200))
  (:role-font :body-font)
  (:role-font :label-font)
  (:role-font :heading-font)
  (:role-font :code-font)
  (:role-font :button-font)
  (:integer :radius 6 (integer 0 100))
  (:keyword :style :default keyword)
  (:integer :border-width 1 (integer 0 8))
  (:keyword :shadow-style :none keyword)
  (:keyword :focus-style :ring keyword)
  (:keyword :caret-style :bar keyword)
  (:keyword :surface-pattern :solid keyword)
  ;; The seed of the sizes, and the sizes worked out from it (+THEME-SIZES+), in points.
  (:spacing :spacing 1)
  (:size :button-padding-x 14)
  (:size :button-padding-y 7)
  (:size :field-padding-x 8)
  (:size :field-padding-y 6)
  (:size :row-height 24)
  (:size :menu-padding 4)
  (:size :popover-padding 12)
  (:size :popover-gap 8)
  (:size :dialog-padding 20)
  (:size :dialog-gap 12)
  (:size :option-gap 20)
  (:size :option-row-gap 6)
  (:size :control-height 22)
  (:size :slider-height 24)
  (:size :progress-height 14))

(defparameter +widget-styles+ (list :default :aqua :system-6 :genera :almighty :studio)
  "The visual styles built-in widgets can be drawn in: :default (flat), :aqua (Mac OS X Aqua),
:system-6 (classic 1-bit Macintosh System 6), :genera (Symbolics Genera Dynamic Windows), :almighty
(Genera with glossy faces), :studio (the look of the library's own studio), or any custom style
registered with DEFINE-STYLE.")

(defparameter +shadow-styles+ '(:none :soft :hard :stipple)
  "Elevation shadow styles for the default widget style.")

(defparameter +focus-styles+ '(:ring :glow :marquee :brackets)
  "Keyboard focus indicator styles for the default widget style.")

(defparameter +caret-styles+ '(:bar :thick :block)
  "Text caret styles for the default widget style.")

(defparameter +surface-patterns+ '(:solid :pinstripe :checkerboard :dots :crosshatch)
  "Window background surface patterns for the default widget style.")

(defun register-widget-style (name)
  "Ensure the keyword style NAME is listed in +WIDGET-STYLES+."
  (check-type name keyword)
  (unless (member name +widget-styles+)
    (setf +widget-styles+ (append +widget-styles+ (list name))))
  name)

(defun unregister-widget-style (name)
  "Remove NAME from +WIDGET-STYLES+ (for cleaning up temporary styles in tests)."
  (setf +widget-styles+ (remove name +widget-styles+))
  name)

(defparameter +font-roles+ '(:body :label :heading :code :button)
  "What a theme gives a font for: the body of the text, labels (the small words over things),
headings, code, and buttons. Each is the setting :ROLE-FONT (:heading-font) of a theme.")

(defun role-setting (role)
  (ecase role
    (:body :body-font) (:label :label-font) (:heading :heading-font) (:code :code-font)
    (:button :button-font)))

(defmethod print-object ((theme theme) stream)
  (print-unreadable-object (theme stream :type t)
    (format stream "~s" (theme-name theme))))

(defun derive-sizes (spacing)
  "The sizes worked out from SPACING, as a property list: each of +THEME-SIZES+ times SPACING, to
the nearest whole point (a half up)."
  (loop :for (key size) :in +theme-sizes+
        :collect key :collect (float (floor (+ (* spacing size) 1/2)) 1f0)))

(defun size-value (key value)
  "VALUE, given as the setting KEY (the spacing or a size), as a theme keeps it."
  (unless (and (realp value) (if (eq key :spacing) (plusp value) (not (minusp value))))
    (error "~s is ~s, and it must be a number~:[ of points, 0 or more~; more than 0~]." key value
           (eq key :spacing)))
  (float value 1f0))

(defun hash-tree (value)
  "A hash of VALUE and of everything in it, if it is a list (a font designator), however long."
  (if (consp value)
      (let ((hash (hash:hash-of :list)))
        (loop :for rest = value :then (cdr rest)
              :while (consp rest)
              :do (setf hash (hash:mix hash (hash-tree (car rest)))))
        hash)
      (hash:hash-of value)))

(defun theme-hash (values name)
  (let ((hash (hash:mix hash:+seed+ (hash:hash-of name))))
    (dolist (value values hash)
      (setf hash (hash:mix hash (hash-tree value))))))

(defvar *themes* (make-hash-table :test 'eq #+sbcl :synchronized #+sbcl t)
  "The themes that have names, by name. The window's thread reads it every frame while a REPL may
define a theme, so it is synchronized.")

(defun find-theme (designator)
  "The theme DESIGNATOR: a theme, or the name of one (:dark, :light, or one made by DEFINE-THEME)."
  (if (theme-p designator)
      designator
      (or (gethash designator *themes*)
          (error "There is no theme called ~s. The themes are ~{~s~^, ~}." designator
                 (theme-names)))))

(defun theme-names ()
  "The names of the themes there are."
  (sort (loop :for name :being :the :hash-keys :of *themes* :collect name) #'string<))

(defun merge-extra-colors (base extra)
  "Merge EXTRA (a plist of custom keyword colour tokens and colour designators) over BASE's extra
colours. Signals an error if EXTRA is malformed or uses a built-in theme setting key."
  (let ((merged (if base (copy-list (theme-extra base)) '())))
    (when extra
      (unless (and (listp extra) (evenp (length extra)))
        (error ":EXTRA must be a property list of keyword colour tokens and colours, not ~s." extra))
      (loop :for (key value) :on extra :by #'cddr
            :do (unless (keywordp key)
                  (error "Custom theme token ~s in :EXTRA must be a keyword." key))
                (when (member key +theme-settings+)
                  (error "~s is a built-in theme setting; pass it directly to MAKE-THEME, not in :EXTRA." key))
                (setf (getf merged key) (parse-color value))))
    merged))

(defun make-theme (&rest settings &key name (base :dark) extra &allow-other-keys)
  "A theme like BASE (a theme or its name; :dark if not given) with SETTINGS, which are any of
+THEME-SETTINGS+ (colours as packed colours or \"#rrggbb\" strings, sizes as numbers of points), plus
optional :EXTRA, a property list of custom keyword colour tokens resolved by THEME-COLOR and
inherited by derived themes. If a seed (the background, the text or the accent) is given, the
colours that are worked out from it are worked out again (see +DERIVED-FROM+), except those given
too; if the spacing is given, so are the sizes (+THEME-SIZES+), except those given too. The others
are BASE's."
  (let* ((base (and base (find-theme base)))
         (merged-extra (merge-extra-colors base extra))
         (given (loop :for (key value) :on settings :by #'cddr
                      :unless (member key '(:name :base))
                        :do (unless (or (eq key :extra) (member key +theme-settings+))
                              (error "~s is not something a theme sets. A theme sets ~{~s~^, ~}."
                                     key +theme-settings+))
                        :and :collect key :and :collect value))
         (seeds-given (remove-if-not (lambda (seed) (getf given seed)) +theme-seeds+)))
    (flet ((seed (key)
             (let ((value (getf given key)))
               (cond (value (parse-color value))
                     (base (theme-setting base key))
                     (t (error "A theme with no base needs ~s." key)))))
           (plain (key)
             (let ((value (getf given key)))
               (cond (value value)
                     (base (theme-setting base key))
                     (t (getf +theme-defaults+ key))))))
      (let* ((background (seed :background)) (text (seed :text)) (accent (seed :accent))
             (derived (derive background text accent))
             (spacing (size-value :spacing (plain :spacing)))
             (sizes (derive-sizes spacing))
             (values
               (loop :for key :in +theme-settings+
                     :collect (let ((value (getf given key)))
                                (cond ((member key +theme-seeds+) (seed key))
                                      ((eq key :font-name) (coerce (plain key) 'simple-string))
                                      ((member key '(:body-font :label-font :heading-font
                                                     :code-font :button-font))
                                       (let ((value (plain key)))
                                         (check-font value key)
                                         value))
                                      ((member key '(:font-size :radius)) (plain key))
                                      ((eq key :border-width)
                                       (let ((value (plain key)))
                                         (unless (and (integerp value) (<= 0 value 8))
                                           (error ":border-width must be an integer from 0 to 8, not ~s." value))
                                         value))
                                      ((eq key :style)
                                       (let ((value (plain key)))
                                         (unless (member value +widget-styles+)
                                           (error "~s is not a widget style; the styles are ~{~s~^, ~}."
                                                  value +widget-styles+))
                                         value))
                                      ((eq key :shadow-style)
                                       (let ((value (plain key)))
                                         (unless (member value +shadow-styles+)
                                           (error "~s is not a shadow style; the styles are ~{~s~^, ~}."
                                                  value +shadow-styles+))
                                         value))
                                      ((eq key :focus-style)
                                       (let ((value (plain key)))
                                         (unless (member value +focus-styles+)
                                           (error "~s is not a focus style; the styles are ~{~s~^, ~}."
                                                  value +focus-styles+))
                                         value))
                                      ((eq key :caret-style)
                                       (let ((value (plain key)))
                                         (unless (member value +caret-styles+)
                                           (error "~s is not a caret style; the styles are ~{~s~^, ~}."
                                                  value +caret-styles+))
                                         value))
                                      ((eq key :surface-pattern)
                                       (let ((value (plain key)))
                                         (unless (member value +surface-patterns+)
                                           (error "~s is not a surface pattern; the patterns are ~{~s~^, ~}."
                                                  value +surface-patterns+))
                                         value))
                                      ((eq key :spacing) spacing)
                                      ((assoc key +theme-sizes+)
                                       (cond (value (size-value key value))
                                             ;; Worked out again if the spacing is given.
                                             ((or (null base) (getf given :spacing))
                                              (getf sizes key))
                                             (t (theme-setting base key))))
                                      (value (parse-color value))
                                      ;; Worked out again if a seed it comes from is given.
                                      ((or (null base)
                                           (intersection seeds-given
                                                         (rest (assoc key +derived-from+))))
                                       (getf derived key))
                                      (t (theme-setting base key)))))))
        (apply #'%make-theme
               :name name
               :extra merged-extra
               :given (append (and base (list :base (theme-name base))) given)
               :id (theme-hash (if merged-extra (cons merged-extra values) values) name)
               (loop :for key :in +theme-settings+
                     :for value :in values
                     :collect key :collect value))))))

(defvar *theme-defined-hook* nil
  "A function called with no arguments after DEFINE-THEME has defined a theme, or NIL: the host sets
it so that an open window shows a theme changed in the editor.")

(defun register-theme (theme)
  (setf (gethash (theme-name theme) *themes*) theme)
  (when *theme-defined-hook* (funcall *theme-defined-hook*))
  (theme-name theme))

(defmacro define-theme (name (&key (base :dark)) &body settings)
  "Define the theme called NAME (a keyword), like BASE (:dark if not given) with SETTINGS, as
MAKE-THEME takes them. Defining it again changes it, and a window that shows it shows the change."
  `(register-theme (make-theme :name ,name :base ,base ,@settings)))

(defun change-theme-setting (name key value)
  "Define the theme called NAME again as it was given, on its own base, with the setting KEY (one of
+THEME-SETTINGS+) given as VALUE: what the inspector does. Returns NAME. A seed given anew works out
again what comes from it, as DEFINE-THEME does."
  (let* ((given (theme-given (find-theme name)))
         (base (getf given :base))
         (settings (loop :for (k v) :on given :by #'cddr
                         :unless (or (eq k :base) (eq k key))
                           :append (list k v))))
    (register-theme (apply #'make-theme :name name :base base (append settings (list key value))))))

(defun theme-form (theme)
  "A DEFINE-THEME form that defines THEME again: its base and what was given rather than worked
out, with colours as \"#rrggbb\" strings."
  (let ((given (theme-given theme)))
    `(define-theme ,(theme-name theme) (:base ,(getf given :base))
       ,@(loop :for (key value) :on given :by #'cddr
               :unless (eq key :base)
                 :collect key
                 :and :collect (cond ((member key +theme-colors+)
                                      (color-hex (parse-color value)))
                                     ((eq key :extra)
                                      (list 'quote
                                            (loop :for (k v) :on value :by #'cddr
                                                  :collect k
                                                  :collect (color-hex (parse-color v)))))
                                     ;; A font given as a list is written as data.
                                     ((consp value) (list 'quote value))
                                     (t value))))))

(defun button-color (theme state)
  "The colour of a button of THEME that is STATE (:normal, :hover, :pressed or :disabled)."
  (ecase state
    (:normal (theme-button theme))
    (:hover (theme-button-hover theme))
    (:pressed (theme-button-pressed theme))
    (:disabled (theme-button-disabled theme))))

;;; --- fonts ---
;;;
;;; A font is asked for by a designator, which is data (it is printed in a theme's form and read in a
;;; view's): NIL (the font of the role the widget has), a family's name (\"Menlo\"), a role (:heading),
;;; or a list of a family or a role and what differs from it, (\"Mohave\" :weight 500 :size 16) or
;;; (:heading :size 30), which TYPEFACE writes as a property list. What it comes to in a theme is a
;;; FACE: a family, a weight, a size, a tracking and a line height (or NIL, the font's own), each
;;; filled from the role, kept by the theme so that asking again each frame makes nothing.

(defstruct (face (:constructor %make-face (family weight size tracking line-height id)))
  (family "Helvetica" :type simple-string :read-only t)
  (weight 400 :read-only t)
  (size 15f0 :type single-float :read-only t)
  (tracking 0f0 :type single-float :read-only t)
  (line-height nil :type (or null single-float) :read-only t)
  ;; A hash of the above, for the hashes of the boxes drawn in it.
  (id 0 :type fixnum :read-only t)
  ;; This face at other sizes and weights (a label's :size and :weight), as ((size . weight) . face).
  (variants '()))

(defun make-face (family weight size tracking line-height)
  (let ((family (coerce family 'simple-string))
        (size (float size 1f0))
        (tracking (float tracking 1f0))
        (line-height (and line-height (float line-height 1f0))))
    (%make-face family weight size tracking line-height
                (logand most-positive-fixnum
                        (hash-tree (list family weight size tracking line-height))))))

(defparameter +font-keys+ '(:family :role :weight :size :tracking :line-height)
  "What a font designator written as a property list says.")

(defun designator-plist (designator)
  "DESIGNATOR as a property list of +FONT-KEYS+, or an error that says what is wrong with it."
  (flet ((wrong (why)
           (error "~s is not a font: ~a. A font is a family's name (\"Menlo\"), a role (~{~s~^, ~}), ~
                   or a list of one and what differs from it, such as (\"Mohave\" :weight 500 :size 16) ~
                   or (:heading :size 30), with ~{~s~^, ~}."
                  designator why +font-roles+ (cddr +font-keys+))))
    (let ((plist (cond ((null designator) '())
                       ((stringp designator) (list :family designator))
                       ((member designator +font-roles+) (list :role designator))
                       ((and (consp designator) (stringp (first designator)))
                        (list* :family designator))
                       ((and (consp designator) (member (first designator) +font-roles+))
                        (list* :role designator))
                       ((and (consp designator) (member (first designator) +font-keys+))
                        designator)
                       (t (wrong "it is not one of those")))))
      (unless (evenp (length plist)) (wrong "something has no value"))
      (loop :for (key value) :on plist :by #'cddr
            :do (case key
                  (:family (unless (stringp value) (wrong "the family is not a string")))
                  (:role (unless (member value +font-roles+) (wrong "that role is not one")))
                  (:weight (unless (or (and (integerp value) (<= 1 value 1000))
                                       (member value '(:thin :extra-light :light :regular :medium
                                                       :semibold :bold :extra-bold :black)))
                             (wrong "the weight is not 1 to 1000 or a name, :thin to :black")))
                  (:size (unless (and (realp value) (plusp value)) (wrong "the size is not a number more than 0")))
                  (:tracking (unless (realp value) (wrong "the tracking is not a number")))
                  (:line-height (unless (or (null value) (and (realp value) (plusp value)))
                                  (wrong "the line height is not a number more than 0")))
                  (t (wrong (format nil "~s is not something a font says" key)))))
      plist)))

(defun check-font (value key)
  "Signal an error if VALUE is not a font designator a theme can give for KEY: it cannot be given as
another role (a role's font is not another's)."
  (when value
    (let ((plist (designator-plist value)))
      (when (getf plist :role)
        (error "~s is ~s: a theme's font for a role is a family and what differs, not another role."
               key value)))))

(defvar *typefaces* (make-hash-table :test 'equal #+sbcl :synchronized #+sbcl t)
  "The fonts TYPEFACE has made, by its arguments.")

(defun typeface (&rest arguments)
  "A font, as a property list that a widget's :FONT and a theme's role fonts take: (typeface
[FAMILY-OR-ROLE] &key WEIGHT SIZE TRACKING LINE-HEIGHT). FAMILY-OR-ROLE is a family's name
(\"Mohave\") or a role (one of +FONT-ROLES+: :body, :label, :heading, :code, :button), and WEIGHT (1
to 1000, or :thin, :extra-light, :light, :regular, :medium, :semibold, :bold, :extra-bold, :black),
SIZE (points), TRACKING (points of space after each character) and LINE-HEIGHT (points from one line
to the next) what differs from it; what is not given is the role's, or the widget's role's.
(typeface \"Mohave\" :weight 500 :size 16) is (:family \"Mohave\" :weight 500 :size 16). The
same list for the same arguments, so that calling it in an app's function each frame makes nothing."
  (declare (dynamic-extent arguments))
  (or (gethash arguments *typefaces*)
      (let ((arguments (copy-list arguments)))
        (setf (gethash arguments *typefaces*) (make-typeface arguments)))))

(defun make-typeface (arguments)
  (let* ((base (and arguments
                    (or (stringp (first arguments)) (member (first arguments) +font-roles+))
                    (pop arguments)))
         (plist (append (cond ((null base) '())
                              ((stringp base) (list :family base))
                              (t (list :role base)))
                        arguments)))
    (when (or (getf arguments :family) (getf arguments :role))
      (error "Give the family or the role first, not as ~s: (typeface \"Mohave\" :weight 500)."
             (if (getf arguments :family) :family :role)))
    (designator-plist plist)
    plist))

(defun role-defaults (theme role)
  "The font of ROLE in THEME before what the theme gives for it: the body's from the theme's font and
its size; a heading bold and larger; code in Menlo, smaller."
  (let ((family (theme-font-name theme))
        (size (theme-font-size theme)))
    (ecase role
      ((:body :label :button) (list family 400 size 0 nil))
      (:heading (list family 700 (round (* 7/5 size)) 0 nil))
      (:code (list "Menlo" 400 (max 9 (- size 2)) 0 nil)))))

(defun face-from (base plist)
  "BASE (a face, or a list of family, weight, size, tracking and line height) with what PLIST says."
  (destructuring-bind (family weight size tracking line-height)
      (if (face-p base)
          (list (face-family base) (face-weight base) (face-size base) (face-tracking base)
                (face-line-height base))
          base)
    (flet ((given (key default)
             (multiple-value-bind (indicator value) (get-properties plist (list key))
               (if indicator value default))))
      (make-face (given :family family) (given :weight weight) (given :size size)
                 (given :tracking tracking) (given :line-height line-height)))))

(defun face-variant (face size weight)
  "FACE at SIZE and of WEIGHT, each in place of FACE's if given: FACE itself if neither is, and the
same face each time it is asked for."
  (if (and (or (null size) (= size (face-size face)))
           (or (null weight) (eql weight (face-weight face))))
      face
      (or (loop :for ((s . w) . variant) :in (face-variants face)
                :when (and (eql s size) (eql w weight)) :return variant)
          (let ((variant (face-from face (append (and size (list :size size))
                                                 (and weight (list :weight weight))))))
            (designator-plist (append (and weight (list :weight weight))))
            (push (cons (cons size weight) variant) (face-variants face))
            variant))))

(declaim (inline role-index))
(defun role-index (role)
  (case role
    (:body 0)
    (:label 1)
    (:heading 2)
    (:code 3)
    (:button 4)
    (t (error "~s is not a role of a font; the roles are ~{~s~^, ~}." role +font-roles+))))

(declaim (inline theme-face))
(defun theme-face (theme role)
  "The face of ROLE (one of +FONT-ROLES+) in THEME: what the theme gives for it, over the role's
defaults."
  (let ((faces (theme-role-faces theme))
        (index (role-index role)))
    (or (svref faces index)
        (setf (svref faces index)
              (face-from (role-defaults theme role)
                         (designator-plist (theme-setting theme (role-setting role))))))))

(defun resolve-face (designator role theme)
  "The face that DESIGNATOR (a font designator, or NIL) is in THEME for a widget whose role is ROLE:
the role DESIGNATOR names, or ROLE, with what DESIGNATOR says differs. The same face for the same
arguments, made once."
  (if (null designator)
      (theme-face theme role)
      (let* ((faces (theme-faces theme))
             (by-role (gethash designator faces)))
        (or (cdr (assoc role by-role))
            (let* ((plist (designator-plist designator))
                   (face (face-from (theme-face theme (or (getf plist :role) role)) plist)))
              (setf (gethash (if (stringp designator) (copy-seq designator) designator) faces)
                    (acons role face by-role))
              face)))))

;;; --- the themes that come with the library ---

;;; The dark theme is every colour given, as it was before themes could be made.
(define-theme :dark (:base nil)
  :background (core:pack-color 36 40 56)
  :text (core:pack-color 232 234 242)
  :accent (core:pack-color 72 104 200)
  :panel (core:pack-color 48 53 74)
  :dim-text (core:pack-color 130 136 156)
  :button-text (core:pack-color 255 255 255)
  :ring (core:pack-color 150 200 255)
  :field-border (core:pack-color 86 92 118)
  :field-fill (core:pack-color 24 27 40)
  :field-invalid (core:pack-color 96 34 40)
  :field-disabled (core:pack-color 40 43 58)
  :selection (core:pack-color 72 104 200 160)
  :caret (core:pack-color 240 242 250)
  :track (core:pack-color 24 27 40)
  :thumb (core:pack-color 110 150 235)
  :row-selected (core:pack-color 72 104 200)
  :row-hover (core:pack-color 58 64 90)
  :scrim (core:pack-color 0 0 0 130)
  :tooltip (core:pack-color 232 234 240)
  :tooltip-text (core:pack-color 30 33 46)
  :button (core:pack-color 72 104 200)
  :button-hover (core:pack-color 92 126 224)
  :button-pressed (core:pack-color 52 80 164)
  :button-disabled (core:pack-color 62 66 86)
  :font-name "Helvetica"
  :font-size 15
  :radius 6)

;;; The light theme is its seeds, and the rest worked out.
(define-theme :light (:base :dark)
  :background (core:pack-color 240 241 245)
  :text (core:pack-color 28 30 38)
  :accent (core:pack-color 40 96 210))

;;; The classic Mac OS X Aqua theme: pinstripe backdrops, glossy gel capsules, pearl buttons,
;;; sunken white wells, soft blue focus halos, and Lucida Grande typography.
(define-theme :aqua (:base :light)
  :style :aqua
  :background (core:pack-color 232 232 232)
  :text (core:pack-color 26 26 26)
  :accent (core:pack-color 34 112 222)
  :panel (core:pack-color 245 245 247)
  :dim-text (core:pack-color 92 95 102)
  :button-text (core:pack-color 255 255 255)
  :ring (core:pack-color 74 152 247)
  :field-border (core:pack-color 155 159 166)
  :field-fill (core:pack-color 255 255 255)
  :field-invalid (core:pack-color 253 232 232)
  :field-disabled (core:pack-color 234 236 239)
  :selection (core:pack-color 181 213 255 215)
  :caret (core:pack-color 17 17 17)
  :track (core:pack-color 207 211 218)
  :thumb (core:pack-color 58 139 242)
  :row-selected (core:pack-color 39 112 217)
  :row-hover (core:pack-color 220 235 255)
  :scrim (core:pack-color 0 0 0 75)
  :tooltip (core:pack-color 255 252 209)
  :tooltip-text (core:pack-color 26 26 26)
  :button (core:pack-color 34 112 222)
  :button-hover (core:pack-color 53 132 240)
  :button-pressed (core:pack-color 21 84 181)
  :button-disabled (core:pack-color 213 216 222)
  :font-name "Lucida Grande"
  :font-size 13
  :heading-font '("Lucida Grande" :weight :bold :size 18)
  :button-font '("Lucida Grande" :weight :medium :size 13)
  :code-font '("Menlo" :size 12)
  :radius 5
  :button-padding-x 16
  :button-padding-y 5
  :field-padding-x 7
  :field-padding-y 5
  :row-height 22
  :control-height 22
  :slider-height 24
  :progress-height 14)

;;; Classic Macintosh System 6 (1988-1991): crisp 1-bit black-on-white QuickDraw frames,
;;; checkerboard stipples, hard offset drop shadows, double-ringed default buttons, and Geneva/Monaco.
(define-theme :system-6 (:base :light)
  :style :system-6
  :background (core:pack-color 255 255 255)
  :text (core:pack-color 0 0 0)
  :accent (core:pack-color 0 0 0)
  :panel (core:pack-color 255 255 255)
  :dim-text (core:pack-color 85 85 85)
  :button-text (core:pack-color 255 255 255)
  :ring (core:pack-color 0 0 0)
  :field-border (core:pack-color 0 0 0)
  :field-fill (core:pack-color 255 255 255)
  :field-invalid (core:pack-color 232 232 232)
  :field-disabled (core:pack-color 240 240 240)
  :selection (core:pack-color 198 198 198)
  :caret (core:pack-color 0 0 0)
  :track (core:pack-color 255 255 255)
  :thumb (core:pack-color 0 0 0)
  :row-selected (core:pack-color 0 0 0)
  :row-hover (core:pack-color 228 228 228)
  :scrim (core:pack-color 0 0 0 128)
  :tooltip (core:pack-color 255 255 255)
  :tooltip-text (core:pack-color 0 0 0)
  :button (core:pack-color 0 0 0)
  :button-hover (core:pack-color 34 34 34)
  :button-pressed (core:pack-color 0 0 0)
  :button-disabled (core:pack-color 153 153 153)
  :font-name "Geneva"
  :font-size 13
  :heading-font '("Geneva" :weight :bold :size 18)
  :button-font '("Geneva" :weight :bold :size 13)
  :code-font '("Monaco" :size 12)
  :radius 6
  :button-padding-x 16
  :button-padding-y 6
  :field-padding-x 6
  :field-padding-y 5
  :row-height 21
  :control-height 22
  :slider-height 24
  :progress-height 14)

;;; Symbolics Genera (1985-1993): Dynamic Windows monochrome Lisp Machine aesthetic with sharp
;;; orthogonal double-hairline frames, 50% checkerboard stipple shadows, inverted command bars,
;;; diamond radio buttons, hollow block cursors, margin scrollbars, and Times/Courier typography.
(define-theme :genera (:base :light)
  :style :genera
  :background (core:pack-color 242 242 238)
  :text (core:pack-color 0 0 0)
  :accent (core:pack-color 0 0 0)
  :panel (core:pack-color 255 255 255)
  :dim-text (core:pack-color 82 82 78)
  :button-text (core:pack-color 255 255 255)
  :ring (core:pack-color 0 0 0)
  :field-border (core:pack-color 0 0 0)
  :field-fill (core:pack-color 255 255 255)
  :field-invalid (core:pack-color 230 230 224)
  :field-disabled (core:pack-color 236 236 232)
  :selection (core:pack-color 200 200 194)
  :caret (core:pack-color 0 0 0)
  :track (core:pack-color 255 255 255)
  :thumb (core:pack-color 0 0 0)
  :row-selected (core:pack-color 0 0 0)
  :row-hover (core:pack-color 226 226 220)
  :scrim (core:pack-color 0 0 0 112)
  :tooltip (core:pack-color 255 255 255)
  :tooltip-text (core:pack-color 0 0 0)
  :button (core:pack-color 0 0 0)
  :button-hover (core:pack-color 38 38 36)
  :button-pressed (core:pack-color 0 0 0)
  :button-disabled (core:pack-color 158 158 152)
  :font-name "Times"
  :font-size 14
  :heading-font '("Times" :weight :bold :size 19)
  :button-font '("Times" :weight :bold :size 13)
  :code-font '("Courier" :size 13)
  :radius 0
  :button-padding-x 14
  :button-padding-y 5
  :field-padding-x 6
  :field-padding-y 5
  :row-height 21
  :control-height 22
  :slider-height 24
  :progress-height 14)

;;; Genera with light, glossy, square faces on what can be pressed or dragged, and menus to match. The
;;; words of a button are between its outline and the foot of its face, which wants a point more room.
(define-theme :almighty (:base :genera)
  :style :almighty
  :button-padding-y 6
  :field-padding-y 6)

;;; :almighty in the colors of almighty-lisp: a blue page, navy fields, and pale blue faces with navy words.
;;; Yellow is what is primary or chosen, and cyan what is live: under the pointer, held, or with the
;;; keyboard. The page's words are light and those on faces dark, so the lines, the light and the faces
;;; cannot be worked out from :text and :panel as they are for :almighty: they are in :EXTRA.
(define-theme :almighty-lisp (:base :almighty)
  :background "#193cb8"
  :text "#eff6ff"
  :accent "#fce04d"
  :panel "#1c398e"
  :dim-text "#8ec5ff"
  :button-text "#162556"
  :ring "#53eafd"
  :field-border "#090f22"
  :field-fill "#162556"
  :field-invalid "#5c385b"
  :field-disabled "#1a3279"
  :selection "#1447e6"
  :caret "#53eafd"
  :track "#1c398e"
  :thumb "#53eafd"
  :row-selected "#fce04d"
  :row-hover "#0c6cc0"
  :scrim "#090f2299"
  :tooltip "#162556"
  :tooltip-text "#53eafd"
  :button "#fce04d"
  :button-hover "#fff085"
  :button-pressed "#f6c91f"
  :button-disabled "#1c398e"
  :extra '(;; Lines and words.
           :line "#090f22" :rule "#fce04d" :secondary "#53eafd" :face-text "#162556"
           ;; Light and shade.
           :light "#ffffff" :light-disabled "#ffffff1a" :shade "#162556" :shade-warm "#733e0a"
           :well-shade "#090f22" :groove "#162556ab" :groove-lit "#ffffffcc"
           :track-shade "#090f228c" :track-shade-soft "#090f2240"
           :diamond-shade "#16255652" :diamond-shade-soft "#16255614"
           ;; Faces: the top of each and its foot.
           :face-light-top "#dbeafe" :face-light-foot "#c3dcff"
           :face-light-hover-top "#cefafe" :face-light-hover-foot "#a2f4fd"
           :face-light-pressed-top "#2fd3ea" :face-light-pressed-foot "#53eafd"
           :face-light-disabled-top "#2b4fc6" :face-light-disabled-foot "#2446bd"
           :face-primary-top "#ffe970" :face-primary-foot "#fad53a"
           :face-primary-hover-top "#fff3a0" :face-primary-hover-foot "#ffe562"
           :face-primary-pressed-top "#e0bb2a" :face-primary-pressed-foot "#eccb40"
           :face-primary-disabled-top "#3457c8" :face-primary-disabled-foot "#2d50c2"
           :face-held-top "#a2f4fd" :face-held-foot "#53eafd"
           :face-ink-top "#fce04d" :face-ink-foot "#efc92c"
           :face-ink-pressed-top "#d9b526" :face-ink-pressed-foot "#e6c336"
           :face-ink-disabled-top "#7d93cf" :face-ink-disabled-foot "#7189c8"
           :menu-top "#e4efff" :menu-foot "#cfe3ff"
           ;; The diamonds of radio buttons: top, above the middle, below it, and foot.
           :diamond-top "#f3f8ff" :diamond-upper "#e3efff" :diamond-lower "#c9dfff" :diamond-foot "#bcd7ff"
           :diamond-chosen-top "#fff6b8" :diamond-chosen-upper "#fff0a0"
           :diamond-chosen-lower "#fce04d" :diamond-chosen-foot "#f3ce30"
           :diamond-pressed-top "#d9b526" :diamond-pressed-upper "#dfbb2b"
           :diamond-pressed-lower "#eed052" :diamond-pressed-foot "#f3d75c"
           :diamond-disabled-top "#2f53c9" :diamond-disabled-upper "#2c50c6"
           :diamond-disabled-lower "#2549bf" :diamond-disabled-foot "#2244ba"
           ;; Checkerboards: what is stippled over the page, :panel or :field-invalid; a track has both.
           :page-stipple "#1839b0" :track-fill "#193cb8" :track-stipple "#162556"
           :slider-stipple "#182d6b" :progress-stipple "#1a3279"
           :field-invalid-stipple "#4a2e55" :field-invalid-border "#ff6468"))

;;; The Almighty style in the dark, in grays that lean a little to blue: a page that is nearly black,
;;; gray faces with light words on what can be pressed, and pale faces with dark words on what is primary or
;;; chosen. The words on faces (:face-text) are light, which is what makes the style light them as dark ones.
(define-theme :almighty-dark (:base :almighty)
  :background "#191b21"
  :text "#f7fafe"
  :accent "#f7fafe"
  :panel "#22252c"
  :dim-text "#afb4be"
  :button-text "#0c0d11"
  :ring "#ffffff"
  :field-border "#000000"
  :field-fill "#0c0d11"
  :field-invalid "#3b3f49"
  :field-disabled "#1e2026"
  :selection "#515660"
  :caret "#ffffff"
  :track "#0c0d11"
  :thumb "#f7fafe"
  :row-selected "#f7fafe"
  :row-hover "#3b3f49"
  :scrim "#00000099"
  :tooltip "#0c0d11"
  :tooltip-text "#f7fafe"
  :button "#f7fafe"
  :button-hover "#ffffff"
  :button-pressed "#c7ccd6"
  :button-disabled "#3b3f49"
  :extra '(;; Lines and words.
           :line "#000000" :rule "#d7dce6" :secondary "#f7fafe" :face-text "#f7fafe"
           ;; Light and shade.
           :light "#ffffff" :shade "#000000" :well-shade "#000000"
           :groove "#000000ab" :groove-lit "#ffffff33"
           :track-shade "#0000008c" :track-shade-soft "#00000040"
           :diamond-shade "#00000052" :diamond-shade-soft "#00000014"
           ;; Faces: the top of each and its foot.
           :face-light-top "#474c56" :face-light-foot "#363a44"
           :face-light-hover-top "#575c66" :face-light-hover-foot "#474c56"
           :face-light-pressed-top "#1b1d23" :face-light-pressed-foot "#272a32"
           :face-light-disabled-top "#272a32" :face-light-disabled-foot "#21232a"
           :face-primary-top "#dde2ec" :face-primary-foot "#c6cbd5"
           :face-primary-hover-top "#f0f5fb" :face-primary-hover-foot "#dbe0ea"
           :face-primary-pressed-top "#adb2bc" :face-primary-pressed-foot "#c0c5cf"
           :face-primary-disabled-top "#2b2e36" :face-primary-disabled-foot "#24272e"
           :face-held-top "#8b909a" :face-held-foot "#70757f"
           :face-ink-top "#ebf0f7" :face-ink-foot "#d3d8e2"
           :face-ink-pressed-top "#b6bbc5" :face-ink-pressed-foot "#c7ccd6"
           :face-ink-disabled-top "#757a84" :face-ink-disabled-foot "#676c76"
           ;; Handles a few points wide, lighter than a button to stand out from the page.
           :face-small-top "#757a84" :face-small-foot "#5e636d"
           :face-small-hover-top "#999ea8" :face-small-hover-foot "#7f848e"
           :menu-top "#3f444e" :menu-foot "#2f323b"
           ;; The diamonds of radio buttons: top, above the middle, below it, and foot.
           :diamond-top "#818690" :diamond-upper "#6e737d" :diamond-lower "#555a64" :diamond-foot "#494e58"
           :diamond-chosen-top "#fafdff" :diamond-chosen-upper "#f0f5fb"
           :diamond-chosen-lower "#d9dee8" :diamond-chosen-foot "#c7ccd6"
           :diamond-pressed-top "#adb2bc" :diamond-pressed-upper "#b6bbc5"
           :diamond-pressed-lower "#cbd0da" :diamond-pressed-foot "#d3d8e2"
           :diamond-disabled-top "#292c34" :diamond-disabled-upper "#272a32"
           :diamond-disabled-lower "#22252c" :diamond-disabled-foot "#21232a"
           ;; Checkerboards: what is stippled over the page, :panel or :field-invalid; a track has both.
           :page-stipple "#16181d" :track-fill "#191b21" :track-stipple "#07070a"
           :slider-stipple "#0e0f13" :progress-stipple "#111217"
           :field-invalid-stipple "#16181d" :field-invalid-border "#afb4be"))

;;; The look of the studio's own widgets: grey, black and white, hairlines and small corners, what is
;;; chosen turned the other way round, and the system's fonts. :studio is the dark, :studio-paper the
;;; light. They are for apps: the studio's own themes are in apps/studio/theme.lisp.
(define-theme :studio (:base :dark)
  :style :studio
  :background "#000000"
  :text "#ffffff"
  :accent "#ffffff"
  :panel "#1e1e1e"
  :dim-text "#8f8f8f"
  :button-text "#000000"
  :ring "#ffffff"
  :field-border "#565656"
  :field-fill "#131313"
  :field-invalid "#e5484d"
  :field-disabled "#1e1e1e"
  :selection "#565656"
  :caret "#ffffff"
  :track "#2b2b2b"
  :thumb "#ffffff"
  :row-selected "#ffffff"
  :row-hover "#2b2b2b"
  :scrim "#00000082"
  :tooltip "#ffffff"
  :tooltip-text "#000000"
  :button "#ffffff"
  :button-hover "#e4e4e4"
  :button-pressed "#c3c3c3"
  :button-disabled "#3a3a3a"
  :font-name "System"
  :font-size 15
  :label-font '("System Mono" :size 11 :tracking 0.5 :line-height 14)
  :heading-font '("System" :weight :medium :size 20 :tracking -0.1 :line-height 24)
  :code-font '("System Mono" :size 13 :line-height 20)
  :button-font '("System" :weight :medium :size 13 :tracking 0.65)
  :radius 4)

(define-theme :studio-paper (:base :light)
  :style :studio
  :background "#ffffff"
  :text "#000000"
  :accent "#000000"
  :panel "#f2f2f2"
  :dim-text "#6c6c6c"
  :button-text "#ffffff"
  :ring "#000000"
  :field-border "#c3c3c3"
  :field-fill "#ffffff"
  :field-invalid "#e5484d"
  :field-disabled "#f2f2f2"
  :selection "#d2d2d2"
  :caret "#000000"
  :track "#e4e4e4"
  :thumb "#000000"
  :row-selected "#000000"
  :row-hover "#e4e4e4"
  :scrim "#0000005a"
  :tooltip "#000000"
  :tooltip-text "#ffffff"
  :button "#000000"
  :button-hover "#3a3a3a"
  :button-pressed "#565656"
  :button-disabled "#d2d2d2"
  :font-name "System"
  :font-size 15
  :label-font '("System Mono" :size 11 :tracking 0.5 :line-height 14)
  :heading-font '("System" :weight :medium :size 20 :tracking -0.1 :line-height 24)
  :code-font '("System Mono" :size 13 :line-height 20)
  :button-font '("System" :weight :medium :size 13 :tracking 0.65)
  :radius 4)

(defvar *theme* (find-theme :dark)
  "The theme that what is described, laid out or drawn now is in: bound around a frame's
description to the window's, by WITH-THEME to another, and to a box's own while it is laid out
and drawn.")

(defun current-theme ()
  "The theme that what is described, laid out or drawn now is in."
  *theme*)

(defun theme-color (designator &optional (theme *theme*))
  "The packed colour of DESIGNATOR in THEME (the one being described in, by default):
  - a packed colour, or a string \"#rrggbb\" or \"#rrggbbaa\", which is itself;
  - a colour setting of the theme, :accent, :dim-text, :panel ... (+THEME-COLORS+), or a custom
    token given in the theme's :EXTRA plist;
  - (DESIGNATOR :alpha FRACTION), a colour with that much of it showing, 0 to 1;
  - (:mix A B FRACTION), the colour FRACTION of the way from A to B, each a designator.
NIL is NIL: the widget's own colour from the theme. A colour given as a setting follows the theme,
so it suits a dark window and a light one, and what WITH-THEME draws."
  (etypecase designator
    (null nil)
    ((or (unsigned-byte 32) string) (parse-color designator))
    (keyword (or (and (theme-extra theme) (getf (theme-extra theme) designator))
                 (theme-setting theme designator)))
    (cons (if (eq (first designator) :mix)
              (destructuring-bind (a b fraction) (rest designator)
                (mix-colors (theme-color a theme) (theme-color b theme) fraction))
              (destructuring-bind (color &key (alpha 1)) designator
                (with-alpha (theme-color color theme)
                            (max 0 (min 255 (round (* 255 alpha))))))))))

(defun spaced (size &optional (theme *theme*))
  "SIZE points (at a spacing of 1) in THEME's spacing, to the nearest whole point: for the room in
and round what has no size of its own in a theme, such as a toast or a tooltip."
  (float (floor (+ (* (theme-spacing theme) size) 1/2)) 1f0))
