(defpackage #:almighty-bolt-theme-designer/t/designer
  (:use #:cl #:lisp-unit2 #:almighty-bolt/test-support/screen)
  (:local-nicknames (#:bolt #:almighty-bolt)
                    (#:core #:almighty-bolt/internals)
                    (#:m #:almighty-bolt/machine)
                    (#:s #:almighty-bolt/ui/semantics)
                    (#:almighty #:almighty-bolt-almighty)
                    (#:designer #:almighty-bolt-theme-designer)))

(in-package #:almighty-bolt-theme-designer/t/designer)

;;; The designer worked as a person works it, through the machine interface, in a context with no
;;; window that is tall enough for all of it to show. What it draws is read back from the display
;;; list; what it writes down is read and evaluated, and must be the theme it shows.

(defun open-designer ()
  "The designer and a machine session on it."
  (let ((screen (show-sized 'designer:make-designer 1200f0 3000f0)))
    (values screen (screen-session screen))))

(defun corner-color (screen id)
  "The colour just inside the top left of the control ID (a panel's background)."
  (multiple-value-bind (x y) (core:lookup-target (screen-app screen) id)
    (ground-at screen (+ x 2) (+ y 2))))

(defun button-ground (theme)
  "The color of the face of a primary button in THEME."
  (middle-ground (show-pressable theme :primary) :go))

(defun shown-text (session id)
  (s:node-value (m:find-node session :id id)))

(defun shown-name (session id)
  (s:node-name (m:find-node session :id id)))

(defun defined (session)
  "The theme that the definition the designer shows defines, once evaluated."
  (eval (read-from-string (shown-text session :source))))

(define-test the-accents-hue-changes-the-preview-and-what-is-written-down ()
  (multiple-value-bind (screen session) (open-designer)
    (let ((start (bolt:find-theme :almighty))
          (before (middle-ground screen :sample-button)))
      ;; A green accent: hue 140, and enough saturation and light for a hue to show, as black has none.
      (m:set-value session 60 :id :accent-saturation)
      (m:set-value session 40 :id :accent-lightness)
      (m:set-value session 140 :id :accent-hue)
      (let* ((name (defined session))
             (theme (bolt:find-theme name))
             (accent (bolt:theme-setting theme :accent)))
        (assert-eq :my-theme name)
        (assert-false (eql (bolt:theme-setting start :accent) accent))
        ;; The preview is in the theme written down: its button, and the hover worked out from it.
        (assert-false (eql accent before))
        (assert-eql accent (middle-ground screen :sample-button))
        (assert-false (eql (bolt:theme-setting start :button-hover)
                           (bolt:theme-setting theme :button-hover)))
        ;; Green, more than anything else.
        (multiple-value-bind (r g b) (values (ldb (byte 8 24) accent) (ldb (byte 8 16) accent)
                                             (ldb (byte 8 8) accent))
          (assert-true (> g (max r b)) r g b))
        ;; The seed's field says its colour.
        (assert-equal (bolt:color-hex accent) (shown-text session :accent-hex))))))

(define-test a-background-typed-in-shows-behind-the-preview-and-its-text-is-said-to-be-hard-to-read ()
  (multiple-value-bind (screen session) (open-designer)
    (assert-false (search "wanted" (shown-name session :contrast-0)))
    ;; A gray near the text's: the text on it is hard to read.
    (m:set-value session "#484848" :id :background-hex)
    (assert-eql (bolt:parse-color "#484848") (corner-color screen :preview-back))
    ;; How readable it is, and how readable it has to be.
    (assert-true (search "■  4.5 wanted" (shown-name session :contrast-0)))
    (assert-eql (bolt:parse-color "#484848")
                (bolt:theme-setting (bolt:find-theme (defined session)) :background))))

(define-test starting-from-another-theme-is-that-theme-and-says-no-more ()
  (multiple-value-bind (screen session) (open-designer)
    (m:set-value session ":ALMIGHTY-DARK" :id :themes)
    (let ((dark (bolt:find-theme :almighty-dark)))
      (assert-eql (button-ground dark) (middle-ground screen :sample-button))
      (assert-eql (bolt:theme-setting dark :background) (corner-color screen :preview-back))
      (assert-equal (bolt:color-hex (bolt:theme-setting dark :accent))
                    (shown-text session :accent-hex))
      (assert-equal (format nil "(almighty-bolt:define-theme :my-theme~%    (:base :almighty-dark))")
                    (shown-text session :source)))))

(define-test a-worked-out-colour-can-be-given-and-taken-back ()
  (multiple-value-bind (screen session) (open-designer)
    (assert-equal "WORKED OUT" (shown-name session :button-hex-source))
    (m:set-value session "#d04080" :id :button-hex)
    (assert-eql (bolt:parse-color "#d04080") (middle-ground screen :sample-button))
    (assert-true (search ":button \"#d04080\"" (shown-text session :source)))
    ;; Given, which pressed is taken back.
    (m:click session :id :button-hex-given)
    (assert-eql (button-ground :almighty)
                (middle-ground screen :sample-button))
    (assert-false (search "#d04080" (shown-text session :source)))))

(define-test save-writes-a-file-that-defines-the-theme ()
  (multiple-value-bind (screen session) (open-designer)
    ;; A name no theme has yet, so that only loading the file can define it.
    (let* ((name (format nil "sea-~d" (random 1000000000)))
           (keyword (intern (string-upcase name) :keyword))
           (path (merge-pathnames (format nil "~a.lisp" name) (uiop:temporary-directory))))
      (unwind-protect
           (progn
             (setf (core:context-file-chooser (screen-context screen))
                   (lambda (kind types offered)
                     (assert-eq :save kind)
                     (assert-equal '("lisp") types)
                     (assert-equal (format nil "~a.lisp" name) offered)
                     (namestring path)))
             (m:set-value session name :id :name)
             (m:set-value session 170 :id :accent-hue)
             (m:click session :id :save)
             (assert-true (search "Saved to" (shown-name session :saved)))
             (assert-false (member keyword (bolt:theme-names)))
             (load path)
             (assert-true (member keyword (bolt:theme-names)))
             (assert-equal (shown-text session :accent-hex)
                           (bolt:color-hex (bolt:theme-setting (bolt:find-theme keyword) :accent))))
        (when (probe-file path) (delete-file path))))))

(define-test the-definition-can-be-selected-and-copied ()
  (multiple-value-bind (screen session) (open-designer)
    (m:set-value session 140 :id :accent-hue)
    (m:click session :id :source)
    (m:press-key session :a :modifiers '(:shortcut))
    (m:press-key session :c :modifiers '(:shortcut))
    (let ((copied (core:context-clipboard-text (screen-context screen))))
      (assert-equal (shown-text session :source) copied)
      (assert-true (search ":accent" copied)))))

(define-test more-spacing-makes-the-preview-roomier-and-is-written-down ()
  (multiple-value-bind (screen session) (open-designer)
    (flet ((width (id) (nth-value 2 (core:lookup-target (screen-app screen) id))))
      (let ((before (width :sample-button)))
        (m:set-value session "150%" :id :spacing)
        (assert-eql 1.5 (getf (cdddr (read-from-string (shown-text session :source))) :spacing))
        (assert-eql 1.5f0 (bolt:theme-setting (bolt:find-theme (defined session)) :spacing))
        ;; The sample button's padding at the sides is 21 for 14.
        (assert-eql 14f0 (- (width :sample-button) before))))))

(defun press-keys (screen key &rest modifiers)
  "KEY pressed with MODIFIERS (:shortcut, :shift), and the frames after it."
  (core:handle-event (screen-app screen)
                     (core:make-key-event :timestamp 0 :kind :down :logical-key key
                                          :modifiers (logior (if (member :shortcut modifiers)
                                                                 core:+modifier-shortcut+ 0)
                                                             (if (member :shift modifiers)
                                                                 core:+modifier-shift+ 0))))
  (dotimes (i 3) (draw screen)))

(define-test every-change-is-undone-and-redone-a-run-of-changes-to-one-control-as-one-step ()
  (multiple-value-bind (screen session) (open-designer)
    (let ((first (button-ground :almighty))
          (other (button-ground :almighty-dark)))
      (assert-false (s:node-property (m:find-node session :id :undo) :enabled))
      ;; Two changes to the accent, one after the other, are one step; the start is another.
      (m:set-value session "#30a050" :id :accent-hex)
      (m:set-value session 200 :id :accent-hue)
      (let ((blue (middle-ground screen :sample-button)))
        (m:set-value session ":ALMIGHTY-DARK" :id :themes)
        (assert-eql other (middle-ground screen :sample-button))
        (m:click session :id :undo)
        (assert-eql blue (middle-ground screen :sample-button))
        (assert-true (search "#" (shown-text session :source)))
        (m:click session :id :undo)
        (assert-eql first (middle-ground screen :sample-button))
        (assert-equal (format nil "(almighty-bolt:define-theme :my-theme~%    (:base :almighty))")
                      (shown-text session :source))
        (assert-false (s:node-property (m:find-node session :id :undo) :enabled))
        ;; Redo, by its key, puts them back in order.
        (press-keys screen #\z :shortcut :shift)
        (assert-eql blue (middle-ground screen :sample-button))
        (press-keys screen #\z :shortcut :shift)
        (assert-eql other (middle-ground screen :sample-button))
        ;; And Undo by its key; a change after it leaves nothing to redo.
        (press-keys screen #\z :shortcut)
        (assert-eql blue (middle-ground screen :sample-button))
        (m:set-value session "12" :id :radius)
        (assert-false (s:node-property (m:find-node session :id :redo) :enabled))
        ;; The hue changed again after another step: undone, it is as it was then, and not as the
        ;; slider moved it since.
        (let ((then (shown-text session :accent-hex)))
          (m:set-value session 300 :id :accent-hue)
          (assert-false (equal then (shown-text session :accent-hex)))
          (m:click session :id :undo)
          (assert-equal then (shown-text session :accent-hex)))))))

(define-test a-theme-picked-from-the-bar-is-the-design-and-what-it-gives-can-be-taken-back ()
  (multiple-value-bind (screen session) (open-designer)
    (let ((name (intern (format nil "FLIGHT-~d" (random 1000000000)) :keyword)))
      (eval `(bolt:define-theme ,name (:base :almighty-dark) :accent "#2a6fdb" :font-name "Menlo" :radius 2
               :panel "#e0e4ea"))
      ;; The bar has it once it is drawn again.
      (draw screen)
      (m:set-value session (format nil "~s" name) :id :themes)
      ;; Its name, its seed, its type and the colour it gives, each said to be given.
      (assert-equal (string-downcase (symbol-name name)) (shown-text session :name))
      (assert-equal "#2a6fdb" (shown-text session :accent-hex))
      (assert-equal "Menlo" (shown-text session :font-name))
      (assert-equal "#e0e4ea" (shown-text session :panel-hex))
      (assert-true (m:find-node session :id :panel-hex-given))
      (assert-true (m:find-node session :id :radius-given))
      (assert-equal "DEFAULT" (shown-name session :font-size-source))
      ;; Written down, it defines the theme again.
      (let ((theme (bolt:find-theme (defined session))))
        (dolist (key '(:accent :panel :font-name :radius :background))
          (assert-equal (bolt:theme-setting (bolt:find-theme name) key)
                        (bolt:theme-setting theme key) key)))
      ;; The corners taken back are its base's, and the preview is on its background.
      (m:click session :id :radius-given)
      (assert-equal (princ-to-string (bolt:theme-setting (bolt:find-theme :almighty-dark) :radius))
                    (shown-text session :radius))
      (assert-equal "DEFAULT" (shown-name session :radius-source))
      (assert-eql (bolt:theme-setting (bolt:find-theme :almighty-dark) :background)
                  (corner-color screen :preview-back)))))

(define-test every-theme-there-is-is-in-the-bar-and-is-the-one-that-is-written-down ()
  ;; Those of the design systems that are loaded, whatever they are, and those an app defined.
  (multiple-value-bind (screen session) (open-designer)
    (let ((name (intern (format nil "OF-ITS-OWN-~d" (random 1000000000)) :keyword)))
      ;; Made from no other, as a design system's is; and one made from a theme that is made from another.
      (eval `(bolt:define-theme ,name () :background "#102030" :text "#ffffff" :accent "#40c0a0"
               :style :almighty))
      (eval `(bolt:define-theme :test-of-dark (:base :almighty-dark) :panel "#404448"))
      (draw screen)
      (dolist (theme (bolt:theme-names))
        (m:set-value session (format nil "~s" theme) :id :themes)
        (assert-eql (bolt:theme-setting (bolt:find-theme theme) :background)
                    (corner-color screen :preview-back) theme)
        (let ((read (bolt:find-theme (defined session))))
          (dolist (key bolt:+theme-settings+)
            (assert-equal (bolt:theme-setting (bolt:find-theme theme) key) (bolt:theme-setting read key)
                          theme key))))
      ;; One that is made from none is what a design is made from, and one that is keeps its base.
      (flet ((base-written ()
               (getf (third (read-from-string (shown-text session :source))) :base)))
        (m:set-value session ":TEST-OF-DARK" :id :themes)
        (assert-eq :almighty-dark (base-written))
        (m:set-value session (format nil "~s" name) :id :themes)
        (assert-eq name (base-written))))))

(define-test another-style-is-picked-for-a-theme-and-written-down ()
  (bolt:define-style other-style (almighty:almighty-style))
  (multiple-value-bind (screen session) (open-designer)
    (declare (ignore screen))
    (assert-false (search ":style" (shown-text session :source)))
    (m:set-value session ":OTHER" :id :style)
    (assert-true (search ":style :other" (shown-text session :source)))
    (assert-eq :other (bolt:theme-setting (bolt:find-theme (defined session)) :style))
    (m:set-value session ":ALMIGHTY" :id :style)
    (assert-false (search ":style" (shown-text session :source)))))

(define-test chrome-tokens-change-preview-definition-and-undo ()
  (multiple-value-bind (screen session) (open-designer)
    (declare (ignore screen))
    (m:set-value session "3" :id :border-width)
    (m:set-value session ":HARD" :id :shadow-style)
    (m:set-value session ":DOTS" :id :surface-pattern)
    (let ((theme (bolt:find-theme (defined session))))
      (assert-eql 3 (bolt:theme-setting theme :border-width))
      (assert-eq :hard (bolt:theme-setting theme :shadow-style))
      (assert-eq :dots (bolt:theme-setting theme :surface-pattern)))
    (assert-true (search ":border-width 3" (shown-text session :source)))
    (assert-true (search ":shadow-style :hard" (shown-text session :source)))
    (assert-true (search ":surface-pattern :dots" (shown-text session :source)))
    (m:click session :id :undo)
    (assert-eq :solid (bolt:theme-setting (bolt:find-theme (defined session)) :surface-pattern))))
