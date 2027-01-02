(defpackage #:almighty-bolt/platform/linux/atspi
  (:use #:cl)
  (:local-nicknames (#:dbus #:almighty-bolt/platform/linux/dbus)
                    (#:screen-reader #:almighty-bolt/screen-reader))
  (:export #:application
           #:make-application
           #:open-application
           #:close-application
           #:application-buses
           #:make-bridge
           #:release-bridge
           #:window-focus
           #:answer))

(in-package #:almighty-bolt/platform/linux/atspi)

;;; What Orca reads: the items of src/screen-reader.lisp, made visible over AT-SPI2, the accessibility
;;; protocol of Linux desktops. It is D-Bus, on a bus of its own that org.a11y.Bus on the session bus
;;; names. The app is one object there (the application), registered with the registry; each window
;;; is a frame under it, and each item an object under its frame. A client asks an object for its
;;; properties and calls its methods, which arrive on the windows' thread with everything else, so
;;; the items are read there as the other platforms read them, with no copy and no lock. What changes
;;; is told as signals.
;;;
;;; ANSWER is the whole of what a client asks: the tests call it as a client over the bus would.
;;; Extents are in points from the top left of the window, as screen and as window coordinates:
;;; Wayland does not say where a window is.

(defparameter *root* "/org/a11y/atspi/accessible/root")
(defparameter *null* "/org/a11y/atspi/null")
(defparameter *cache* "/org/a11y/atspi/cache")

(defstruct (application (:constructor %make-application (name emit)))
  "The process as AT-SPI knows it."
  (name "almighty-bolt")
  ;; Called with path, interface, member, detail, two numbers and a variant for each event.
  (emit nil)
  ;; The accessibility bus, and the session bus for whether a screen reader runs.
  (bus nil)
  (session nil)
  (bus-name ":1.0")
  ;; The registry's object that the application is a child of, as (bus-name path).
  (parent (list "" "/org/a11y/atspi/null"))
  ;; What the registry names the application.
  (id 0)
  ;; The last number given to an object's path.
  (count 0)
  ;; The frames and items by path.
  (objects (make-hash-table :test 'equal))
  (frames '())
  ;; True while the desktop says that a screen reader runs.
  (reading nil))

(defstruct (object (:constructor make-object (path frame item)))
  "A frame (ITEM is NIL) or an item of one."
  (path "")
  (frame nil)
  (item nil)
  ;; The text it was last known to hold, and the paths of its children as a client was last told them
  ;; or given them; :UNKNOWN before.
  (text :unknown)
  (children :unknown))

(defstruct (frame (:constructor %make-frame (title size)))
  "A window."
  (title "")
  ;; Returns the window's width and height in points.
  (size nil)
  (object nil)
  (bridge nil)
  (focused nil)
  ;; The object last told to have the keyboard.
  (focus nil))

(defun next-path (app)
  (format nil "/org/a11y/atspi/accessible/~d" (incf (application-count app))))

(defun reference (app object)
  "OBJECT (an OBJECT, :ROOT or NIL) as AT-SPI refers to it: (bus-name path)."
  (cond ((null object) (list "" *null*))
        ((eq object :root) (list (application-bus-name app) *root*))
        (t (list (application-bus-name app) (object-path object)))))

;;; --- events ---

(defun event (app object class member detail &optional (first 0) (second 0) (any (list :variant "i" 0)))
  "Tell the event MEMBER (of CLASS, \"Object\" or \"Window\") of OBJECT."
  (let ((emit (application-emit app)))
    (when emit
      (funcall emit (if (eq object :root) *root* (object-path object))
               (format nil "org.a11y.atspi.Event.~a" class) member detail first second any))))

(defun state-changed (app object state on)
  (event app object "Object" "StateChanged" state (if on 1 0)))

;;; --- the tree ---

(defun watch (frame)
  "A client asks about FRAME's window: from now on it is told what changes."
  (let ((bridge (frame-bridge frame)))
    (setf (screen-reader:bridge-watched bridge) t)
    (screen-reader:ensure-fresh bridge)))

(defun element (item)
  (screen-reader:item-element item))

(defun children-of (app object)
  (cond ((eq object :root)
         (mapcar #'frame-object (application-frames app)))
        (t (watch (object-frame object))
           (let* ((item (object-item object))
                  (children (mapcar #'element
                                    (if item
                                        (screen-reader:item-children item)
                                        (screen-reader:bridge-roots (frame-bridge (object-frame object)))))))
             (when (eq (object-children object) :unknown)
               (setf (object-children object) (mapcar #'object-path children)))
             children))))

(defun parent-of (object)
  (cond ((eq object :root) nil)
        ((null (object-item object)) :root)
        (t (let ((parent (screen-reader:item-parent (object-item object))))
             (if parent
                 (element parent)
                 (frame-object (object-frame object)))))))

(defun find-object (app path)
  "The object at PATH, or NIL."
  (if (equal path *root*)
      :root
      (let ((object (gethash path (application-objects app))))
        (when object
          (watch (object-frame object))
          ;; Its item may have gone when the items were made again.
          (setf object (gethash path (application-objects app)))
          (when (and object (eq (object-text object) :unknown))
            (setf (object-text object) (text-of-object object))))
        object)))

;;; --- what an object is ---

(defun role-of (object)
  "The item's role, or :FRAME or :APPLICATION."
  (cond ((eq object :root) :application)
        ((object-item object) (screen-reader:item-role (object-item object)))
        (t :frame)))

(defun parent-role (item)
  (let ((parent (screen-reader:item-parent item)))
    (and parent (screen-reader:item-role parent))))

(defun atspi-role (object)
  "AT-SPI's number and name for the role of OBJECT (atspi-constants.h)."
  (let* ((role (role-of object))
         (parent (and (not (eq object :root)) (object-item object) (parent-role (object-item object)))))
    (ecase role
      (:application (values 75 "application"))
      (:frame (values 23 "frame"))
      (:static-text (values 29 "label"))
      (:button (values 43 "button"))
      (:menu-button (if (eq parent :menu-bar)
                        (values 33 "menu")
                        (values 43 "button")))
      (:text-field (values 79 "entry"))
      (:text-area (values 61 "text"))
      ((:combo-box :pop-up-button) (values 11 "combo box"))
      (:checkbox (values 7 "check box"))
      ((:busy-indicator :progress-bar) (values 42 "progress bar"))
      (:menu-item (values 35 "menu item"))
      (:menu-bar (values 34 "menu bar"))
      (:image (values 27 "image"))
      (:slider (values 51 "slider"))
      (:splitter (values 50 "separator"))
      ((:group :radio-group) (values 39 "panel"))
      (:tab-group (values 38 "page tab list"))
      (:radio-button (if (eq parent :tab-group)
                         (values 37 "page tab")
                         (values 44 "radio button")))
      (:list (values 31 "list"))
      (:outline (values 65 "tree"))
      (:row (if (eq parent :list)
                (values 32 "list item")
                (values 91 "tree item"))))))

(defun text-role-p (role)
  (member role '(:text-field :combo-box :text-area)))

(defun reading-focus (bridge)
  "The item that Orca is to take as having the keyboard: the row the keyboard is on in an open menu;
the chosen one of a group of options that has it, so that each choice an arrow key makes is read, as
of GTK's radio buttons; or else the one that has it."
  (let ((items (screen-reader:all-items bridge)))
    (or (find-if #'screen-reader:item-highlighted items)
        (let ((item (find-if #'screen-reader:item-focused items)))
          (and item
               (or (find-if #'screen-reader:item-selected
                            (and (member (screen-reader:item-role item) '(:radio-group :tab-group))
                                 (screen-reader:item-children item)))
                   item))))))

(defun reading-focused-p (item)
  "True if ITEM's states say that it has the keyboard, by READING-FOCUS."
  (let ((parent (screen-reader:item-parent item)))
    (case (screen-reader:item-role item)
      ((:radio-group :tab-group)
       (and (screen-reader:item-focused item)
            (notany #'screen-reader:item-selected (screen-reader:item-children item))))
      (:radio-button (or (screen-reader:item-focused item)
                         (and (screen-reader:item-selected item) parent
                              (screen-reader:item-focused parent))))
      (t (or (screen-reader:item-focused item) (screen-reader:item-highlighted item))))))

(defun name-of (app object)
  (case (role-of object)
    ;; The application is called by its first window.
    (:application (let ((frame (first (application-frames app))))
                    (if frame (frame-title frame) (application-name app))))
    (:frame (frame-title (object-frame object)))
    (t (let* ((item (object-item object))
              (role (screen-reader:item-role item))
              (name (if (eq role :static-text)
                        (screen-reader:item-value item)
                        (screen-reader:item-label item)))
              (said (if name (screen-reader:text-of name) ""))
              ;; Orca reads a pop-up button's name and role, never what it shows, so that is part of
              ;; its name.
              (shown (if (eq role :pop-up-button) (text-of-object object) "")))
         (cond ((or (string= shown "") (string= shown said)) said)
               ((string= said "") shown)
               (t (format nil "~a ~a" said shown)))))))

(defun help-of (object)
  (let* ((item (and (not (eq object :root)) (object-item object)))
         (help (and item (screen-reader:item-help item))))
    (if help (screen-reader:text-of help) "")))

(defun identifier-of (object)
  (let ((item (and (not (eq object :root)) (object-item object))))
    (or (and item (screen-reader:item-identifier item)) "")))

(defun text-of-object (object)
  "The words the Text interface gives: a text's, a field's, or a pop-up button's choice."
  (let* ((item (object-item object))
         (value (and item (screen-reader:item-value item))))
    (if (and item (member (screen-reader:item-role item) '(:static-text :text-field :combo-box :text-area
                                                          :pop-up-button))
             value)
        (screen-reader:text-of value)
        "")))

(defun action-names (object)
  "What can be done to OBJECT: \"click\", \"expand\" and \"collapse\", \"show-menu\"."
  (let ((item (and (not (eq object :root)) (object-item object))))
    (when item
      (append (when (member (screen-reader:item-role item)
                            '(:button :menu-item :menu-button :pop-up-button :checkbox :radio-button :row))
                (list "click"))
              (when (screen-reader:item-expanded item)
                (list "expand" "collapse"))
              (when (screen-reader:item-menu item)
                (list "show-menu"))))))

(defun interfaces-of (object)
  (let ((role (role-of object)))
    (append (list "org.a11y.atspi.Accessible")
            (case role
              (:application (list "org.a11y.atspi.Application"))
              (t (append (list "org.a11y.atspi.Component")
                         (when (action-names object) (list "org.a11y.atspi.Action"))
                         (when (member role '(:slider :progress-bar :splitter)) (list "org.a11y.atspi.Value"))
                         (when (or (text-role-p role) (member role '(:static-text :pop-up-button)))
                           (list "org.a11y.atspi.Text"))
                         (when (text-role-p role) (list "org.a11y.atspi.EditableText"))
                         (when (member role '(:radio-group :tab-group :list :outline))
                           (list "org.a11y.atspi.Selection"))))))))

(defun states-of (object)
  "OBJECT's states, as AT-SPI's two words of bits (atspi-constants.h's numbers)."
  (let ((bits '())
        (role (role-of object))
        (item (and (not (eq object :root)) (object-item object))))
    (flet ((state (&rest numbers)
             (setf bits (append numbers bits))))
      (state 25 30)                                   ; showing, visible
      (unless (and item (not (screen-reader:item-enabled item)))
        (state 8 24))                                 ; enabled, sensitive
      (when (and (eq role :frame) (frame-focused (object-frame object)))
        (state 1))                                    ; active
      (when item
        (when (text-role-p role)
          (state 11 7 (if (eq role :text-area) 17 26))) ; focusable, editable, multi-line or single-line
        (when (reading-focused-p item)
          (state 11 12))                              ; focusable, focused
        (when (eq role :checkbox)
          (state 41)                                  ; checkable
          (when (eql (screen-reader:item-value item) 1) (state 4)))
        (when (eq role :radio-button)
          (state 41 22)                               ; checkable, selectable
          (when (screen-reader:item-selected item) (state 4 23)))
        (when (eq role :row)
          (state 22)
          (when (screen-reader:item-selected item) (state 23)))
        (when (screen-reader:item-expanded item)
          (state 9)                                   ; expandable
          (state (if (eq (screen-reader:item-expanded item) :expanded) 10 5)))
        (when (eq role :menu-button)
          (state 42))                                 ; has a popup
        (when (eq role :busy-indicator)
          (state 3))))                                ; busy
    (let ((low 0) (high 0))
      (dolist (bit bits)
        (if (< bit 32)
            (setf low (logior low (ash 1 bit)))
            (setf high (logior high (ash 1 (- bit 32))))))
      (list low high))))

;;; --- where ---

(defun extents (object coordinates)
  "OBJECT's x, y, width and height in whole points: in the window, or from its parent's corner when
COORDINATES is 2."
  (let ((item (and (not (eq object :root)) (object-item object))))
    (cond (item
           (multiple-value-bind (x y width height) (screen-reader:screen-rect item)
             (let ((parent (and (eql coordinates 2) (screen-reader:item-parent item))))
               (when parent
                 (decf x (screen-reader:item-x parent))
                 (decf y (screen-reader:item-y parent))))
             (list (round x) (round y) (round width) (round height))))
          ((eq object :root) (list 0 0 0 0))
          (t (multiple-value-bind (width height) (funcall (frame-size (object-frame object)))
               (list 0 0 (round width) (round height)))))))

(defun contains-p (object x y coordinates)
  (destructuring-bind (left top width height) (extents object coordinates)
    (and (<= left x (+ left width)) (<= top y (+ top height)))))

(defun object-at (object x y coordinates)
  "The deepest object under X, Y, or OBJECT if it is there, or NIL."
  (let ((found (screen-reader:item-at (frame-bridge (object-frame object)) x y)))
    (cond (found (element found))
          ((contains-p object x y coordinates) object))))

;;; --- properties ---

(defun locale ()
  (let ((name (or (sb-ext:posix-getenv "LANG") "C")))
    (subseq name 0 (position #\. name))))

(defun values-of (item)
  "A slider's, progress bar's or divider's value, minimum, maximum and step, as doubles."
  (flet ((number (value default) (float (if (realp value) value default) 1d0)))
    (let* ((value (number (screen-reader:item-value item) 0))
           (minimum (number (screen-reader:item-minimum item) 0))
           (maximum (number (screen-reader:item-maximum item) value)))
      (values value minimum maximum
              (if (eq (screen-reader:item-role item) :slider) (/ (- maximum minimum) 20) 0d0)))))

(defun properties (app object interface)
  "The properties of INTERFACE on OBJECT, as a list of (name signature value)."
  (when (member interface (interfaces-of object) :test #'equal)
    (let ((item (and (not (eq object :root)) (object-item object))))
      (cond
        ((equal interface "org.a11y.atspi.Accessible")
         (list (list "Name" "s" (name-of app object))
               (list "Description" "s" (help-of object))
               (list "HelpText" "s" (help-of object))
               (list "Parent" "(so)" (if (eq object :root)
                                         (application-parent app)
                                         (reference app (parent-of object))))
               (list "ChildCount" "i" (length (children-of app object)))
               (list "Locale" "s" (locale))
               (list "AccessibleId" "s" (identifier-of object))))
        ((equal interface "org.a11y.atspi.Application")
         (list (list "ToolkitName" "s" "almighty-bolt")
               (list "Version" "s" "0.5")
               (list "ToolkitVersion" "s" "0.5")
               (list "AtspiVersion" "s" "2.1")
               (list "Id" "i" (application-id app))))
        ((equal interface "org.a11y.atspi.Action")
         (list (list "NActions" "i" (length (action-names object)))))
        ((equal interface "org.a11y.atspi.Value")
         (multiple-value-bind (value minimum maximum step) (values-of item)
           (list (list "MinimumValue" "d" minimum)
                 (list "MaximumValue" "d" maximum)
                 (list "MinimumIncrement" "d" step)
                 (list "CurrentValue" "d" value)
                 (list "Text" "s" ""))))
        ((equal interface "org.a11y.atspi.Text")
         (list (list "CharacterCount" "i" (length (text-of-object object)))
               (list "CaretOffset" "i" 0)))
        ((equal interface "org.a11y.atspi.Selection")
         (list (list "NSelectedChildren" "i"
                     (count-if #'screen-reader:item-selected (screen-reader:item-children item)))))
        (t '())))))

(defun introspection (object)
  (format nil "<node>~{<interface name=\"~a\"/>~}</node>"
          (append (list "org.freedesktop.DBus.Introspectable" "org.freedesktop.DBus.Properties")
                  (interfaces-of object))))

(defun answer-properties (app object member arguments)
  (cond ((equal member "Get")
         (destructuring-bind (interface name) arguments
           (let ((property (assoc name (properties app object interface) :test #'equal)))
             (when property
               (values "v" (list (list :variant (second property) (third property))))))))
        ((equal member "GetAll")
         (values "a{sv}"
                 (list (loop :for (name signature value) :in (properties app object (first arguments))
                             :collect (cons name (list :variant signature value))))))
        ((equal member "Set")
         (destructuring-bind (interface name value) arguments
           (cond ((and (equal interface "org.a11y.atspi.Application") (equal name "Id") (eq object :root))
                  (setf (application-id app) value)
                  (values "" '()))
                 ((and (equal interface "org.a11y.atspi.Value") (equal name "CurrentValue")
                       (not (eq object :root)) (eq (role-of object) :slider))
                  (screen-reader:slide-item (object-item object) value)
                  (values "" '())))))))

;;; --- the interfaces' methods ---

(defmacro answering (member &body clauses)
  "CLAUSES are (name signature value-forms...); the values of the clause called MEMBER, or NIL."
  `(cond ,@(loop :for (name signature . forms) :in clauses
                 :collect `((equal ,member ,name) (values ,signature (list ,@forms))))))

(defun nth-or-nil (index list)
  (and (<= 0 index) (nth index list)))

(defun answer-accessible (app object member arguments)
  (answering member
    ("GetChildAtIndex" "(so)" (reference app (nth-or-nil (first arguments) (children-of app object))))
    ("GetChildren" "a(so)" (mapcar (lambda (child) (reference app child)) (children-of app object)))
    ("GetIndexInParent" "i" (let ((parent (parent-of object)))
                              (if parent
                                  (or (position object (children-of app parent)) -1)
                                  -1)))
    ("GetRelationSet" "a(ua(so))" '())
    ("GetRole" "u" (values (atspi-role object)))
    ("GetRoleName" "s" (nth-value 1 (atspi-role object)))
    ("GetLocalizedRoleName" "s" (nth-value 1 (atspi-role object)))
    ("GetState" "au" (states-of object))
    ("GetAttributes" "a{ss}" (list (cons "toolkit" "almighty-bolt") (cons "id" (identifier-of object))))
    ("GetApplication" "(so)" (reference app :root))
    ("GetInterfaces" "as" (interfaces-of object))))

(defun grab-focus (object)
  "A press is what gives a field the keyboard here; other things do not take it."
  (let ((item (object-item object)))
    (cond ((not (and item (text-role-p (screen-reader:item-role item)))) nil)
          ((screen-reader:item-focused item) t)
          (t (screen-reader:press-item item)))))

(defun answer-component (app object member arguments)
  (cond
    ((equal member "GetExtents") (values "(iiii)" (list (extents object (first arguments)))))
    ((equal member "GetPosition") (values "ii" (subseq (extents object (first arguments)) 0 2)))
    ((equal member "GetSize") (values "ii" (subseq (extents object 1) 2)))
    (t (answering member
         ("Contains" "b" (destructuring-bind (x y coordinates) arguments
                           (contains-p object x y coordinates)))
         ("GetAccessibleAtPoint" "(so)" (destructuring-bind (x y coordinates) arguments
                                          (reference app (object-at object x y coordinates))))
         ("GetLayer" "u" (if (object-item object) 3 7))
         ("GetMDIZOrder" "n" 0)
         ("GetAlpha" "d" 1d0)
         ("GrabFocus" "b" (grab-focus object))
         ("ScrollTo" "b" nil)
         ("ScrollToPoint" "b" nil)
         ("SetExtents" "b" nil)
         ("SetPosition" "b" nil)
         ("SetSize" "b" nil)))))

(defun do-action (object index)
  (let ((name (nth-or-nil index (action-names object)))
        (item (object-item object)))
    (and (cond ((equal name "click") (screen-reader:press-item item))
               ((equal name "expand") (screen-reader:expand-item item t))
               ((equal name "collapse") (screen-reader:expand-item item nil))
               ((equal name "show-menu") (screen-reader:show-item-menu item)))
         t)))

(defun answer-action (object member arguments)
  (let ((name (or (nth-or-nil (or (first arguments) 0) (action-names object)) "")))
    (answering member
      ("GetName" "s" name)
      ("GetLocalizedName" "s" name)
      ("GetDescription" "s" "")
      ("GetKeyBinding" "s" "")
      ("GetActions" "a(sss)" (loop :for each :in (action-names object) :collect (list each "" "")))
      ("DoAction" "b" (do-action object (first arguments))))))

(defun blank-p (char)
  (member char '(#\Space #\Tab #\Newline)))

(defun word-start (text offset)
  "Where the word that OFFSET is in, or follows, begins."
  (let ((i (min offset (1- (length text)))))
    (loop :while (and (> i 0) (blank-p (char text i))) :do (decf i))
    (loop :while (and (> i 0) (not (blank-p (char text (1- i))))) :do (decf i))
    (max i 0)))

(defun unit-bounds (text offset unit)
  "The start and end of the :CHARACTER, :WORD or :LINE of TEXT at OFFSET. A word takes the space
after it, and a line its line break."
  (let ((length (length text)))
    (if (or (zerop length) (< offset 0) (>= offset length))
        (values (max 0 (min offset length)) (max 0 (min offset length)))
        (ecase unit
          (:character (values offset (1+ offset)))
          (:word (let ((end (word-start text offset)))
                   (loop :while (and (< end length) (not (blank-p (char text end)))) :do (incf end))
                   (loop :while (and (< end length) (blank-p (char text end))) :do (incf end))
                   (values (word-start text offset) end)))
          (:line (let ((before (position #\Newline text :end offset :from-end t))
                       (after (position #\Newline text :start offset)))
                   (values (if before (1+ before) 0) (if after (1+ after) length))))))))

(defun text-unit (text offset unit where)
  "The words of the unit of TEXT at OFFSET, or WHERE is :BEFORE or :AFTER the one there, with where
they start and end."
  (multiple-value-bind (start end) (unit-bounds text offset unit)
    (ecase where
      (:at)
      (:before (if (> start 0)
                   (multiple-value-setq (start end) (unit-bounds text (1- start) unit))
                   (setf end start)))
      (:after (if (< end (length text))
                  (multiple-value-setq (start end) (unit-bounds text end unit))
                  (setf start end))))
    (list (subseq text start end) start end)))

(defun answer-text (object member arguments)
  (let ((text (text-of-object object)))
    (flet ((range (start end)
             (let* ((end (if (minusp end) (length text) (min end (length text))))
                    (start (max 0 (min start end))))
               (subseq text start end)))
           ;; AtspiTextBoundaryType: character, word start and end, sentence start and end, line
           ;; start and end.
           (boundary (type) (case type (0 :character) ((1 2) :word) (t :line))))
      (cond
        ((member member '("GetTextAtOffset" "GetTextBeforeOffset" "GetTextAfterOffset") :test #'equal)
         (destructuring-bind (offset type) arguments
           (values "sii" (text-unit text offset (boundary type)
                                    (cond ((equal member "GetTextAtOffset") :at)
                                          ((equal member "GetTextBeforeOffset") :before)
                                          (t :after))))))
        ;; AtspiTextGranularity: character, word, sentence, line, paragraph.
        ((equal member "GetStringAtOffset")
         (destructuring-bind (offset granularity) arguments
           (values "sii" (text-unit text offset (case granularity (0 :character) (1 :word) (t :line)) :at))))
        ((member member '("GetCharacterExtents" "GetRangeExtents") :test #'equal)
         (values "iiii" (extents object (car (last arguments)))))
        ((member member '("GetAttributes" "GetAttributeRun") :test #'equal)
         (values "a{ss}ii" (list '() 0 (length text))))
        ((equal member "GetSelection") (values "ii" (list 0 0)))
        (t (answering member
             ("GetText" "s" (destructuring-bind (start end) arguments (range start end)))
             ("GetCharacterAtOffset" "i" (let ((offset (first arguments)))
                                           (if (< -1 offset (length text)) (char-code (char text offset)) 0)))
             ("GetAttributeValue" "s" "")
             ("GetDefaultAttributes" "a{ss}" '())
             ("GetDefaultAttributeSet" "a{ss}" '())
             ("GetOffsetAtPoint" "i" -1)
             ("GetNSelections" "i" 0)
             ("SetCaretOffset" "b" nil)
             ("AddSelection" "b" nil)
             ("RemoveSelection" "b" nil)
             ("SetSelection" "b" nil)
             ("ScrollSubstringTo" "b" nil)))))))

(defun answer-editable-text (object member arguments)
  (let ((item (object-item object))
        (text (text-of-object object)))
    (flet ((type-text (new)
             (screen-reader:type-into-item item new))
           (clamp (offset)
             (max 0 (min offset (length text)))))
      (answering member
        ("SetTextContents" "b" (type-text (first arguments)))
        ("InsertText" "b" (destructuring-bind (position inserted length) arguments
                            (declare (ignore length))
                            (let ((at (clamp position)))
                              (type-text (concatenate 'string (subseq text 0 at) inserted (subseq text at))))))
        ("DeleteText" "b" (destructuring-bind (start end) arguments
                            (let ((start (clamp start))
                                  (end (if (minusp end) (length text) (clamp end))))
                              (and (< start end)
                                   (type-text (concatenate 'string (subseq text 0 start) (subseq text end)))))))
        ("CopyText" "")
        ("CutText" "b" nil)
        ("PasteText" "b" nil)))))

(defun selected-children (object)
  (remove-if-not #'screen-reader:item-selected (screen-reader:item-children (object-item object))))

(defun answer-selection (app object member arguments)
  (let ((children (screen-reader:item-children (object-item object))))
    (answering member
      ("GetSelectedChild" "(so)" (let ((chosen (nth-or-nil (first arguments) (selected-children object))))
                                   (reference app (and chosen (element chosen)))))
      ("SelectChild" "b" (let ((child (nth-or-nil (first arguments) children)))
                           (and child
                                (or (screen-reader:item-selected child) (screen-reader:press-item child))
                                t)))
      ("IsChildSelected" "b" (let ((child (nth-or-nil (first arguments) children)))
                               (and child (screen-reader:item-selected child) t)))
      ;; One thing is chosen at a time, and is let go of only by choosing another.
      ("DeselectSelectedChild" "b" nil)
      ("DeselectChild" "b" nil)
      ("SelectAll" "b" nil)
      ("ClearSelection" "b" nil))))

(defun answer (app path interface member arguments)
  "What a client is told when it calls MEMBER of INTERFACE on the object at PATH with ARGUMENTS: the
reply's signature and its values (a list), or NIL if there is no such thing to call."
  (cond
    ((equal interface "org.freedesktop.DBus.Peer")
     (answering member ("Ping" "")))
    ((equal path *cache*)
     ;; Nothing is told ahead: a client asks each object when it wants it.
     (when (equal interface "org.a11y.atspi.Cache")
       (answering member ("GetItems" "a((so)(so)(so)iiassusau)" '()))))
    (t (let ((object (find-object app path)))
         (when object
           (cond ((equal interface "org.freedesktop.DBus.Introspectable")
                  (answering member ("Introspect" "s" (introspection object))))
                 ((equal interface "org.freedesktop.DBus.Properties")
                  (answer-properties app object member arguments))
                 ((not (member interface (interfaces-of object) :test #'equal)) nil)
                 ((equal interface "org.a11y.atspi.Accessible")
                  (answer-accessible app object member arguments))
                 ((equal interface "org.a11y.atspi.Application")
                  (answering member
                    ("GetLocale" "s" (locale))))
                 ((equal interface "org.a11y.atspi.Component")
                  (answer-component app object member arguments))
                 ((equal interface "org.a11y.atspi.Action")
                  (answer-action object member arguments))
                 ((equal interface "org.a11y.atspi.Text")
                  (answer-text object member arguments))
                 ((equal interface "org.a11y.atspi.EditableText")
                  (answer-editable-text object member arguments))
                 ((equal interface "org.a11y.atspi.Selection")
                  (answer-selection app object member arguments))))))))

;;; --- telling what changed ---

(defun tell-children (app object)
  "Tell which of OBJECT's children came and went since they were last told."
  (let ((old (object-children object))
        (new (mapcar #'object-path (children-of app object))))
    (setf (object-children object) new)
    ;; One whose children no client was given has nothing to tell.
    (unless (eq old :unknown)
      ;; The last first, so that each index is still right for a client that takes them out one by one.
      (loop :for i :from (1- (length old)) :downto 0
            :for path := (nth i old)
            :unless (member path new :test #'equal)
              :do (event app object "Object" "ChildrenChanged" "remove" i 0
                         (list :variant "(so)" (list (application-bus-name app) path))))
      (loop :for path :in new
            :for i :from 0
            :unless (member path old :test #'equal)
              :do (event app object "Object" "ChildrenChanged" "add" i 0
                         (list :variant "(so)" (list (application-bus-name app) path)))))))

(defun tell-tree (app frame)
  (tell-children app (frame-object frame))
  (dolist (item (screen-reader:all-items (frame-bridge frame)))
    (let ((object (element item)))
      (tell-children app object)
      (when (eq (object-text object) :unknown)
        (setf (object-text object) (text-of-object object))))))

(defun tell-text (app object)
  "Tell how OBJECT's text changed: what was taken out where, and what was put in."
  (let ((old (object-text object))
        (new (text-of-object object)))
    (setf (object-text object) new)
    (when (eq old :unknown)
      (setf old ""))
    (let* ((shorter (min (length old) (length new)))
           (before (or (mismatch old new) shorter))
           (after (loop :for i :from 0 :below (- shorter before)
                        :while (char= (char old (- (length old) 1 i)) (char new (- (length new) 1 i)))
                        :count t))
           (gone (subseq old before (- (length old) after)))
           (come (subseq new before (- (length new) after))))
      (when (plusp (length gone))
        (event app object "Object" "TextChanged" "delete" before (length gone) (list :variant "s" gone)))
      (when (plusp (length come))
        (event app object "Object" "TextChanged" "insert" before (length come) (list :variant "s" come))))))

(defun tell-value (app object)
  (let ((item (object-item object)))
    (case (screen-reader:item-role item)
      (:static-text
       (event app object "Object" "PropertyChange" "accessible-name" 0 0
              (list :variant "s" (name-of app object)))
       (tell-text app object))
      ((:text-field :combo-box :text-area)
       (tell-text app object))
      (:pop-up-button
       (event app object "Object" "PropertyChange" "accessible-name" 0 0
              (list :variant "s" (name-of app object)))
       (tell-text app object))
      (:checkbox
       (state-changed app object "checked" (eql (screen-reader:item-value item) 1)))
      (:radio-button
       (state-changed app object "checked" (screen-reader:item-selected item))
       (state-changed app object "selected" (screen-reader:item-selected item)))
      ((:slider :progress-bar :splitter)
       (event app object "Object" "PropertyChange" "accessible-value" 0 0
              (list :variant "d" (values (values-of item))))))))

(defun post (app thing notification elements)
  "Tell what NOTIFICATION (as SCREEN-READER:BRIDGE-POSTER is given it) happened to THING: an item's
object, or a frame (its window)."
  (cond
    ((frame-p thing)
     ;; A layout change that names things is about where they are, told on each.
     (when (and (eq notification :layout-changed) (null elements))
       (tell-tree app thing)))
    (t (case notification
         ((:moved :resized)
          (event app thing "Object" "BoundsChanged" "" 0 0 (list :variant "(iiii)" (extents thing 1))))
         (:value-changed (tell-value app thing))
         (:selection-changed
          (event app thing "Object" "SelectionChanged" "")
          (let ((chosen (first (selected-children thing))))
            (when chosen
              (state-changed app (element chosen) "selected" t))))
         (:expanded-changed
          (state-changed app thing "expanded"
                         (eq (screen-reader:item-expanded (object-item thing)) :expanded)))
         (:focused-changed
          (let* ((frame (object-frame thing))
                 (old (frame-focus frame)))
            (when (and old (gethash (object-path old) (application-objects app)))
              (state-changed app old "focused" nil))
            (setf (frame-focus frame) thing)
            (state-changed app thing "focused" t)))))))

;;; --- a window's bridge ---

(defun register (app object)
  (setf (gethash (object-path object) (application-objects app)) object))

(defun make-bridge (app &key title size tree press secondary-press type-text)
  "A bridge that makes the items of a window called TITLE objects of APP. SIZE returns the window's
width and height in points; TREE its semantic tree; PRESS and SECONDARY-PRESS press at a point of it,
and TYPE-TEXT puts a string in the field there (they are called on the windows' thread, and post what
they do)."
  (let* ((frame (%make-frame (or title "") size))
         (object (make-object (next-path app) frame nil))
         (bridge (screen-reader:make-bridge
                  :target frame :tree tree :press press :secondary-press secondary-press
                  :type-text type-text
                  :focus-of #'reading-focus
                  :make-element (lambda (item)
                                  (let ((object (make-object (next-path app) frame item)))
                                    (register app object)
                                    (setf (screen-reader:item-element item) object)))
                  :drop-element (lambda (item)
                                  (let ((object (element item)))
                                    (when object
                                      (remhash (object-path object) (application-objects app)))))
                  :assistive (lambda () (application-reading app)))))
    (setf (screen-reader:bridge-poster bridge) (lambda (thing notification &optional elements)
                                                 (post app thing notification elements))
          (screen-reader:bridge-announcer bridge) (lambda (target text)
                                                    (event app (frame-object target) "Object" "Announcement" ""
                                                           1 0 (list :variant "s" text)))
          (frame-object frame) object
          (frame-bridge frame) bridge)
    (register app object)
    (setf (application-frames app) (append (application-frames app) (list frame)))
    (event app :root "Object" "ChildrenChanged" "add" (1- (length (application-frames app))) 0
           (list :variant "(so)" (reference app object)))
    (event app object "Window" "Create" "" 0 0 (list :variant "s" (frame-title frame)))
    bridge))

(defun release-bridge (app bridge)
  "The window is being destroyed: its objects go."
  (let* ((frame (screen-reader:bridge-target bridge))
         (object (frame-object frame))
         (index (position frame (application-frames app))))
    (screen-reader:release-bridge bridge)
    (when index
      (event app object "Window" "Destroy" "" 0 0 (list :variant "s" (frame-title frame)))
      (setf (application-frames app) (remove frame (application-frames app)))
      (remhash (object-path object) (application-objects app))
      (event app :root "Object" "ChildrenChanged" "remove" index 0
             (list :variant "(so)" (reference app object))))))

(defun window-focus (app bridge focused)
  "BRIDGE's window has the keyboard (FOCUSED) or does not."
  (let ((frame (screen-reader:bridge-target bridge)))
    (unless (eq (and focused t) (frame-focused frame))
      (setf (frame-focused frame) (and focused t))
      (event app (frame-object frame) "Window" (if focused "Activate" "Deactivate") "" 0 0
             (list :variant "s" (frame-title frame)))
      (state-changed app (frame-object frame) "active" focused))))

;;; --- the application on the bus ---

(defun make-application (&key (name "almighty-bolt") emit)
  "An application on no bus, whose events go to EMIT: what the tests ask, as a client would."
  (%make-application name emit))

(defun application-buses (app)
  "The connections to wait on."
  (list (application-bus app) (application-session app)))

(defun status (session name)
  (first (dbus:call session "org.a11y.Bus" "/org/a11y/bus" "org.freedesktop.DBus.Properties" "Get"
                    "ss" (list "org.a11y.Status" name) :timeout 1)))

(defun bus-address (session)
  "Where the accessibility bus is. A sandbox (Flatpak) hands an app its own way there in
AT_SPI_BUS_ADDRESS, which GTK takes first, and does not let it ask org.a11y.Bus."
  (let ((given (sb-ext:posix-getenv "AT_SPI_BUS_ADDRESS")))
    (if (and given (plusp (length given)))
        given
        (first (dbus:call session "org.a11y.Bus" "/org/a11y/bus" "org.a11y.Bus" "GetAddress" "" '())))))

(defun open-application (&key (name "almighty-bolt"))
  "The application, registered on the accessibility bus; NIL where there is none, or where
NO_AT_BRIDGE is set to 1, as GTK's apps take it."
  (unless (equal (sb-ext:posix-getenv "NO_AT_BRIDGE") "1")
    (let ((session nil)
          (bus nil))
      (handler-case
          (progn
            (setf session (dbus:open-session-bus)
                  bus (dbus:open-bus (bus-address session)))
            (let ((app (%make-application name nil)))
              (setf (application-emit app)
                    (lambda (path interface member detail first second any)
                      (when (dbus:bus-connected-p bus)
                        (dbus:emit bus path interface member "siiva{sv}" (list detail first second any '()))))
                    (application-bus app) bus
                    (application-session app) session
                    (application-bus-name app) (dbus:bus-name bus))
              (dbus:serve bus (lambda (message)
                                (answer app (dbus:message-path message) (dbus:message-interface message)
                                        (dbus:message-member message) (dbus:message-arguments message))))
              ;; The registry may ask things of the application before it answers.
              (setf (application-parent app)
                    (first (dbus:call bus "org.a11y.atspi.Registry" *root* "org.a11y.atspi.Socket" "Embed"
                                      "(so)" (list (list (application-bus-name app) *root*)))))
              (setf (application-reading app) (ignore-errors (status session "ScreenReaderEnabled")))
              (dbus:add-match session (concatenate 'string "type='signal',path='/org/a11y/bus',"
                                                   "interface='org.freedesktop.DBus.Properties',"
                                                   "member='PropertiesChanged'"))
              (dbus:on-signal session "org.freedesktop.DBus.Properties" "PropertiesChanged"
                              (lambda (message)
                                (let ((change (assoc "ScreenReaderEnabled"
                                                     (second (dbus:message-arguments message))
                                                     :test #'equal)))
                                  (when change
                                    (setf (application-reading app) (cdr change))))))
              app))
        (dbus:dbus-error ()
          (dbus:close-bus bus)
          (dbus:close-bus session)
          nil)))))

(defun close-application (app)
  (when app
    (let ((bus (application-bus app)))
      (when (and bus (dbus:bus-connected-p bus))
        (handler-case
            (dbus:call bus "org.a11y.atspi.Registry" *root* "org.a11y.atspi.Socket" "Unembed"
                       "(so)" (list (list (application-bus-name app) *root*)) :timeout 1)
          (dbus:dbus-error ()))))
    (dbus:close-bus (application-bus app))
    (dbus:close-bus (application-session app))))
