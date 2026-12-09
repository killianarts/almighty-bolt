(defpackage #:almighty-bolt/platform/macos/accessibility
  (:use #:cl)
  (:local-nicknames (#:objc #:almighty-bolt/platform/macos/objc)
                    (#:screen-reader #:almighty-bolt/screen-reader))
  (:export #:make-bridge
           #:bridge-children
           #:bridge-hit-test
           #:bridge-focused-element))

(in-package #:almighty-bolt/platform/macos/accessibility)

;;; What VoiceOver reads: the items of src/screen-reader.lisp, made visible to NSAccessibility as
;;; elements that the view hands out as its children. The elements are the objects of a class made at
;;; run time, which read what they say from their item when they are asked.
;;;
;;; Everything here runs on the main thread, as the frames do: AppKit asks there, and so do the
;;; frames that change what the items say.

;;; --- the elements ---

(defvar *element-slot-offset* 0
  "Offset of the instance variable that holds an element's index.")

(defun item-of (object)
  "The item that the element OBJECT says things for, or NIL if it was taken away."
  (objc:registered-object (objc:instance-slot object *element-slot-offset*)))

(defmacro define-item-callback (name result-type default &body body)
  "A callback of an element: BODY runs with ITEM bound to its item, and DEFAULT is what a taken-away
element (that a client still holds) answers."
  `(objc:define-callback ,name ,result-type
       ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
     (let ((item (item-of self)))
       (if item
           (progn ,@body)
           ,default))))

(defun autoreleased-string (string)
  (objc:msg-send :id (objc:objc-class "NSString") "stringWithUTF8String:" (:c-string string)))

(defun role-constant (role)
  (ecase role
    (:static-text (objc:foreign-constant "NSAccessibilityStaticTextRole"))
    (:button (objc:foreign-constant "NSAccessibilityButtonRole"))
    (:text-field (objc:foreign-constant "NSAccessibilityTextFieldRole"))
    (:combo-box (objc:foreign-constant "NSAccessibilityComboBoxRole"))
    (:text-area (objc:foreign-constant "NSAccessibilityTextAreaRole"))
    (:checkbox (objc:foreign-constant "NSAccessibilityCheckBoxRole"))
    (:busy-indicator (objc:foreign-constant "NSAccessibilityBusyIndicatorRole"))
    (:pop-up-button (objc:foreign-constant "NSAccessibilityPopUpButtonRole"))
    (:menu-button (objc:foreign-constant "NSAccessibilityMenuButtonRole"))
    (:menu-item (objc:foreign-constant "NSAccessibilityMenuItemRole"))
    (:progress-bar (objc:foreign-constant "NSAccessibilityProgressIndicatorRole"))
    (:image (objc:foreign-constant "NSAccessibilityImageRole"))
    (:slider (objc:foreign-constant "NSAccessibilitySliderRole"))
    (:radio-group (objc:foreign-constant "NSAccessibilityRadioGroupRole"))
    (:tab-group (objc:foreign-constant "NSAccessibilityTabGroupRole"))
    (:radio-button (objc:foreign-constant "NSAccessibilityRadioButtonRole"))
    (:list (objc:foreign-constant "NSAccessibilityListRole"))
    (:outline (objc:foreign-constant "NSAccessibilityOutlineRole"))
    (:row (objc:foreign-constant "NSAccessibilityRowRole"))
    (:splitter (objc:foreign-constant "NSAccessibilitySplitterRole"))
    (:group (objc:foreign-constant "NSAccessibilityGroupRole"))))

(defun object-for (thing)
  "An Objective-C object for THING, a string or a number, or zero for NIL."
  (typecase thing
    (string (autoreleased-string thing))
    (real (objc:msg-send :id (objc:objc-class "NSNumber") "numberWithDouble:"
                         (:double (float thing 1d0))))
    (t 0)))

(define-item-callback element-role sb-alien:unsigned-long 0
  (role-constant (screen-reader:item-role item)))

(define-item-callback element-label sb-alien:unsigned-long 0
  (object-for (screen-reader:item-label item)))

(define-item-callback element-help sb-alien:unsigned-long 0
  (object-for (screen-reader:item-help item)))

(define-item-callback element-value sb-alien:unsigned-long 0
  (object-for (screen-reader:item-value item)))

(define-item-callback element-identifier sb-alien:unsigned-long 0
  (object-for (screen-reader:item-identifier item)))

(define-item-callback element-enabled sb-alien:unsigned-char 0
  (if (screen-reader:item-enabled item) 1 0))

(define-item-callback element-focused sb-alien:unsigned-char 0
  (if (screen-reader:item-focused item) 1 0))

(define-item-callback element-parent sb-alien:unsigned-long 0
  (let ((parent (screen-reader:item-parent item)))
    (if parent
        (screen-reader:item-element parent)
        (screen-reader:bridge-target (screen-reader:item-bridge item)))))

(defvar *frame-result* nil
  "Where the method that returns an NSRect puts it: a callback returns a structure by value, and
this is a place for it that is not allocated again for each call.")

(objc:define-startup accessibility-frame-result
  (setf *frame-result* (sb-alien:make-alien (sb-alien:struct almighty-bolt/platform/macos/objc::cg-rect))))

(defun frame-result (x y width height)
  (let ((origin (sb-alien:slot *frame-result* 'almighty-bolt/platform/macos/objc::origin))
        (size (sb-alien:slot *frame-result* 'almighty-bolt/platform/macos/objc::size)))
    (setf (sb-alien:slot origin 'almighty-bolt/platform/macos/objc::x) x
          (sb-alien:slot origin 'almighty-bolt/platform/macos/objc::y) y
          (sb-alien:slot size 'almighty-bolt/platform/macos/objc::width) width
          (sb-alien:slot size 'almighty-bolt/platform/macos/objc::height) height))
  (sb-alien:deref *frame-result*))

(sb-alien:define-alien-callable element-frame
    (sb-alien:struct almighty-bolt/platform/macos/objc::cg-rect)
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long))
  cmd
  (handler-case
      (let ((item (item-of self)))
        (if item
            (multiple-value-bind (x y width height) (screen-reader:screen-rect item)
              (frame-result x y width height))
            (frame-result 0d0 0d0 0d0 0d0)))
    (error (condition)
      (format *error-output* "~&Error in the callback element-frame: ~a~%" condition)
      (frame-result 0d0 0d0 0d0 0d0))))

(define-item-callback element-press sb-alien:unsigned-char 0
  (if (screen-reader:press-item item) 1 0))

(define-item-callback element-show-menu sb-alien:unsigned-char 0
  (if (screen-reader:show-item-menu item) 1 0))

(define-item-callback element-increment sb-alien:unsigned-char 0
  (if (screen-reader:nudge-item item 1) 1 0))

(define-item-callback element-decrement sb-alien:unsigned-char 0
  (if (screen-reader:nudge-item item -1) 1 0))

(define-item-callback element-children sb-alien:unsigned-long 0
  (if (screen-reader:item-children item)
      (elements-array (screen-reader:item-children item))
      0))

(define-item-callback element-selected-children sb-alien:unsigned-long 0
  (if (screen-reader:item-children item)
      (elements-array (remove-if-not #'screen-reader:item-selected (screen-reader:item-children item)))
      0))

(define-item-callback element-selected sb-alien:unsigned-char 0
  (if (screen-reader:item-selected item) 1 0))

(define-item-callback element-minimum sb-alien:unsigned-long 0
  (object-for (screen-reader:item-minimum item)))

(define-item-callback element-maximum sb-alien:unsigned-long 0
  (object-for (screen-reader:item-maximum item)))

(objc:define-callback element-set-focused sb-alien:void
    ((self sb-alien:unsigned-long) (cmd sb-alien:unsigned-long) (flag sb-alien:unsigned-char))
  ;; A screen reader that is asked to follow the keyboard, or to type into a field, asks for the focus
  ;; of a field. A press on it is what gives a field the keyboard here. Other things do not need it.
  (let ((item (item-of self)))
    (when (and item (/= flag 0) (not (screen-reader:item-focused item))
               (member (screen-reader:item-role item) '(:text-field :combo-box :text-area)))
      (screen-reader:press-item item))))

(objc:define-runtime-class *element-class* "AlmightyBoltAccessibilityElement" "NSAccessibilityElement"
  :ivars '(("lispSlot" 8 3 "Q"))
  :methods '(("accessibilityRole" "@@:" element-role)
             ("accessibilityLabel" "@@:" element-label)
             ("accessibilityHelp" "@@:" element-help)
             ("accessibilityValue" "@@:" element-value)
             ("accessibilityIdentifier" "@@:" element-identifier)
             ("isAccessibilityEnabled" "B@:" element-enabled)
             ("isAccessibilityFocused" "B@:" element-focused)
             ("setAccessibilityFocused:" "v@:B" element-set-focused)
             ("accessibilityParent" "@@:" element-parent)
             ("accessibilityChildren" "@@:" element-children)
             ("accessibilitySelectedChildren" "@@:" element-selected-children)
             ("isAccessibilitySelected" "B@:" element-selected)
             ("accessibilityMinValue" "@@:" element-minimum)
             ("accessibilityMaxValue" "@@:" element-maximum)
             ("accessibilityFrame" "{CGRect={CGPoint=dd}{CGSize=dd}}@:" element-frame)))

;;; AppKit offers an action to a client when the class has the method that does it, so a thing that
;;; can be pressed is of another class, and a label does not offer to be pressed.
(objc:define-runtime-class *pressable-class* "AlmightyBoltAccessibilityPressable"
  "AlmightyBoltAccessibilityElement"
  :methods '(("accessibilityPerformPress" "B@:" element-press)))

;;; A thing that is pressed and has a menu (a tab of a dock) offers to show the menu too.
(objc:define-runtime-class *menu-pressable-class* "AlmightyBoltAccessibilityMenuPressable"
  "AlmightyBoltAccessibilityPressable"
  :methods '(("accessibilityPerformShowMenu" "B@:" element-show-menu)))

;;; A slider is adjusted, up and down, and is not pressed.
(objc:define-runtime-class *adjustable-class* "AlmightyBoltAccessibilityAdjustable"
  "AlmightyBoltAccessibilityElement"
  :methods '(("accessibilityPerformIncrement" "B@:" element-increment)
             ("accessibilityPerformDecrement" "B@:" element-decrement)))

(objc:define-startup accessibility-slot-offset
  (setf *element-slot-offset* (objc:ivar-offset *element-class* "lispSlot")))

(defun make-element (item)
  "Make the element for ITEM, and remember the item for it."
  (let* ((class (case (screen-reader:item-role item)
                  ((:button :checkbox :radio-button :row :pop-up-button :menu-button
                    :menu-item)
                   (if (screen-reader:item-menu item) *menu-pressable-class* *pressable-class*))
                  (:slider *adjustable-class*)
                  (t *element-class*)))
         (element (objc:msg-send :id (objc:msg-send :id class "alloc") "init")))
    (setf (screen-reader:item-element item) element
          (screen-reader:item-handle item) (objc:register-object item)
          (objc:instance-slot element *element-slot-offset*) (screen-reader:item-handle item))
    element))

(defun drop-item (item)
  "Take ITEM away: its element, which a client may still hold, answers with nothing from now on."
  (setf (objc:instance-slot (screen-reader:item-element item) *element-slot-offset*) 0)
  (objc:unregister-object (screen-reader:item-handle item))
  (objc:release (screen-reader:item-element item)))

;;; --- what the view answers ---

(defun make-bridge (&key (view 0) (tree (lambda () nil)) (press (lambda (x y) (declare (ignore x y)) nil))
                         secondary-press convert)
  "A bridge that makes the items of the window of VIEW, an NSView, VoiceOver's elements. TREE, PRESS,
SECONDARY-PRESS and CONVERT are as SCREEN-READER:MAKE-BRIDGE takes them; CONVERT gives Cocoa's
rectangle on the screen, from the bottom left."
  (screen-reader:make-bridge :target view :tree tree :press press :secondary-press secondary-press
                             :convert convert
                             :make-element #'make-element :drop-element #'drop-item
                             :assistive #'assistive-client-p :poster #'post :announcer #'speak))

(defun elements-array (items)
  (let ((array (objc:msg-send :id (objc:objc-class "NSMutableArray") "array")))
    (dolist (item items array)
      (objc:msg-send :void array "addObject:" (:id (screen-reader:item-element item))))))

(defun bridge-children (bridge)
  "An NSArray of the elements that are not inside another: the view's accessibility children."
  (setf (screen-reader:bridge-watched bridge) t)
  (screen-reader:ensure-fresh bridge)
  (elements-array (screen-reader:bridge-roots bridge)))

(defun bridge-hit-test (bridge x y)
  "The element under the point X, Y on the screen (Cocoa's, from the bottom left), the one that is
deepest and drawn last, or zero if there is none."
  (let ((item (screen-reader:item-at bridge x y)))
    (if item (screen-reader:item-element item) 0)))

(defun bridge-focused-element (bridge)
  "The element that has the keyboard, or zero if none does."
  (setf (screen-reader:bridge-watched bridge) t)
  (screen-reader:ensure-fresh bridge)
  (let ((item (screen-reader:focused-item bridge)))
    (if item (screen-reader:item-element item) 0)))

;;; --- telling the system what changed ---

(defun post (element notification &optional elements)
  "Tell the system that NOTIFICATION happened to ELEMENT (zero is no element, and is not told). With
ELEMENTS, a list of elements, a layout change is told of the window of ELEMENT, a view, and names them:
it is what makes VoiceOver draw its cursor again where the thing it is on has gone."
  ;; VoiceOver hears a pop-up open from its menu, whose rows come as things that came; an opening or
  ;; closing is not told on its own (it has no constant).
  (unless (or (zerop element) (null (notification-constant notification)))
    (if elements
        (relayout element elements)
        (sb-alien:alien-funcall
         (sb-alien:extern-alien "NSAccessibilityPostNotification"
                                (function sb-alien:void sb-alien:unsigned-long sb-alien:unsigned-long))
         element
         (notification-constant notification)))))

(defun relayout (view elements)
  (let* ((window (objc:msg-send :id view "window"))
         (target (if (zerop window) view window))
         (array (objc:msg-send :id (objc:objc-class "NSMutableArray") "array"))
         (information (objc:msg-send :id (objc:objc-class "NSMutableDictionary") "dictionary")))
    (dolist (element elements)
      (objc:msg-send :void array "addObject:" (:id element)))
    (objc:msg-send :void information "setObject:forKey:"
                   (:id array) (:id (objc:foreign-constant "NSAccessibilityUIElementsKey")))
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "NSAccessibilityPostNotificationWithUserInfo"
                            (function sb-alien:void sb-alien:unsigned-long
                                      sb-alien:unsigned-long sb-alien:unsigned-long))
     target (notification-constant :layout-changed) information)))

(defun notification-constant (notification)
  (ecase notification
       (:layout-changed (objc:foreign-constant "NSAccessibilityLayoutChangedNotification"))
       (:value-changed (objc:foreign-constant "NSAccessibilityValueChangedNotification"))
       (:moved (objc:foreign-constant "NSAccessibilityMovedNotification"))
       (:resized (objc:foreign-constant "NSAccessibilityResizedNotification"))
       (:selection-changed
        (objc:foreign-constant "NSAccessibilitySelectedChildrenChangedNotification"))
       (:focused-changed
        (objc:foreign-constant "NSAccessibilityFocusedUIElementChangedNotification"))
       (:expanded-changed nil)))

(defun speak (view text)
  "Have a screen reader read TEXT out now, though its cursor is on something else: an announcement,
told through the window of VIEW."
  (let* ((window (if (zerop view) 0 (objc:msg-send :id view "window")))
         (target (if (zerop window) view window)))
    (unless (or (zerop target) (zerop (length text)))
      ;; Not DICTIONARYWITHOBJECTSANDKEYS:, which takes any number of arguments and so cannot be sent
      ;; as a fixed number of them.
      (let ((information (objc:msg-send :id (objc:objc-class "NSMutableDictionary") "dictionary")))
        (objc:msg-send :void information "setObject:forKey:"
                       (:id (autoreleased-string text))
                       (:id (objc:foreign-constant "NSAccessibilityAnnouncementKey")))
        (objc:msg-send :void information "setObject:forKey:"
                       (:id (objc:msg-send :id (objc:objc-class "NSNumber") "numberWithInteger:" (:long 50)))
                       (:id (objc:foreign-constant "NSAccessibilityPriorityKey")))
        (sb-alien:alien-funcall
         (sb-alien:extern-alien "NSAccessibilityPostNotificationWithUserInfo"
                                (function sb-alien:void sb-alien:unsigned-long
                                          sb-alien:unsigned-long sb-alien:unsigned-long))
         target
         (objc:foreign-constant "NSAccessibilityAnnouncementRequestedNotification")
         information)))))

(defun assistive-client-p ()
  "True if VoiceOver or Switch Control is running: the ones that follow changes as they happen and
need to be told."
  (let ((workspace (objc:msg-send :id (objc:objc-class "NSWorkspace") "sharedWorkspace")))
    (or (objc:msg-send :bool workspace "isVoiceOverEnabled")
        (objc:msg-send :bool workspace "isSwitchControlEnabled"))))

