(defpackage #:almighty-bolt/platform/windows/uia
  (:use #:cl)
  (:local-nicknames (#:win32 #:almighty-bolt/platform/windows/win32)
                    (#:com #:almighty-bolt/platform/windows/com)
                    (#:screen-reader #:almighty-bolt/screen-reader))
  (:export #:make-bridge
           #:answer-get-object
           #:root-element
           #:release-bridge))

(in-package #:almighty-bolt/platform/windows/uia)

;;; What Narrator reads: the items of src/screen-reader.lisp, made visible to UI Automation as
;;; providers, COM objects written here. The window's procedure answers UI Automation's WM_GETOBJECT
;;; with the provider of the window, the root of a fragment whose elements are the items; UI
;;; Automation asks it for the window's name and place through the provider Windows has for the window
;;; itself (the host provider), and walks the items through Navigate.
;;;
;;; The providers say that they are to be called on the thread that made the window
;;; (ProviderOptions_UseComThreading): a probe found every call, from a client in another process,
;;; coming there then, and on UI Automation's own threads otherwise. So the items are read as the Mac's
;;; are, on the windows' thread, with no copy of them and no lock. What a provider does (Invoke, Toggle,
;;; Select) is a press posted to that thread, so that the call returns at once, as UI Automation asks of
;;; it.
;;;
;;; A provider is one block of foreign memory: a pointer to a table of methods for each interface it
;;; has, in slots one after the other, and then its number, by which it is found in *PROVIDERS*. A
;;; method is called with the address of its interface's slot, so the block is that less the slot's
;;; offset. COM counts the references to it; the bridge holds one while its item is there, and the
;;; block is freed when the item has gone and no client holds it.

(cffi:define-foreign-library uiautomationcore (:windows "uiautomationcore.dll"))
(cffi:use-foreign-library uiautomationcore)
(cffi:define-foreign-library oleaut32 (:windows "oleaut32.dll"))
(cffi:use-foreign-library oleaut32)

;;; --- numbers from the headers (uiautomationcore.h, uiautomationclient.h, uiautomationcoreapi.h) ---

;;; An HRESULT is written in the headers as 32 bits, and returned as the signed number they are.
(defconstant +s-ok+ 0)
(defconstant +e-nointerface+ (- #x80004002 #x100000000))
(defconstant +e-fail+ (- #x80004005 #x100000000))
(defconstant +element-not-enabled+ (- #x80040200 #x100000000) "UIA_E_ELEMENTNOTENABLED.")
(defconstant +element-not-available+ (- #x80040201 #x100000000) "UIA_E_ELEMENTNOTAVAILABLE.")
(defconstant +invalid-operation+ (- #x80131509 #x100000000) "UIA_E_INVALIDOPERATION.")

(defconstant +root-object-id+ -25 "UiaRootObjectId: what WM_GETOBJECT asks for UI Automation's sake.")
(defconstant +append-runtime-id+ 3 "UiaAppendRuntimeId.")
(defconstant +provider-options+ #x22
  "ProviderOptions_ServerSideProvider (2) | ProviderOptions_UseComThreading (#x20). With 1, which is
ClientSideProvider, every property and action worked, but UI Automation took the providers for a
client's proxies and delivered none of their events.")

;;; The interfaces a provider has, in the order of their slots.
(defconstant +simple+ 0)
(defconstant +fragment+ 1)
(defconstant +fragment-root+ 2)
(defconstant +invoke+ 3)
(defconstant +toggle+ 4)
(defconstant +selection-item+ 5)
(defconstant +value+ 6)
(defconstant +range-value+ 7)
(defconstant +expand-collapse+ 8)
(defconstant +id-slot+ 9 "The slot after the interfaces' tables, which holds the provider's number.")

(defun guid-octets (data1 data2 data3 &rest data4)
  "A GUID's sixteen bytes, as DEFINE_GUID writes it."
  (let ((octets (make-array 16 :element-type '(unsigned-byte 8))))
    (dotimes (i 4) (setf (aref octets i) (ldb (byte 8 (* 8 i)) data1)))
    (dotimes (i 2) (setf (aref octets (+ 4 i)) (ldb (byte 8 (* 8 i)) data2)))
    (dotimes (i 2) (setf (aref octets (+ 6 i)) (ldb (byte 8 (* 8 i)) data3)))
    (loop :for octet :in data4
          :for i :from 8
          :do (setf (aref octets i) octet))
    octets))

(defparameter *simple-2* (guid-octets #xa0a839a9 #x8da1 #x4a82 #x80 #x6a #x8e #x0d #x44 #xe7 #x9f #x56)
  "IRawElementProviderSimple2's id.")

(defparameter *interface-ids*
  ;; Each interface's id, and the slot it is in; IUnknown is the block itself.
  (list (cons (guid-octets 0 0 0 #xc0 0 0 0 0 0 0 #x46) +simple+)
        (cons (guid-octets #xd6dd68d1 #x86fd #x4332 #x86 #x66 #x9a #xbe #xde #xa2 #xd2 #x4c) +simple+)
        (cons (guid-octets #xf7063da8 #x8359 #x439c #x92 #x97 #xbb #xc5 #x29 #x9a #x7d #x87) +fragment+)
        (cons (guid-octets #x620ce2a5 #xab8f #x40a9 #x86 #xcb #xde #x3c #x75 #x59 #x9b #x58) +fragment-root+)
        (cons (guid-octets #x54fcb24b #xe18e #x47a2 #xb4 #xd3 #xec #xcb #xe7 #x75 #x99 #xa2) +invoke+)
        (cons (guid-octets #x56d00bd0 #xc4f4 #x433c #xa8 #x36 #x1a #x52 #xa5 #x7e #x08 #x92) +toggle+)
        (cons (guid-octets #x2acad808 #xb2d4 #x452d #xa4 #x07 #x91 #xff #x1a #xd1 #x67 #xb2) +selection-item+)
        (cons (guid-octets #xc7935180 #x6fb3 #x4201 #xb1 #x74 #x7d #xf7 #x3a #xdb #xf6 #x4a) +value+)
        (cons (guid-octets #x36dc7aef #x33e6 #x4691 #xaf #xe1 #x2b #xe7 #x27 #x4b #x3d #x33) +range-value+)
        (cons (guid-octets #xd847d3a5 #xcab0 #x4a98 #x8c #x32 #xec #xb4 #x5c #x59 #xad #x24) +expand-collapse+)
        ;; IRawElementProviderSimple2, whose table is the first's with ShowContextMenu after it: given
        ;; only for a thing with a menu (see QUERY-INTERFACE).
        (cons *simple-2* +simple+)))

(defparameter *patterns*
  ;; UI Automation's number for each control pattern a provider may have, and its interface's slot.
  (list (cons 10000 +invoke+) (cons 10015 +toggle+) (cons 10010 +selection-item+)
        (cons 10002 +value+) (cons 10003 +range-value+) (cons 10005 +expand-collapse+)))

;;; --- the providers ---

(defstruct (provider (:constructor make-provider (bridge item pointer id)))
  bridge
  ;; The item it says things for, or NIL for the root, the window.
  item
  pointer
  id
  ;; The references COM counts; the bridge's is one of them while the provider is in use.
  (references 1)
  ;; True once its item (or for the root, its window) is gone: it answers that it is not there.
  (gone nil))

(defvar *providers* (make-hash-table) "The providers by their numbers.")
(defvar *next-id* 0)
(defvar *lock* (sb-thread:make-mutex :name "UI Automation providers")
  "Held while a count of references changes: a client in another thread may let go of a provider.")
(defvar *roots* (make-hash-table :test 'eq :weakness :key) "Each bridge's root provider, once made.")
(defvar *method-tables* nil "The tables of methods, one for each interface, made once.")

(defun base (this slot)
  "The provider's block, from THIS, the address of its SLOT."
  (cffi:inc-pointer this (- (* 8 slot))))

(defun provider-at (block)
  (gethash (cffi:mem-aref block :uint64 +id-slot+) *providers*))

(defun add-reference (provider)
  (sb-thread:with-mutex (*lock*)
    (incf (provider-references provider))))

(defun release-reference (provider)
  "Let go of one reference to PROVIDER, and free it when none is left."
  (sb-thread:with-mutex (*lock*)
    (let ((left (decf (provider-references provider))))
      (when (zerop left)
        (remhash (provider-id provider) *providers*)
        (cffi:foreign-free (provider-pointer provider))
        (setf (provider-pointer provider) nil))
      (max left 0))))

(defun interface-pointer (provider slot)
  (cffi:inc-pointer (provider-pointer provider) (* 8 slot)))

(defun hand-out (provider out &optional (slot +simple+))
  "Write PROVIDER's interface in SLOT to OUT, a reference the caller now holds; null for NIL. The slot
is the interface the method returns: UI Automation calls the methods of the one it asked for on what
it is given, without asking for it again (a fragment's root given as its IRawElementProviderSimple
had its GetFocus called as GetPatternProvider)."
  (setf (cffi:mem-ref out :pointer)
        (if provider
            (progn (add-reference provider)
                   (interface-pointer provider slot))
            (cffi:null-pointer)))
  +s-ok+)

(defun make-provider-for (bridge item)
  (let ((block (cffi:foreign-alloc :pointer :count (1+ +id-slot+)))
        (id (sb-thread:with-mutex (*lock*) (incf *next-id*))))
    (dotimes (slot +id-slot+)
      (setf (cffi:mem-aref block :pointer slot) (svref (method-tables) slot)))
    (setf (cffi:mem-aref block :uint64 +id-slot+) id)
    (let ((provider (make-provider bridge item block id)))
      (sb-thread:with-mutex (*lock*)
        (setf (gethash id *providers*) provider))
      provider)))

(defun item-provider (item)
  (screen-reader:item-element item))

(defun root-provider (bridge)
  "The provider of BRIDGE's window, made the first time it is asked for."
  (or (gethash bridge *roots*)
      (setf (gethash bridge *roots*) (make-provider-for bridge nil))))

(defun make-element (item)
  (let ((provider (make-provider-for (screen-reader:item-bridge item) item)))
    (setf (screen-reader:item-element item) provider
          (screen-reader:item-handle item) (provider-id provider))))

(defun drop-element (item)
  "ITEM is gone: its provider answers that it is not there, and is freed when no client holds it."
  (let ((provider (item-provider item)))
    (when (and provider (not (provider-gone provider)))
      (setf (provider-gone provider) t)
      (release-reference provider))))

;;; --- what a provider answers ---

(defun report (condition what)
  (let ((*print-pretty* nil))
    (format *error-output* "~&Error in the UI Automation method ~a: ~a~%" what condition))
  (finish-output *error-output*))

(defun live-p (provider)
  "True if PROVIDER's item is still there (the bridge drops every item it takes away, which marks its
provider gone) and its window is open."
  (and provider
       (not (provider-gone provider))
       (not (screen-reader:bridge-closed (provider-bridge provider)))))

(defmacro define-method (name slot (&rest arguments) &body body)
  "A method of the interface in SLOT: BODY runs with PROVIDER bound to the provider, ITEM to its item
(NIL for the root) and BRIDGE to its bridge, and returns the HRESULT (NIL for S_OK). A provider whose
item is gone answers UIA_E_ELEMENTNOTAVAILABLE; a Lisp error is reported and answers E_FAIL, and does
not unwind through COM's frames."
  `(cffi:defcallback ,name :int32 ((this :pointer) ,@arguments)
     (handler-case
         (let ((provider (provider-at (base this ,slot))))
           (if (live-p provider)
               (let ((item (provider-item provider))
                     (bridge (provider-bridge provider)))
                 (declare (ignorable item bridge))
                 (or (progn ,@body) +s-ok+))
               +element-not-available+))
       (error (condition)
         (report condition ',name)
         +e-fail+))))

(defmacro define-unknown (slot)
  "IUnknown's three methods for the interface in SLOT."
  (flet ((name (what) (intern (format nil "~a-~d" what slot))))
    `(progn
       (cffi:defcallback ,(name "QUERY-INTERFACE") :int32 ((this :pointer) (iid :pointer) (out :pointer))
         (query-interface (base this ,slot) iid out))
       (cffi:defcallback ,(name "ADD-REFERENCE") :uint32 ((this :pointer))
         (let ((provider (provider-at (base this ,slot))))
           (if provider (add-reference provider) 1)))
       (cffi:defcallback ,(name "RELEASE") :uint32 ((this :pointer))
         (let ((provider (provider-at (base this ,slot))))
           (if provider (release-reference provider) 0))))))

(defun iid-is-p (iid octets)
  "True if the interface id at IID is OCTETS, comparing all sixteen bytes."
  (dotimes (i 16 t)
    (unless (= (cffi:mem-aref iid :uint8 i) (aref octets i))
      (return nil))))

(defun iid-slot (iid)
  "The slot of the interface whose id is at IID, or NIL."
  (cdr (find-if (lambda (entry) (iid-is-p iid (car entry))) *interface-ids*)))

(defun has-interface-p (provider slot &optional iid)
  (let ((item (provider-item provider)))
    (cond ((and iid (iid-is-p iid *simple-2*))
           ;; ShowContextMenu is for a thing a secondary press opens a menu on; a client asks the
           ;; others for their menu as a person would (Shift-F10).
           (and item (screen-reader:item-menu item)))
          ((member slot (list +simple+ +fragment+)) t)
          ((= slot +fragment-root+) (null item))
          (item (pattern-p item slot)))))

(defun query-interface (block iid out)
  (setf (cffi:mem-ref out :pointer) (cffi:null-pointer))
  (handler-case
      (let ((provider (provider-at block))
            (slot (iid-slot iid)))
        (if (and provider slot (has-interface-p provider slot iid))
            (hand-out provider out slot)
            +e-nointerface+))
    (error (condition)
      (report condition 'query-interface)
      +e-nointerface+)))

(define-unknown 0)
(define-unknown 1)
(define-unknown 2)
(define-unknown 3)
(define-unknown 4)
(define-unknown 5)
(define-unknown 6)
(define-unknown 7)
(define-unknown 8)

;;; What an item is to UI Automation.

(defun pattern-p (item slot)
  "True if ITEM has the control pattern whose interface is in SLOT."
  (let ((role (screen-reader:item-role item)))
    (cond ((= slot +invoke+) (member role '(:button :menu-item :menu-button :pop-up-button)))
          ((= slot +toggle+) (eq role :checkbox))
          ((= slot +selection-item+) (member role '(:radio-button :row)))
          ((= slot +value+) (member role '(:text-field :combo-box :text-area :pop-up-button :splitter)))
          ((= slot +range-value+) (member role '(:slider :progress-bar)))
          ((= slot +expand-collapse+) (member role '(:pop-up-button :menu-button))))))

(defun text-role-p (item)
  (member (screen-reader:item-role item) '(:text-field :combo-box :text-area)))

(defun control-type (item)
  "UI Automation's control type for ITEM (UIA_ButtonControlTypeId and the rest)."
  (let ((parent (screen-reader:item-parent item)))
    (ecase (screen-reader:item-role item)
      (:static-text 50020)
      ((:button :menu-button) 50000)
      ((:text-field :text-area) 50004)
      ((:combo-box :pop-up-button) 50003)
      (:checkbox 50002)
      ((:busy-indicator :progress-bar) 50012)
      (:menu-item 50011)
      (:image 50006)
      (:slider 50015)
      (:splitter 50038)
      ((:radio-group :group) 50026)
      (:tab-group 50018)
      ;; An option of a tab bar is a tab.
      (:radio-button (if (and parent (eq (screen-reader:item-role parent) :tab-group)) 50019 50013))
      (:list 50008)
      (:outline 50023)
      ;; A row of a list is a list item; one of a tree view, a tree item.
      (:row (if (and parent (eq (screen-reader:item-role parent) :list)) 50007 50024)))))

(defun item-name (item)
  "What ITEM is called: a text by its words, anything else by its label."
  (let ((name (if (eq (screen-reader:item-role item) :static-text)
                  (screen-reader:item-value item)
                  (screen-reader:item-label item))))
    (and name (screen-reader:text-of name))))

(defun bstr (string)
  "A BSTR holding STRING, which whoever it is given to frees."
  (cffi:with-foreign-string (wide string :encoding :utf-16le)
    (cffi:foreign-funcall "SysAllocString" :pointer wide :pointer)))

(defun set-variant (variant value)
  "Write VALUE to VARIANT: a string, an integer, a real, T or :FALSE (a boolean), or NIL (empty, which
says the provider has nothing to say, so that UI Automation gives its default)."
  (dotimes (i 24) (setf (cffi:mem-aref variant :uint8 i) 0))
  (etypecase value
    (null)
    (string (setf (cffi:mem-ref variant :uint16 0) 8           ; VT_BSTR
                  (cffi:mem-ref variant :pointer 8) (bstr value)))
    (integer (setf (cffi:mem-ref variant :uint16 0) 3          ; VT_I4
                   (cffi:mem-ref variant :int32 8) value))
    (real (setf (cffi:mem-ref variant :uint16 0) 5             ; VT_R8
                (cffi:mem-ref variant :double 8) (float value 1d0)))
    ((member t :false) (setf (cffi:mem-ref variant :uint16 0) 11  ; VT_BOOL: true is -1
                             (cffi:mem-ref variant :int16 8) (if (eq value t) -1 0))))
  +s-ok+)

(defun boolean-value (flag)
  (if flag t :false))

(defun property (item id)
  "The value of the property ID of ITEM, as SET-VARIANT takes it."
  (case id
    (30003 (control-type item))                                         ; ControlType
    (30005 (item-name item))                                            ; Name
    (30008 (boolean-value (screen-reader:item-focused item)))           ; HasKeyboardFocus
    (30009 (boolean-value (text-role-p item)))                          ; IsKeyboardFocusable
    (30010 (boolean-value (screen-reader:item-enabled item)))           ; IsEnabled
    (30011 (screen-reader:item-identifier item))                        ; AutomationId
    (30013 (let ((help (screen-reader:item-help item)))                 ; HelpText
             (and help (screen-reader:text-of help))))
    (30022 :false)                                                      ; IsOffscreen
    (30024 "almighty-bolt")                                             ; FrameworkId
    ;; A text that is read out when it changes is a live region, which is polite.
    (30135 (and (screen-reader:item-live item) 1))))                    ; LiveSetting

;;; IRawElementProviderSimple

(define-method simple-provider-options +simple+ ((out :pointer))
  (setf (cffi:mem-ref out :int32) +provider-options+)
  nil)

(define-method simple-pattern-provider +simple+ ((pattern :int32) (out :pointer))
  (setf (cffi:mem-ref out :pointer) (cffi:null-pointer))
  (let ((slot (cdr (assoc pattern *patterns*))))
    (when (and slot item (pattern-p item slot))
      (hand-out provider out slot))))

(define-method simple-property-value +simple+ ((id :int32) (out :pointer))
  ;; The window's own (its name, its control type) come from the provider Windows has for it.
  (set-variant out (and item (property item id))))

(define-method simple-show-context-menu +simple+ ()
  ;; IRawElementProviderSimple2's: the menu opened by a secondary press where the thing is.
  (if (and item (screen-reader:show-item-menu item)) nil +element-not-enabled+))

(define-method simple-host-provider +simple+ ((out :pointer))
  (setf (cffi:mem-ref out :pointer) (cffi:null-pointer))
  (unless item
    (cffi:foreign-funcall "UiaHostProviderFromHwnd" :pointer (screen-reader:bridge-target bridge)
                                                    :pointer out :int32)))

;;; IRawElementProviderFragment

(defun children (provider)
  (let ((item (provider-item provider))
        (bridge (provider-bridge provider)))
    (if item
        (screen-reader:item-children item)
        (progn (screen-reader:ensure-fresh bridge)
               (screen-reader:bridge-roots bridge)))))

(defun parent-provider (item)
  (let ((parent (screen-reader:item-parent item)))
    (if parent
        (item-provider parent)
        (root-provider (screen-reader:item-bridge item)))))

(define-method fragment-navigate +fragment+ ((direction :int32) (out :pointer))
  (setf (cffi:mem-ref out :pointer) (cffi:null-pointer))
  (let ((found
          (case direction
            ;; NavigateDirection_Parent: the window's own parent is told by Windows's provider.
            (0 (and item (parent-provider item)))
            ;; NextSibling, PreviousSibling
            ((1 2) (when item
                     (let* ((siblings (children (parent-provider item)))
                            (siblings (if (= direction 1) siblings (reverse siblings)))
                            (next (second (member item siblings))))
                       (and next (item-provider next)))))
            ;; FirstChild, LastChild
            (3 (let ((first (first (children provider)))) (and first (item-provider first))))
            (4 (let ((last (car (last (children provider))))) (and last (item-provider last)))))))
    (hand-out found out +fragment+)))

(define-method fragment-runtime-id +fragment+ ((out :pointer))
  ;; The window's comes from Windows's provider; an item's is its number, which it keeps across
  ;; frames as the item does.
  (setf (cffi:mem-ref out :pointer) (cffi:null-pointer))
  (when item
    (let ((array (cffi:foreign-funcall "SafeArrayCreateVector" :uint16 3 :int32 0 :uint32 2 :pointer)))
      (cffi:with-foreign-objects ((index :int32) (value :int32))
        (loop :for i :from 0
              :for number :in (list +append-runtime-id+ (provider-id provider))
              :do (setf (cffi:mem-ref index :int32) i
                        (cffi:mem-ref value :int32) number)
                  (cffi:foreign-funcall "SafeArrayPutElement" :pointer array :pointer index
                                                              :pointer value :int32)))
      (setf (cffi:mem-ref out :pointer) array)))
  nil)

(define-method fragment-bounding-rectangle +fragment+ ((out :pointer))
  ;; A UiaRect: left, top, width and height, in pixels on the screen. The window's comes from Windows.
  (multiple-value-bind (left top width height)
      (if item (screen-reader:screen-rect item) (values 0 0 0 0))
    (loop :for value :in (list left top width height)
          :for i :from 0
          :do (setf (cffi:mem-aref out :double i) (float value 1d0))))
  nil)

(define-method fragment-embedded-roots +fragment+ ((out :pointer))
  (setf (cffi:mem-ref out :pointer) (cffi:null-pointer))
  nil)

(define-method fragment-set-focus +fragment+ ()
  ;; A press is what gives a field the keyboard here, as on the Mac; other things do not take it.
  (when (and item (text-role-p item) (not (screen-reader:item-focused item)))
    (screen-reader:press-item item))
  nil)

(define-method fragment-root +fragment+ ((out :pointer))
  (hand-out (root-provider bridge) out +fragment-root+))

;;; IRawElementProviderFragmentRoot (the window's)

(define-method root-element-at +fragment-root+ ((x :double) (y :double) (out :pointer))
  (let ((found (screen-reader:item-at bridge x y)))
    (hand-out (if found (item-provider found) provider) out +fragment+)))

(define-method root-focus +fragment-root+ ((out :pointer))
  (screen-reader:ensure-fresh bridge)
  (let ((focused (screen-reader:focused-item bridge)))
    (hand-out (and focused (item-provider focused)) out +fragment+)))

;;; The control patterns. What one does is done by a press where the item is, as a hand would.

(defun pressed (item)
  (if (screen-reader:press-item item) nil +element-not-enabled+))

(define-method invoke-invoke +invoke+ ()
  (pressed item))

(define-method toggle-toggle +toggle+ ()
  (pressed item))

(define-method toggle-state +toggle+ ((out :pointer))
  ;; ToggleState_On is 1, ToggleState_Off 0.
  (setf (cffi:mem-ref out :int32) (if (eql (screen-reader:item-value item) 1) 1 0))
  nil)

(define-method selection-item-select +selection-item+ ()
  (unless (screen-reader:item-selected item)
    (pressed item)))

(define-method selection-item-add +selection-item+ ()
  ;; One thing is chosen at a time, so adding it is choosing it.
  (unless (screen-reader:item-selected item)
    (pressed item)))

(define-method selection-item-remove +selection-item+ ()
  ;; What is chosen is let go of only by choosing another.
  (and (screen-reader:item-selected item) +invalid-operation+))

(define-method selection-item-selected +selection-item+ ((out :pointer))
  (setf (cffi:mem-ref out :int32) (if (screen-reader:item-selected item) 1 0))
  nil)

(define-method selection-item-container +selection-item+ ((out :pointer))
  (let ((parent (screen-reader:item-parent item)))
    (hand-out (and parent (item-provider parent)) out)))

(define-method value-set +value+ ((text :pointer))
  ;; What a person can type into: a click on it, the shortcut that selects all, and the text typed.
  (cond ((not (text-role-p item)) +invalid-operation+)
        ((not (screen-reader:type-into-item
               item (if (cffi:null-pointer-p text)
                        ""
                        (cffi:foreign-string-to-lisp text :encoding :utf-16le))))
         +element-not-enabled+)))

(define-method value-value +value+ ((out :pointer))
  (let ((value (screen-reader:item-value item)))
    (setf (cffi:mem-ref out :pointer) (bstr (if value (screen-reader:text-of value) ""))))
  nil)

(define-method value-read-only +value+ ((out :pointer))
  (setf (cffi:mem-ref out :int32) (if (text-role-p item) 0 1))
  nil)

(defun range (item)
  "The value, minimum and maximum of ITEM, a slider or a progress bar, as doubles."
  (flet ((number (value default) (if (realp value) (float value 1d0) default)))
    (values (number (screen-reader:item-value item) 0d0)
            (number (screen-reader:item-minimum item) 0d0)
            (number (screen-reader:item-maximum item) 1d0))))

(define-method range-set +range-value+ ((value :double))
  (cond ((not (eq (screen-reader:item-role item) :slider)) +invalid-operation+)
        ((not (screen-reader:item-enabled item)) +element-not-enabled+)
        (t (screen-reader:slide-item item value) nil)))

(defmacro define-range-getter (name (value minimum maximum) form)
  `(define-method ,name +range-value+ ((out :pointer))
     (multiple-value-bind (,value ,minimum ,maximum) (range item)
       (declare (ignorable ,value ,minimum ,maximum))
       (setf (cffi:mem-ref out :double) ,form))
     nil))

(define-range-getter range-value (value minimum maximum) value)
(define-range-getter range-maximum (value minimum maximum) maximum)
(define-range-getter range-minimum (value minimum maximum) minimum)
;; An arrow key moves a slider a twentieth of its range; Page Up and Page Down, a tenth.
(define-range-getter range-large-change (value minimum maximum) (/ (- maximum minimum) 10))
(define-range-getter range-small-change (value minimum maximum) (/ (- maximum minimum) 20))

(define-method expand-collapse-expand +expand-collapse+ ()
  (if (screen-reader:item-enabled item)
      (progn (screen-reader:expand-item item t) nil)
      +element-not-enabled+))

(define-method expand-collapse-collapse +expand-collapse+ ()
  (if (screen-reader:item-enabled item)
      (progn (screen-reader:expand-item item nil) nil)
      +element-not-enabled+))

(define-method expand-collapse-state +expand-collapse+ ((out :pointer))
  ;; ExpandCollapseState_Collapsed is 0, ExpandCollapseState_Expanded 1.
  (setf (cffi:mem-ref out :int32) (if (eq (screen-reader:item-expanded item) :expanded) 1 0))
  nil)

(define-method range-read-only +range-value+ ((out :pointer))
  (setf (cffi:mem-ref out :int32) (if (eq (screen-reader:item-role item) :slider) 0 1))
  nil)

;;; The tables, in each interface's order of methods (from uiautomationcore.h), IUnknown's first.

(defun method-tables ()
  (or *method-tables*
      (setf *method-tables*
            (flet ((table (slot &rest methods)
                     (let* ((package (symbol-package 'method-tables))
                            (names (append (list (intern (format nil "QUERY-INTERFACE-~d" slot) package)
                                                 (intern (format nil "ADD-REFERENCE-~d" slot) package)
                                                 (intern (format nil "RELEASE-~d" slot) package))
                                           methods))
                            (table (cffi:foreign-alloc :pointer :count (length names))))
                       (loop :for name :in names
                             :for i :from 0
                             :do (setf (cffi:mem-aref table :pointer i) (cffi:get-callback name)))
                       table)))
              (vector (table 0 'simple-provider-options 'simple-pattern-provider
                             'simple-property-value 'simple-host-provider 'simple-show-context-menu)
                      (table 1 'fragment-navigate 'fragment-runtime-id 'fragment-bounding-rectangle
                             'fragment-embedded-roots 'fragment-set-focus 'fragment-root)
                      (table 2 'root-element-at 'root-focus)
                      (table 3 'invoke-invoke)
                      (table 4 'toggle-toggle 'toggle-state)
                      (table 5 'selection-item-select 'selection-item-add 'selection-item-remove
                             'selection-item-selected 'selection-item-container)
                      (table 6 'value-set 'value-value 'value-read-only)
                      (table 7 'range-set 'range-value 'range-read-only 'range-maximum 'range-minimum
                             'range-large-change 'range-small-change)
                      (table 8 'expand-collapse-expand 'expand-collapse-collapse 'expand-collapse-state))))))

;;; --- telling UI Automation what changed ---

(defun listening-p ()
  "True if a client of UI Automation (a screen reader, among others) listens for events."
  (/= 0 (cffi:foreign-funcall "UiaClientsAreListening" :int32)))

(defun changed-property (item)
  "The property that tells of a change of ITEM's value, and its value now, or NIL."
  (let ((value (screen-reader:item-value item)))
    (case (screen-reader:item-role item)
      (:static-text (values 30005 (item-name item)))                    ; Name
      ((:text-field :combo-box :text-area :pop-up-button :splitter)    ; Value.Value
       (values 30045 (if value (screen-reader:text-of value) "")))
      (:checkbox (values 30086 (if (eql value 1) 1 0)))                 ; Toggle.ToggleState
      ((:slider :progress-bar) (values 30047 (if (realp value) (float value 1d0) 0d0))) ; RangeValue.Value
      (:radio-button (values 30079 (boolean-value (screen-reader:item-selected item))))))) ; SelectionItem.IsSelected

(defun raise-event (provider event)
  (cffi:foreign-funcall "UiaRaiseAutomationEvent" :pointer (interface-pointer provider +simple+)
                                                  :int32 event :int32))

(defun raise-property (provider property value)
  ;; The VARIANTs are passed by value, which both of Windows's 64-bit conventions do as a pointer to
  ;; a copy. The value it had before is not kept: it is said to be empty.
  (cffi:with-foreign-objects ((old :uint8 24) (new :uint8 24))
    (set-variant old nil)
    (set-variant new value)
    (prog1 (cffi:foreign-funcall "UiaRaiseAutomationPropertyChangedEvent"
                                 :pointer (interface-pointer provider +simple+) :int32 property
                                 :pointer old :pointer new :int32)
      (cffi:foreign-funcall "VariantClear" :pointer new :int32))))

(defun post (bridge thing notification &optional elements)
  "Tell UI Automation that NOTIFICATION (as SCREEN-READER:BRIDGE-POSTER is given it) happened to THING,
an item's provider, or the window (its handle). Nothing is told when no client listens."
  (when (listening-p)
    (if (provider-p thing)
        (let ((item (provider-item thing)))
          (case notification
            (:focused-changed (raise-event thing 20005))              ; AutomationFocusChanged
            (:value-changed
             (multiple-value-bind (property value) (changed-property item)
               (when property
                 (raise-property thing property value)))
             ;; An option that became the chosen one is selected.
             (when (and (eq (screen-reader:item-role item) :radio-button) (screen-reader:item-selected item))
               (raise-event thing 20012)))                            ; SelectionItem.ElementSelected
            ;; A thing that opens opened or closed: ExpandCollapse.ExpandCollapseState, 1 for expanded.
            (:expanded-changed
             (raise-property thing 30070 (if (eq (screen-reader:item-expanded item) :expanded) 1 0)))
            ;; A list whose chosen row changed: the row is selected.
            (:selection-changed
             (let ((row (find-if #'screen-reader:item-selected (screen-reader:item-children item))))
               (when row
                 (raise-event (item-provider row) 20012))))))
        ;; Things came or went in the window (a layout change that names things is about where they
        ;; are, which a client asks for when it needs it).
        (let ((root (gethash bridge *roots*)))
          (when (and root (eq notification :layout-changed) (null elements))
            ;; The window's runtime id, which Windows's provider gives it: 42 (UiaHwndRuntimeId) and its
            ;; handle, as the ids read of its elements begin.
            (cffi:with-foreign-object (runtime-id :int32 2)
              (setf (cffi:mem-aref runtime-id :int32 0) 42
                    (cffi:mem-aref runtime-id :int32 1)
                    (ldb (byte 32 0) (cffi:pointer-address (screen-reader:bridge-target bridge))))
              ;; StructureChangeType_ChildrenInvalidated
              (cffi:foreign-funcall "UiaRaiseStructureChangedEvent"
                                    :pointer (interface-pointer root +simple+) :int32 2
                                    :pointer runtime-id :int32 2 :int32)))))))

(defun announce (bridge text)
  "Have a screen reader read TEXT out now, wherever it is: a notification of the window's. Returns the
HRESULT."
  (if (zerop (length text))
      +s-ok+
      (let ((display (bstr text))
            (activity (bstr "almighty-bolt")))
        (unwind-protect
             ;; NotificationKind_Other, NotificationProcessing_All
             (cffi:foreign-funcall "UiaRaiseNotificationEvent"
                                   :pointer (interface-pointer (root-provider bridge) +simple+)
                                   :int32 4 :int32 2 :pointer display :pointer activity :int32)
          (cffi:foreign-funcall "SysFreeString" :pointer display :void)
          (cffi:foreign-funcall "SysFreeString" :pointer activity :void)))))

;;; --- the bridge ---

(defun make-bridge (hwnd &key tree press secondary-press type-text scale)
  "A bridge that makes the items of the window HWND UI Automation's elements. TREE returns the window's
semantic tree; PRESS and SECONDARY-PRESS press at a point in points from the top left of the window,
and TYPE-TEXT puts a string in the field there (they are called on the windows' thread, and post what
they do); SCALE returns the window's pixels to a point."
  (let ((bridge (screen-reader:make-bridge
                 :target hwnd :tree tree :press press :secondary-press secondary-press
                 :type-text type-text
                 :convert (lambda (x y width height)
                            (let ((scale (funcall scale)))
                              (multiple-value-bind (left top) (win32:client-to-screen hwnd 0 0)
                                (values (+ left (* x scale)) (+ top (* y scale))
                                        (* width scale) (* height scale)))))
                 :make-element #'make-element :drop-element #'drop-element
                 :assistive #'listening-p)))
    (setf (screen-reader:bridge-poster bridge)
          (lambda (thing notification &optional elements)
            (post bridge thing notification elements))
          (screen-reader:bridge-announcer bridge)
          (lambda (target text)
            (declare (ignore target))
            (announce bridge text)))
    bridge))

(defun signed-32 (n)
  (let ((n (ldb (byte 32 0) n)))
    (if (logbitp 31 n) (- n #x100000000) n)))

(defun answer-get-object (bridge wparam lparam)
  "The answer to WM_GETOBJECT for BRIDGE's window, or NIL if it is not UI Automation that asks. From
then on the bridge follows what the window shows."
  (when (and (= (signed-32 lparam) +root-object-id+)
             (not (screen-reader:bridge-closed bridge)))
    (setf (screen-reader:bridge-watched bridge) t)
    (cffi:foreign-funcall "UiaReturnRawElementProvider"
                          :pointer (screen-reader:bridge-target bridge) :uint64 wparam :int64 lparam
                          :pointer (interface-pointer (root-provider bridge) +simple+) :int64)))

(defun root-element (bridge)
  "The provider of BRIDGE's window as its IRawElementProviderSimple, as WM_GETOBJECT gives it to UI
Automation, for a client in this process (the tests), which releases it. From then on the bridge
follows what the window shows."
  (setf (screen-reader:bridge-watched bridge) t)
  (let ((root (root-provider bridge)))
    (add-reference root)
    (interface-pointer root +simple+)))

(defun release-bridge (bridge)
  "The window is being destroyed: UI Automation is told it has nothing more from it, every provider of
it is disconnected from its clients, and the items are taken away."
  (let ((hwnd (screen-reader:bridge-target bridge))
        (root (gethash bridge *roots*)))
    (when root
      (cffi:foreign-funcall "UiaReturnRawElementProvider" :pointer hwnd :uint64 0 :int64 0
                                                          :pointer (cffi:null-pointer) :int64)
      (let ((live (sb-thread:with-mutex (*lock*)
                    (loop :for provider :being :the :hash-values :of *providers*
                          :when (and (eq (provider-bridge provider) bridge)
                                     (not (provider-gone provider)))
                            :collect provider))))
        (dolist (provider live)
          (cffi:foreign-funcall "UiaDisconnectProvider"
                                :pointer (interface-pointer provider +simple+) :int32))))
    (screen-reader:release-bridge bridge)
    (when root
      (remhash bridge *roots*)
      (setf (provider-gone root) t)
      (release-reference root))))
