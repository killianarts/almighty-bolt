;;;; A client of UI Automation, as Narrator is, for the window checks on Windows: the elements of a
;;;; window of this process found by their AutomationId or their name, read (control type, name,
;;;; value, place on the screen) and worked (Invoke, Show Context Menu), through UI Automation's own
;;;; client interfaces (uiautomationclient.h), which reach the window as they would from another
;;;; process. What examples/ax-client.lisp is on the Mac. Loaded by a check, not by the library.

(defpackage #:almighty-bolt-examples/uia-client
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com))
  (:export #:window-element
           #:element-with-id
           #:element-named
           #:control-type
           #:element-name
           #:element-value
           #:element-frame
           #:invoke
           #:show-context-menu
           #:+button+))

(in-package #:almighty-bolt-examples/uia-client)

(defconstant +button+ 50000 "UIA_ButtonControlTypeId.")

(defvar *automation* nil "The IUIAutomation object, made on first use.")

(defun automation ()
  (or *automation*
      (progn
        ;; A client in a multithreaded apartment, as a screen reader's is: UI Automation takes each
        ;; call to the providers' thread, the window's, and waits for it there.
        (cffi:foreign-funcall "CoInitializeEx" :pointer (cffi:null-pointer) :uint32 0 :int32)
        (setf *automation*
              (com:with-guid (clsid #xff48dba4 #x60ef #x4201 #xaa #x87 #x54 #x10 #x3e #xef #x59 #x4e)
                (com:with-guid (iid #x30cbe57d #xd9d0 #x452a #xab #x13 #x7a #xc5 #xac #x48 #x25 #xee)
                  (cffi:with-foreign-object (out :pointer)
                    (com:check-hresult (cffi:foreign-funcall "CoCreateInstance" :pointer clsid
                                                             :pointer (cffi:null-pointer) :uint32 1
                                                             :pointer iid :pointer out :int32)
                                       "Making UI Automation's client")
                    (cffi:mem-ref out :pointer))))))))

(defmacro out-pointer ((object slot &rest types-and-arguments))
  "What the method in SLOT of OBJECT writes to its last argument, a pointer, or NIL if it wrote null or
failed."
  (let ((out (gensym "OUT")) (pointer (gensym "POINTER")))
    `(cffi:with-foreign-object (,out :pointer)
       (setf (cffi:mem-ref ,out :pointer) (cffi:null-pointer))
       (when (zerop (com:com-call ,object ,slot :int32 ,@types-and-arguments :pointer ,out))
         (let ((,pointer (cffi:mem-ref ,out :pointer)))
           (and (not (cffi:null-pointer-p ,pointer)) ,pointer))))))

(defun window-element (hwnd)
  "The element of the window HWND (IUIAutomation::ElementFromHandle, slot 6), or NIL."
  (out-pointer ((automation) 6 :pointer hwnd)))

(defun bstr-string (bstr)
  (cffi:foreign-string-to-lisp bstr :count (cffi:mem-ref bstr :uint32 -4) :encoding :utf-16le))

(defun condition-on (property text)
  "A condition that PROPERTY (30005, the name, or 30011, the AutomationId) is TEXT (CreatePropertyCondition,
slot 23). The VARIANT is passed by value, which both of Windows's 64-bit conventions pass as a pointer
to a copy."
  (cffi:with-foreign-object (variant :uint8 24)
    (dotimes (i 24) (setf (cffi:mem-aref variant :uint8 i) 0))
    (setf (cffi:mem-ref variant :uint16 0) 8           ; VT_BSTR
          (cffi:mem-ref variant :pointer 8) (cffi:with-foreign-string (wide text :encoding :utf-16le)
                                               (cffi:foreign-funcall "SysAllocString" :pointer wide :pointer)))
    (unwind-protect (out-pointer ((automation) 23 :int32 property :pointer variant))
      (cffi:foreign-funcall "VariantClear" :pointer variant :int32))))

(defun first-under (element property text)
  "The first element under ELEMENT whose PROPERTY is TEXT (IUIAutomationElement::FindFirst, slot 5, in
TreeScope_Descendants), or NIL."
  (let ((condition (condition-on property text)))
    (unwind-protect (out-pointer (element 5 :int32 4 :pointer condition))
      (com:release condition))))

(defun element-with-id (window identifier)
  "The element under WINDOW whose AutomationId is IDENTIFIER (a string, as an id is written in
lower case), or NIL."
  (and window (first-under window 30011 identifier)))

(defun element-named (window name)
  "The element under WINDOW called NAME, or NIL."
  (and window (first-under window 30005 name)))

(defun control-type (element)
  "ELEMENT's control type (get_CurrentControlType, slot 21), or NIL if it cannot say."
  (cffi:with-foreign-object (out :int32)
    (and element (zerop (com:com-call element 21 :int32 :pointer out)) (cffi:mem-ref out :int32))))

(defun element-name (element)
  "ELEMENT's name (get_CurrentName, slot 23): what a text says, what a button is called. NIL if it
cannot say."
  (cffi:with-foreign-object (out :pointer)
    (when (and element (zerop (com:com-call element 23 :int32 :pointer out)))
      (let ((bstr (cffi:mem-ref out :pointer)))
        (prog1 (bstr-string bstr)
          (cffi:foreign-funcall "SysFreeString" :pointer bstr :void))))))

(defun element-value (element)
  "ELEMENT's value: a text's words, which are its name, as Narrator reads them."
  (element-name element))

(defun element-frame (element)
  "Where ELEMENT is on the screen, in pixels (get_CurrentBoundingRectangle, slot 43): left, top, width
and height, or NIL."
  (cffi:with-foreign-object (rect :int32 4)
    (when (and element (zerop (com:com-call element 43 :int32 :pointer rect)))
      (let ((left (cffi:mem-aref rect :int32 0)) (top (cffi:mem-aref rect :int32 1)))
        (list left top (- (cffi:mem-aref rect :int32 2) left) (- (cffi:mem-aref rect :int32 3) top))))))

(defun invoke (element)
  "Invoke ELEMENT, as Narrator presses a button: true if it was done. Its Invoke pattern (UIA's 10000,
GetCurrentPattern, slot 16) is an IUIAutomationInvokePattern, whose Invoke is slot 3."
  (let ((pattern (and element (out-pointer (element 16 :int32 10000)))))
    (and pattern
         (prog1 (zerop (com:com-call pattern 3 :int32))
           (com:release pattern)))))

(defun show-context-menu (element)
  "Show ELEMENT's context menu, as Narrator's command does (IUIAutomationElement3::ShowContextMenu,
slot 91): true if UI Automation says it was done."
  (and element
       (com:with-guid (iid #x8471df34 #xaee0 #x4a01 #xa7 #xde #x7d #xb9 #xaf #x12 #xc2 #x96)
         (let ((element3 (out-pointer (element 0 :pointer iid))))
           (and element3
                (prog1 (zerop (com:com-call element3 91 :int32))
                  (com:release element3)))))))
