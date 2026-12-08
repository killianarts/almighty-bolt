(defpackage #:almighty-bolt/platform/windows/com
  (:use #:cl)
  (:export #:com-call
           #:check-hresult
           #:release
           #:with-guid
           #:query-interface
           #:with-out-pointer
           #:initialize-com
           #:create-instance))

(in-package #:almighty-bolt/platform/windows/com)

;;; Calling COM objects (Direct3D, DXGI, and later DirectWrite and UI Automation) through CFFI. A COM
;;; object is a pointer to a pointer to its table of methods; a method is called with the object as
;;; its first argument. Which slot of the table a method is in is a number, the index of the method in
;;; its interface's C vtable struct counting the inherited ones, and the numbers used are written as
;;; constants beside the interface, taken from the mingw-w64 headers (d3d11.h, dxgi.h, dxgi1_2.h): a
;;; wrong one calls another method, which corrupts memory without an error.

(defmacro com-call (object index return-type &rest types-and-args)
  "Call the method in slot INDEX of the COM object OBJECT's table with TYPES-AND-ARGS (alternating
CFFI types and values, as FOREIGN-FUNCALL takes them, after the object itself), returning RETURN-TYPE."
  (let ((o (gensym "OBJECT")))
    `(let ((,o ,object))
       (cffi:foreign-funcall-pointer
        (cffi:mem-aref (cffi:mem-ref ,o :pointer) :pointer ,index)
        ()
        :pointer ,o ,@types-and-args ,return-type))))

(defun check-hresult (hresult what)
  "HRESULT, or an error naming WHAT if it says the call failed (it is negative)."
  (when (minusp hresult)
    (error "~a failed: HRESULT #x~8,'0x." what (ldb (byte 32 0) hresult)))
  hresult)

(defun release (object)
  "Let go of the COM object OBJECT (IUnknown::Release, slot 2), if it is not null. Returns NIL."
  (unless (or (null object) (cffi:null-pointer-p object))
    (com-call object 2 :uint32))
  nil)

(defmacro with-guid ((var data1 data2 data3 &rest data4) &body body)
  "Bind VAR to a GUID in foreign memory for BODY, written as the headers' DEFINE_GUID writes it: a
32-bit number, two 16-bit numbers and eight bytes."
  `(cffi:with-foreign-object (,var :uint8 16)
     (setf (cffi:mem-ref ,var :uint32 0) ,data1
           (cffi:mem-ref ,var :uint16 4) ,data2
           (cffi:mem-ref ,var :uint16 6) ,data3)
     ,@(loop :for byte :in data4
             :for offset :from 8
             :collect `(setf (cffi:mem-ref ,var :uint8 ,offset) ,byte))
     ,@body))

(defmacro with-out-pointer ((var) &body body)
  "Bind VAR to room for one pointer, set to null, for BODY: what a method that makes an object writes
the object into."
  `(cffi:with-foreign-object (,var :pointer)
     (setf (cffi:mem-ref ,var :pointer) (cffi:null-pointer))
     ,@body))

(defun query-interface (object iid what)
  "OBJECT's interface whose id is the GUID IID (IUnknown::QueryInterface, slot 0), which the caller
releases; an error naming WHAT if it has none."
  (with-out-pointer (out)
    (check-hresult (com-call object 0 :int32 :pointer iid :pointer out) what)
    (cffi:mem-ref out :pointer)))

(cffi:define-foreign-library ole32 (:windows "ole32.dll"))
(cffi:use-foreign-library ole32)

(defun initialize-com ()
  "Start COM on this thread, in a single-threaded apartment, if it was not started: what the shell's
dialogs need, and what the imaging component works in too. Started already in either kind of
apartment, it is left as it is."
  (cffi:foreign-funcall "CoInitializeEx" :pointer (cffi:null-pointer) :uint32 2 :int32)
  nil)

(defun create-instance (clsid iid what)
  "A new object of the class whose id is the GUID CLSID, as its interface IID, made in this process
(CoCreateInstance), which the caller releases; an error naming WHAT if it cannot be made. COM is
started on the thread first."
  (initialize-com)
  (with-out-pointer (out)
    ;; CLSCTX_INPROC_SERVER
    (check-hresult (cffi:foreign-funcall "CoCreateInstance" :pointer clsid :pointer (cffi:null-pointer)
                                                            :uint32 1 :pointer iid :pointer out :int32)
                   what)
    (cffi:mem-ref out :pointer)))
