(defpackage #:almighty-bolt/platform/windows/file-dialog
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com))
  (:export #:choose-file))

(in-package #:almighty-bolt/platform/windows/file-dialog)

;;; The shell's Open and Save dialogs (IFileOpenDialog and IFileSaveDialog, whose methods are in the
;;; slots of the mingw-w64 shobjidl.h vtable structs). A dialog is modal: Show runs a loop of its own
;;; until the person chooses or cancels, which is why the host shows it after the frame.

(defconstant +show+ 3)
(defconstant +set-file-types+ 4)
(defconstant +set-options+ 9)
(defconstant +get-options+ 10)
(defconstant +set-file-name+ 15)
(defconstant +get-result+ 20)
(defconstant +set-default-extension+ 22)
(defconstant +item-get-display-name+ 5)

(defconstant +fos-overwriteprompt+ #x2)
(defconstant +fos-forcefilesystem+ #x40)
(defconstant +fos-pathmustexist+ #x800)
(defconstant +fos-filemustexist+ #x1000)
(defconstant +sigdn-filesyspath+ #x80058000)
(defconstant +error-cancelled+ #x800704C7 "HRESULT_FROM_WIN32 (ERROR_CANCELLED): the person cancelled.")

(defun make-dialog (kind)
  (if (eq kind :open)
      (com:with-guid (clsid #xdc1c5a9c #xe88a #x4dde #xa5 #xa1 #x60 #xf8 #x2a #x20 #xae #xf7)
        (com:with-guid (iid #xd57c7288 #xd4ad #x4768 #xbe #x02 #x9d #x96 #x95 #x32 #xd9 #x60)
          (com:create-instance clsid iid "Making the Open dialog")))
      (com:with-guid (clsid #xc0b4e2f3 #xba21 #x4773 #x8d #xba #x33 #x5e #xc9 #x46 #xeb #x8b)
        (com:with-guid (iid #x84bccd23 #x5fde #x4cdb #xae #xa4 #xaf #x64 #xb8 #x3d #x78 #xab)
          (com:create-instance clsid iid "Making the Save dialog")))))

(defmacro with-wide ((var string) &body body)
  `(cffi:with-foreign-string (,var ,string :encoding :utf-16le) ,@body))

(defun set-types (dialog types)
  "Allow only files whose extensions are TYPES (strings without the dot), as one filter."
  (with-wide (label (format nil "~{~:@(~a~)~^, ~} files" types))
    (with-wide (spec (format nil "~{*.~a~^;~}" types))
      ;; COMDLG_FILTERSPEC: the filter's name and its patterns.
      (cffi:with-foreign-object (filter :pointer 2)
        (setf (cffi:mem-aref filter :pointer 0) label
              (cffi:mem-aref filter :pointer 1) spec)
        (com:check-hresult (com:com-call dialog +set-file-types+ :int32 :uint32 1 :pointer filter)
                           "Giving the dialog its file types")))))

(defun result-path (dialog)
  "The path of the file the person chose in DIALOG."
  (com:with-out-pointer (out)
    (com:check-hresult (com:com-call dialog +get-result+ :int32 :pointer out) "Reading the file chosen")
    (let ((item (cffi:mem-ref out :pointer)))
      (unwind-protect
           (com:with-out-pointer (name)
             (com:check-hresult (com:com-call item +item-get-display-name+ :int32 :uint32 +sigdn-filesyspath+
                                              :pointer name)
                                "Reading the chosen file's path")
             (let ((wide (cffi:mem-ref name :pointer)))
               (unwind-protect (cffi:foreign-string-to-lisp wide :encoding :utf-16le)
                 (cffi:foreign-funcall "CoTaskMemFree" :pointer wide :void))))
        (com:release item)))))

(defun choose-file (owner kind types name)
  "Ask the person for a file, in a dialog in front of the window OWNER (an HWND): KIND :open, for one
to open, or :save, for where to save, offering NAME. TYPES are the extensions allowed (all if NIL);
saving, the first is added to a name typed without one. The path chosen, or NIL if the person
cancelled. Call on the windows' thread."
  (let ((dialog (make-dialog kind)))
    (unwind-protect
         (progn
           (cffi:with-foreign-object (options :uint32)
             (com:check-hresult (com:com-call dialog +get-options+ :int32 :pointer options) "Reading the options")
             (com:check-hresult
              (com:com-call dialog +set-options+ :int32
                            :uint32 (logior (cffi:mem-ref options :uint32) +fos-forcefilesystem+
                                            +fos-pathmustexist+
                                            (if (eq kind :open) +fos-filemustexist+ +fos-overwriteprompt+)))
              "Setting the options"))
           (when types
             (set-types dialog types)
             (when (eq kind :save)
               (with-wide (extension (first types))
                 (com:com-call dialog +set-default-extension+ :int32 :pointer extension))))
           (when (and name (eq kind :save))
             (with-wide (wide name)
               (com:com-call dialog +set-file-name+ :int32 :pointer wide)))
           (let ((shown (com:com-call dialog +show+ :int32 :pointer owner)))
             (cond ((= (ldb (byte 32 0) shown) +error-cancelled+) nil)
                   (t (com:check-hresult shown "Showing the dialog")
                      (result-path dialog)))))
      (com:release dialog))))
