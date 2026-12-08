(defpackage #:almighty-bolt/platform/windows/clipboard
  (:use #:cl)
  (:export #:clipboard-text
           #:set-clipboard-text))

(in-package #:almighty-bolt/platform/windows/clipboard)

;;; The system's clipboard, for text: CF_UNICODETEXT, whose lines end in CR LF, which Lisp's strings
;;; have as LF alone. Another program may have the clipboard open for a moment, so opening it is tried
;;; a few times before giving up.

(defconstant +cf-unicodetext+ 13)
(defconstant +gmem-moveable+ #x0002)

(defun open-clipboard ()
  "Open the clipboard for this thread, trying for a tenth of a second. True if it was opened."
  (loop :repeat 10
        :do (if (/= 0 (cffi:foreign-funcall "OpenClipboard" :pointer (cffi:null-pointer) :int32))
                (return t)
                (sleep 0.01))))

(defmacro with-clipboard ((&optional failed) &body body)
  "BODY with the clipboard open, or FAILED if it could not be opened."
  `(if (open-clipboard)
       (unwind-protect (progn ,@body)
         (cffi:foreign-funcall "CloseClipboard" :int32))
       ,failed))

(defun clipboard-text ()
  "The text on the clipboard, with its line ends made LF, or NIL if it holds none."
  (with-clipboard (nil)
    (let ((handle (cffi:foreign-funcall "GetClipboardData" :uint32 +cf-unicodetext+ :pointer)))
      (unless (cffi:null-pointer-p handle)
        (let ((units (cffi:foreign-funcall "GlobalLock" :pointer handle :pointer)))
          (unless (cffi:null-pointer-p units)
            (unwind-protect
                 (let ((text (cffi:foreign-string-to-lisp units :encoding :utf-16le)))
                   (with-output-to-string (out)
                     (loop :for i :from 0 :below (length text)
                           :for c := (char text i)
                           :do (unless (and (char= c #\Return)
                                            (< (1+ i) (length text))
                                            (char= (char text (1+ i)) #\Linefeed))
                                 (write-char c out)))))
              (cffi:foreign-funcall "GlobalUnlock" :pointer handle :int32))))))))

(defun utf-16-units (string)
  "STRING as UTF-16 code units, with its line ends made CR LF, and a zero at the end."
  (let ((units '()))
    (loop :for c :across string
          :for code := (char-code c)
          :do (when (char= c #\Linefeed) (push 13 units))
              (if (> code #xFFFF)
                  (progn (push (+ #xD800 (ash (- code #x10000) -10)) units)
                         (push (+ #xDC00 (ldb (byte 10 0) (- code #x10000))) units))
                  (push code units)))
    (nreverse (cons 0 units))))

(defun set-clipboard-text (string)
  "Put STRING on the clipboard, in place of what it held, with its line ends made CR LF. Returns
STRING."
  (let* ((units (utf-16-units string))
         (handle (cffi:foreign-funcall "GlobalAlloc" :uint32 +gmem-moveable+ :uint64 (* 2 (length units))
                                                     :pointer)))
    (when (cffi:null-pointer-p handle)
      (error "There is no memory for the clipboard's ~d characters." (length units)))
    (let ((memory (cffi:foreign-funcall "GlobalLock" :pointer handle :pointer)))
      (loop :for unit :in units
            :for i :from 0
            :do (setf (cffi:mem-aref memory :uint16 i) unit))
      (cffi:foreign-funcall "GlobalUnlock" :pointer handle :int32))
    (with-clipboard ((cffi:foreign-funcall "GlobalFree" :pointer handle :pointer))
      (cffi:foreign-funcall "EmptyClipboard" :int32)
      ;; The clipboard owns the memory once it is set, and not before.
      (when (cffi:null-pointer-p (cffi:foreign-funcall "SetClipboardData" :uint32 +cf-unicodetext+
                                                                           :pointer handle :pointer))
        (cffi:foreign-funcall "GlobalFree" :pointer handle :pointer))))
  string)
