(defpackage #:almighty-bolt/platform/windows/ime
  (:use #:cl)
  (:export #:+wm-ime-startcomposition+
           #:+wm-ime-endcomposition+
           #:+wm-ime-composition+
           #:+wm-ime-setcontext+
           #:+vk-processkey+
           #:without-composition-window
           #:read-composition
           #:place-candidates
           #:cancel-composition
           #:allow-input-method))

(in-package #:almighty-bolt/platform/windows/ime)

;;; An input method's composition, through IMM32 (imm.h), which the input methods of Text Services
;;; Framework answer as well. The window draws what is being composed itself, in the field that has
;;; the keyboard, so Windows is asked not to show its own composition window, only the candidates,
;;; which are put by the field's caret. Every call is made on the window's thread, whose input context
;;; it is. Lengths and places in a composition are in UTF-16 units (a length in bytes, for its
;;; strings), and are given back in characters.

(cffi:define-foreign-library imm32 (:windows "imm32.dll"))
(cffi:use-foreign-library imm32)

;;; From winuser.h and imm.h.
(defconstant +wm-ime-startcomposition+ #x010D)
(defconstant +wm-ime-endcomposition+ #x010E)
(defconstant +wm-ime-composition+ #x010F)
(defconstant +wm-ime-setcontext+ #x0281)
(defconstant +vk-processkey+ #xE5 "A key down that the input method took.")
(defconstant +isc-showuicompositionwindow+ #x80000000)
(defconstant +gcs-compstr+ #x0008)
(defconstant +gcs-compattr+ #x0010)
(defconstant +gcs-cursorpos+ #x0080)
(defconstant +gcs-resultstr+ #x0800)
(defconstant +attr-target-converted+ #x01)
(defconstant +attr-target-notconverted+ #x03)
(defconstant +ni-compositionstr+ #x0015)
(defconstant +cps-cancel+ #x0004)
(defconstant +cfs-point+ #x0002)
(defconstant +cfs-exclude+ #x0080)
(defconstant +iace-default+ #x0010)

(defmacro with-input-context ((context hwnd) &body body)
  "Run BODY with CONTEXT the input context of the window HWND, or NIL if it has none (one that takes
no text has its context taken away, see ALLOW-INPUT-METHOD)."
  (let ((handle (gensym "HWND")) (raw (gensym "CONTEXT")))
    `(let* ((,handle ,hwnd)
            (,raw (cffi:foreign-funcall "ImmGetContext" :pointer ,handle :pointer)))
       (unwind-protect (let ((,context (if (cffi:null-pointer-p ,raw) nil ,raw))) ,@body)
         (unless (cffi:null-pointer-p ,raw)
           (cffi:foreign-funcall "ImmReleaseContext" :pointer ,handle :pointer ,raw :int32))))))

(defun without-composition-window (wparam lparam)
  "WM_IME_SETCONTEXT's LPARAM for DefWindowProc, with Windows's own composition window not shown
while the window is active (WPARAM): the window draws the composition."
  (if (zerop wparam) lparam (logandc2 lparam +isc-showuicompositionwindow+)))

(defun characters-in (text units)
  "How many characters of TEXT are in its first UNITS UTF-16 units."
  (let ((count 0) (taken 0))
    (loop :for character :across text
          :while (< taken units)
          :do (incf taken (if (> (char-code character) #xFFFF) 2 1))
              (incf count))
    count))

(defun composition-bytes (context which)
  "The bytes of the composition's part WHICH (a GCS_ flag) as a vector, or NIL if it cannot be read."
  (let ((size (cffi:foreign-funcall "ImmGetCompositionStringW" :pointer context :uint32 which
                                                              :pointer (cffi:null-pointer) :uint32 0 :int32)))
    (cond ((minusp size) nil)
          ((zerop size) (make-array 0 :element-type '(unsigned-byte 8)))
          (t (cffi:with-foreign-object (buffer :uint8 size)
               (cffi:foreign-funcall "ImmGetCompositionStringW" :pointer context :uint32 which
                                                               :pointer buffer :uint32 size :int32)
               (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
                 (dotimes (i size bytes)
                   (setf (aref bytes i) (cffi:mem-aref buffer :uint8 i)))))))))

(defun composition-string (context which)
  (let ((bytes (composition-bytes context which)))
    (when bytes
      (cffi:with-foreign-object (buffer :uint8 (+ 2 (length bytes)))
        (dotimes (i (length bytes)) (setf (cffi:mem-aref buffer :uint8 i) (aref bytes i)))
        (setf (cffi:mem-aref buffer :uint8 (length bytes)) 0
              (cffi:mem-aref buffer :uint8 (1+ (length bytes))) 0)
        (cffi:foreign-string-to-lisp buffer :count (length bytes) :encoding :utf-16le)))))

(defun selection (context text)
  "The part of the composition TEXT that is selected, as its start and length in characters: the
clause being converted (its attributes say which units are the target), or else no characters at the
caret."
  (let* ((attributes (composition-bytes context +gcs-compattr+))
         (first (and attributes
                     (position-if (lambda (a) (or (= a +attr-target-converted+) (= a +attr-target-notconverted+)))
                                  attributes))))
    (if first
        (let* ((end (or (position-if-not (lambda (a) (or (= a +attr-target-converted+)
                                                         (= a +attr-target-notconverted+)))
                                         attributes :start first)
                        (length attributes)))
               (start (characters-in text first)))
          (values start (- (characters-in text end) start)))
        (let ((caret (cffi:foreign-funcall "ImmGetCompositionStringW" :pointer context :uint32 +gcs-cursorpos+
                                                                     :pointer (cffi:null-pointer) :uint32 0
                                                                     :int32)))
          (values (min (length text) (characters-in text (max caret 0))) 0)))))

(defun read-composition (hwnd lparam)
  "What WM_IME_COMPOSITION, whose flags are LPARAM, says of the composition in HWND, as four values:
the text committed, if it says (NIL if not), then the text being composed, if it says (NIL if not; it
is empty when the composition was emptied), and the start and length of its selection, in characters."
  (with-input-context (context hwnd)
    (if (null context)
        (values nil nil 0 0)
        (let ((result (and (logtest lparam +gcs-resultstr+) (composition-string context +gcs-resultstr+)))
              (text (and (logtest lparam +gcs-compstr+) (composition-string context +gcs-compstr+))))
          (multiple-value-bind (start length) (if text (selection context text) (values 0 0))
            (values result text start length))))))

(defun place-candidates (hwnd x y width height)
  "Have the input method put its composition at, and its candidates beside, the caret X, Y, WIDTH by
HEIGHT, in pixels of HWND's client area: below it, or above it if there is no room below."
  (with-input-context (context hwnd)
    (when context
      ;; COMPOSITIONFORM: dwStyle, ptCurrentPos, rcArea. CANDIDATEFORM: dwIndex, dwStyle,
      ;; ptCurrentPos, rcArea.
      (cffi:with-foreign-objects ((composition :int32 7) (candidates :int32 8))
        (let ((right (+ x (max width 1))) (bottom (+ y height)))
          (loop :for value :in (list +cfs-point+ x y x y right bottom)
                :for i :from 0
                :do (setf (cffi:mem-aref composition :int32 i) value))
          (loop :for value :in (list 0 +cfs-exclude+ x bottom x y right bottom)
                :for i :from 0
                :do (setf (cffi:mem-aref candidates :int32 i) value)))
        (cffi:foreign-funcall "ImmSetCompositionWindow" :pointer context :pointer composition :int32)
        (cffi:foreign-funcall "ImmSetCandidateWindow" :pointer context :pointer candidates :int32)))))

(defun cancel-composition (hwnd)
  "Have the input method drop what it is composing in HWND."
  (with-input-context (context hwnd)
    (when context
      (cffi:foreign-funcall "ImmNotifyIME" :pointer context :uint32 +ni-compositionstr+
                                           :uint32 +cps-cancel+ :uint32 0 :int32))))

(defun allow-input-method (hwnd allowed)
  "Give HWND the thread's input context if ALLOWED, and take it away if not: a window that takes no
text has keys and not what an open input method makes of them."
  (cffi:foreign-funcall "ImmAssociateContextEx" :pointer hwnd :pointer (cffi:null-pointer)
                                                :uint32 (if allowed +iace-default+ 0) :int32))
