(defpackage #:almighty-bolt/test-support/fake-native
  (:use #:cl)
  (:local-nicknames (#:n #:almighty-bolt/mobile/native)
                    (#:compat #:almighty-bolt/compat))
  (:export #:fake-native
           #:make-fake-native
           #:fake-native-time
           #:fake-native-clipboard
           #:fake-native-checksum
           #:fake-native-instance-count
           #:fake-native-run-count
           #:take-log))

(in-package #:almighty-bolt/test-support/fake-native)

;;; A phone's shell with no phone, for the tests: the text of FAKE-CONTEXT (8 points a character, 9
;;; in a bold font, ascent 10, descent 4), and a log of what it was asked to do. native/test/harness.c
;;; has the same shell in C, so that the library on ECL behind bolt_mobile.h can be held against it
;;; on SBCL.
;;;
;;; It reads a picture's size from a PNG's header and gives pixels of one color, and takes any file
;;; for a font whose family is the file's name; either way it says what it was asked.

(defclass fake-native (n:native)
  ((time :initform 1000000000 :accessor fake-native-time)
   ;; (name size weight tracking), a font's number being its place.
   (fonts :initform (make-array 16 :adjustable t :fill-pointer 0) :reader fonts)
   (instances :initform (allocate (* 32 n:+instance-capacity+)) :reader instances)
   (log :initform '() :accessor log-lines)
   (clipboard :initform nil :accessor fake-native-clipboard)
   (checksum :initform 0 :accessor fake-native-checksum)
   (instance-count :initform 0 :accessor fake-native-instance-count)
   (run-count :initform 0 :accessor fake-native-run-count)))

(defun allocate (bytes)
  #+sbcl (sb-alien:alien-sap (sb-alien:make-alien (sb-alien:unsigned 8) bytes))
  #+ecl (si:allocate-foreign-data :void bytes))

(defun make-fake-native ()
  (make-instance 'fake-native))

(defun note (native control &rest arguments)
  (push (apply #'format nil control arguments) (log-lines native)))

(defun take-log (native)
  "What NATIVE was asked to do since the last call, oldest first."
  (prog1 (reverse (log-lines native))
    (setf (log-lines native) '())))

(defmethod n:native-now ((native fake-native))
  (fake-native-time native))

(defmethod n:native-request-frame ((native fake-native))
  nil)

(defmethod n:native-font ((native fake-native) name size weight tracking)
  (vector-push-extend (list name size weight tracking) (fonts native)))

(defmethod n:native-font-metrics ((native fake-native) font)
  (values 10f0 4f0))

(defun advance (native font)
  (destructuring-bind (name size weight tracking) (aref (fonts native) font)
    (declare (ignore name size))
    (+ (if (>= weight 600) 9f0 8f0) tracking)))

(defun units (character)
  (if (> (char-code character) #xFFFF) 2 1))

(defmethod n:native-shape ((native fake-native) font string)
  (let* ((count (length string))
         (advance (advance native font))
         (glyphs (make-array count :element-type 'fixnum))
         (fonts (make-array count :element-type 'fixnum :initial-element font))
         (xs (make-array count :element-type 'single-float))
         (ys (make-array count :element-type 'single-float :initial-element 0f0))
         (carets (make-array (1+ (reduce #'+ (map 'list #'units string)))
                             :element-type 'single-float))
         (unit 0))
    (dotimes (i count)
      (let ((character (char string i)))
        (setf (aref glyphs i) (char-code character)
              (aref xs i) (* i advance))
        (loop :repeat (units character)
              :do (setf (aref carets unit) (* i advance))
                  (incf unit))))
    (setf (aref carets unit) (* count advance))
    (values (* count advance) 10f0 4f0 glyphs fonts xs ys carets)))

(defmethod n:native-line-break ((native fake-native) font string start width)
  (let ((advance (advance native font))
        (unit 0)
        (taken 0))
    ;; Characters from the one at START while they fit, and one even if it does not.
    (loop :for character :across string
          :do (when (>= unit start)
                (when (and (plusp taken) (> (* (1+ taken) advance) width))
                  (return))
                (incf taken))
              (incf unit (units character)))
    unit))

(defmethod n:native-glyph-bounds ((native fake-native) font glyph scale)
  (if (= glyph 32)
      (values 0 0 0 0)
      (values (round (* (advance native font) scale)) (round (* 14 scale))
              0 (round (* 10 scale)))))

(defmethod n:native-glyph-draw ((native fake-native) font glyph scale index x y width height)
  nil)

(defmethod n:native-glyphs-reset ((native fake-native))
  (note native "glyphs reset"))

(defmethod n:native-image-draw ((native fake-native) index x y width height pixels)
  (note native "image ~d ~d,~d ~dx~d" index x y width height))

(defmethod n:native-images-reset ((native fake-native))
  nil)

(defmethod n:native-instances ((native fake-native))
  (instances native))

(defmethod n:native-frame-begin ((native fake-native) width height scale clear-p clear-color)
  (setf (fake-native-run-count native) 0
        (fake-native-checksum native) 2166136261)
  (mix native (if clear-p clear-color 0)))

(defun mix (native number)
  "Take the 32 bits of NUMBER into the checksum, by FNV-1a."
  (let ((sum (fake-native-checksum native)))
    (dotimes (i 4)
      (setf sum (logand (* (logxor sum (ldb (byte 8 (* 8 i)) number)) 16777619) #xFFFFFFFF)))
    (setf (fake-native-checksum native) sum)))

(defmethod n:native-draw-run ((native fake-native) first count x y width height backdrop)
  (incf (fake-native-run-count native))
  (mapc (lambda (number) (mix native number))
        (list first count x y width height (if backdrop 1 0))))

(defun word (memory offset)
  #+sbcl (sb-sys:sap-ref-32 memory offset)
  #+ecl (si:foreign-data-ref-elt memory offset :uint32-t))

(defmethod n:native-frame-end ((native fake-native) count)
  (setf (fake-native-instance-count native) count)
  (let ((memory (instances native)))
    (dotimes (i (* 8 count))
      (mix native (word memory (* 4 i))))))

(defmethod n:native-haptic ((native fake-native) kind)
  (note native "haptic ~(~a~)" kind))

(defmethod n:native-clipboard-text ((native fake-native))
  (fake-native-clipboard native))

(defmethod n:native-set-clipboard-text ((native fake-native) string)
  (note native "clipboard set ~a" string)
  (setf (fake-native-clipboard native) string))

(defmethod n:native-choose-file ((native fake-native) token kind types name)
  (note native "choose-file ~d ~(~a~)" token kind))

(defmethod n:native-choose-photo ((native fake-native) token)
  (note native "photo ~d" token))

(defmethod n:native-share ((native fake-native) text url)
  (note native "share text=~a url=~a" text url))

(defmethod n:native-alert ((native fake-native) token title message buttons destructive)
  (note native "alert ~d title=~a message=~a destructive=~d buttons=~{~a~^|~}" token title message
        (or destructive -1) buttons))

(defmethod n:native-pick-date ((native fake-native) token date)
  (note native "pick-date ~d on ~{~d~^ ~}" token (or date '(0 0 0))))

(defmethod n:native-web-sign-in ((native fake-native) token url scheme)
  (note native "web-sign-in ~d url=~a scheme=~a" token url scheme))

(defmethod n:native-text-input ((native fake-native) shown keyboard return-key secure autocorrect
                                text selection-start selection-end revision x y width height)
  (if shown
      (note native "keyboard show ~(~a~) ~(~a~) secure=~d autocorrect=~d rev=~d sel=~d,~d ~
                    caret=~d,~d,~d,~d text=~a"
            keyboard return-key (if secure 1 0) (if autocorrect 1 0) revision selection-start
            selection-end (round x) (round y) (round width) (round height) text)
      (note native "keyboard hide")))

(defmethod n:native-announce ((native fake-native) text)
  (note native "announce ~a" text))

(defmethod n:native-accessibility-changed ((native fake-native))
  (note native "a11y changed"))

(defmethod n:native-image-read ((native fake-native) path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((header (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0)))
      (read-sequence header in)
      (when (equalp (subseq header 1 4) #(80 78 71))
        (flet ((number-at (at)
                 (loop :with number := 0
                       :for i :from at :below (+ at 4)
                       :do (setf number (+ (* number 256) (aref header i)))
                       :finally (return number))))
          (let ((width (number-at 16))
                (height (number-at 20)))
            (note native "image-read ~a ~dx~d" (file-namestring path) width height)
            (values width height (make-array (* 4 width height) :element-type '(unsigned-byte 8)
                                                                :initial-element 128))))))))

(defmethod n:native-font-register ((native fake-native) path)
  (note native "font-register ~a" (file-namestring path))
  (list (pathname-name path)))
