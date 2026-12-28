(defpackage #:almighty-bolt/text/utf8
  (:use #:cl)
  (:export #:ascii-string-p
           #:utf8-character-length
           #:utf8-byte-length
           #:utf8-byte-index
           #:lisp-index-from-utf8
           #:encode-utf8))

(in-package #:almighty-bolt/text/utf8)

;;; Pango counts a string in bytes of UTF-8, and Lisp in characters: the two differ after a character
;;; outside ASCII. The Linux text engine converts its indices with these, and writes strings into
;;; foreign memory with ENCODE-UTF8, which allocates nothing. ECL's core has no CFFI, and nothing in it
;;; writes there.

(defun ascii-string-p (string)
  "True if STRING's characters are one byte each in UTF-8, so that its indices are UTF-8's."
  (every (lambda (character) (< (char-code character) #x80)) string))

(declaim (inline utf8-character-length))
(defun utf8-character-length (character)
  "How many bytes CHARACTER is in UTF-8."
  (let ((code (char-code character)))
    (cond ((< code #x80) 1)
          ((< code #x800) 2)
          ((< code #x10000) 3)
          (t 4))))

(defun utf8-byte-index (string index)
  "The UTF-8 offset of the character at Lisp INDEX."
  (let ((offset 0))
    (declare (type fixnum offset))
    (dotimes (i index offset)
      (incf offset (utf8-character-length (char string i))))))

(defun utf8-byte-length (string)
  "How many bytes STRING is in UTF-8."
  (utf8-byte-index string (length string)))

(defun lisp-index-from-utf8 (string byte-offset)
  "The Lisp index of the character at UTF-8 offset BYTE-OFFSET."
  (let ((offset 0)
        (i 0)
        (length (length string)))
    (declare (type fixnum offset i))
    (loop :while (and (< i length) (< offset byte-offset))
          :do (incf offset (utf8-character-length (char string i)))
              (incf i))
    i))

#-ecl
(defun encode-utf8 (string pointer)
  "Write STRING in UTF-8 at POINTER, which has room for four bytes a character and one more, ended
by a zero, and return how many bytes come before the zero. A character that would end the text there
(NUL) is written as a space, and half of a UTF-16 pair, which is no character, as U+FFFD, so that
every index into the bytes is still one into STRING."
  (declare (type string string) (optimize speed))
  (let ((offset 0))
    (declare (type fixnum offset))
    (flet ((out (byte)
             (setf (cffi:mem-ref pointer :uint8 offset) byte)
             (incf offset)))
      (declare (inline out))
      (loop :for character :across string
            :for code := (let ((code (char-code character)))
                           (cond ((zerop code) 32)
                                 ((<= #xD800 code #xDFFF) #xFFFD)
                                 (t code)))
            :do (cond ((< code #x80)
                       (out code))
                      ((< code #x800)
                       (out (logior #xC0 (ash code -6)))
                       (out (logior #x80 (logand code #x3F))))
                      ((< code #x10000)
                       (out (logior #xE0 (ash code -12)))
                       (out (logior #x80 (logand (ash code -6) #x3F)))
                       (out (logior #x80 (logand code #x3F))))
                      (t
                       (out (logior #xF0 (ash code -18)))
                       (out (logior #x80 (logand (ash code -12) #x3F)))
                       (out (logior #x80 (logand (ash code -6) #x3F)))
                       (out (logior #x80 (logand code #x3F)))))))
    (setf (cffi:mem-ref pointer :uint8 offset) 0)
    offset))
