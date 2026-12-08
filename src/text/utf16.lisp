(defpackage #:almighty-bolt/text/utf16
  (:use #:cl)
  (:export #:astral-string-p
           #:utf16-index
           #:lisp-index
           #:utf16-length))

(in-package #:almighty-bolt/text/utf16)

;;; Core Text and DirectWrite count a string in UTF-16 units, and Lisp in characters: the two differ
;;; after a character outside the Basic Multilingual Plane (an emoji), which UTF-16 writes as two
;;; units. The text engines convert their indices with these.

(defun astral-string-p (string)
  "True if STRING has a character that UTF-16 writes as two units."
  (some (lambda (character) (> (char-code character) #xFFFF)) string))

(defun utf16-index (string index)
  "The UTF-16 offset of the character at Lisp INDEX."
  (let ((offset index))
    (dotimes (i index offset)
      (when (> (char-code (schar string i)) #xFFFF)
        (incf offset)))))

(defun utf16-length (string)
  "How many UTF-16 units STRING is."
  (utf16-index string (length string)))

(defun lisp-index (string utf16-offset)
  "The Lisp index of the character at UTF-16 offset UTF16-OFFSET."
  (let ((offset 0)
        (i 0)
        (length (length string)))
    (loop :while (and (< i length) (< offset utf16-offset))
          :do (incf offset (if (> (char-code (schar string i)) #xFFFF) 2 1))
              (incf i))
    i))
