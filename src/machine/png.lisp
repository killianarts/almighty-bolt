(defpackage #:almighty-bolt/machine/png
  (:use #:cl)
  #+win32 (:local-nicknames (#:wic #:almighty-bolt/platform/windows/wic))
  (:export #:png-octets
           #:write-png))

(in-package #:almighty-bolt/machine/png)

;;; A PNG writer, for looking at what was drawn: a screenshot goes to a person or to an agent, over a
;;; socket, and a window's pixels uncompressed are megabytes. The deflating is the system's zlib, which
;;; is part of macOS, so that no Lisp library is needed. Windows has no zlib of its own, and its
;;; imaging component writes the PNG there. ECL's core is linked with nothing beyond ECL, so on it the
;;; stream is stored rather than deflated: larger, and as good to any reader of PNG.

#-(or win32 ecl)
(cffi:define-foreign-library libz
  (:darwin "libz.dylib")
  (:unix (:or "libz.so.1" "libz.so")))

#-(or win32 ecl)
(cffi:use-foreign-library libz)


(defvar *crc-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8)
          (setf c (if (logbitp 0 c)
                      (logxor #xEDB88320 (ash c -1))
                      (ash c -1))))
        (setf (aref table n) c)))))

(defun crc32 (bytes &optional (crc #xFFFFFFFF))
  "The running CRC-32 of BYTES, not yet inverted."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type (unsigned-byte 32) crc))
  (loop :for byte :across bytes
        :do (setf crc (logxor (aref *crc-table* (logand (logxor crc byte) #xFF))
                              (ash crc -8))))
  crc)

(defun u32-bytes (value)
  (let ((bytes (make-array 4 :element-type '(unsigned-byte 8))))
    (dotimes (i 4 bytes)
      (setf (aref bytes i) (ldb (byte 8 (* 8 (- 3 i))) value)))))

(defun chunk-octets (type data)
  "The bytes of one PNG chunk of TYPE (a string of four letters) holding DATA."
  (let ((type-bytes (map '(simple-array (unsigned-byte 8) (*)) #'char-code type)))
    (concatenate '(simple-array (unsigned-byte 8) (*))
                 (u32-bytes (length data))
                 type-bytes
                 data
                 (u32-bytes (logxor #xFFFFFFFF (crc32 data (crc32 type-bytes)))))))

#+ecl
(defun zlib-compress (raw)
  "RAW as a zlib stream of stored blocks, ending in its Adler-32."
  (let* ((length (length raw))
         (blocks (max 1 (ceiling length 65535)))
         (out (make-array (+ 2 (* 5 blocks) length 4) :element-type '(unsigned-byte 8)))
         (at 2)
         (a 1)
         (b 0))
    (setf (aref out 0) #x78 (aref out 1) #x01)
    (dotimes (block blocks)
      (let* ((start (* block 65535))
             (count (min 65535 (- length start))))
        (setf (aref out at) (if (= block (1- blocks)) 1 0)
              (aref out (+ at 1)) (ldb (byte 8 0) count)
              (aref out (+ at 2)) (ldb (byte 8 8) count)
              (aref out (+ at 3)) (- 255 (ldb (byte 8 0) count))
              (aref out (+ at 4)) (- 255 (ldb (byte 8 8) count)))
        (replace out raw :start1 (+ at 5) :start2 start :end2 (+ start count))
        (incf at (+ 5 count))))
    (loop :for byte :across raw
          :do (setf a (mod (+ a byte) 65521)
                    b (mod (+ b a) 65521)))
    (replace out (u32-bytes (+ (* b 65536) a)) :start1 at)
    out))

#-(or win32 ecl)
(defun zlib-compress (raw)
  "RAW as a zlib stream, deflated by the system's zlib."
  (declare (type (simple-array (unsigned-byte 8) (*)) raw))
  (let* ((bound (cffi:foreign-funcall "compressBound" :unsigned-long (length raw) :unsigned-long))
         (out (make-array bound :element-type '(unsigned-byte 8))))
    (cffi:with-foreign-object (size :unsigned-long)
      (setf (cffi:mem-ref size :unsigned-long) bound)
      (cffi:with-pointer-to-vector-data (destination out)
        (cffi:with-pointer-to-vector-data (source raw)
          (let ((status (cffi:foreign-funcall "compress2"
                                              :pointer destination :pointer size
                                              :pointer source :unsigned-long (length raw)
                                              :int 6 :int)))
            (unless (zerop status)
              (error "zlib could not compress the image (status ~d)." status))))
        (subseq out 0 (cffi:mem-ref size :unsigned-long))))))

(defun png-octets (width height bgra &key (alpha t))
  "A PNG of WIDTH by HEIGHT pixels, as a vector of bytes, from BGRA, a vector of four bytes a
pixel (blue, green, red, alpha), row by row from the top. Without ALPHA the file has no alpha
channel, which Windows's own writer cannot be asked for."
  #+win32 (progn
            (unless alpha
              (error "A PNG without an alpha channel is not written on Windows."))
            (wic:png-octets width height bgra))
  #-win32
  (let* ((channels (if alpha 4 3))
         (row (* channels width))
         (raw (make-array (* height (1+ row)) :element-type '(unsigned-byte 8)
                                              :initial-element 0)))
    (dotimes (y height)
      (let ((out (* y (1+ row)))
            (in (* y width 4)))
        (setf (aref raw out) 0)
        (dotimes (x width)
          (let ((o (+ out 1 (* channels x)))
                (i (+ in (* 4 x))))
            (setf (aref raw o) (aref bgra (+ i 2))
                  (aref raw (+ o 1)) (aref bgra (+ i 1))
                  (aref raw (+ o 2)) (aref bgra i))
            (when alpha
              (setf (aref raw (+ o 3)) (aref bgra (+ i 3))))))))
    (concatenate '(simple-array (unsigned-byte 8) (*))
                 #(137 80 78 71 13 10 26 10)
                 (chunk-octets "IHDR" (concatenate '(simple-array (unsigned-byte 8) (*))
                                                   (u32-bytes width) (u32-bytes height)
                                                   (vector 8 (if alpha 6 2) 0 0 0)))
                 (chunk-octets "IDAT" (zlib-compress raw))
                 (chunk-octets "IEND" (make-array 0 :element-type '(unsigned-byte 8))))))

(defun write-png (path width height bgra)
  "Write a PNG of WIDTH by HEIGHT pixels to PATH from BGRA (see PNG-OCTETS)."
  (with-open-file (stream path :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
    (write-sequence (png-octets width height bgra) stream))
  path)
