(defpackage #:almighty-bolt/platform/windows/wic
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com)
                    (#:image #:almighty-bolt/image))
  (:export #:load-image
           #:png-octets))

(in-package #:almighty-bolt/platform/windows/wic)

;;; The Windows Imaging Component: reading image files, in what Windows reads (PNG, JPEG, GIF's first
;;; frame, TIFF, BMP, ICO, and HEIC and WebP where their codecs are installed), and writing PNG, for
;;; screenshots (macOS's zlib does it there). WIC's methods are in the slots of the mingw-w64
;;; wincodec.h vtable structs. A picture is converted to premultiplied RGBA, the image's own order.
;;; WIC does not convert colours to sRGB as Core Graphics does, so a file in another colour space is
;;; drawn with its numbers as they are; a file of the web, in sRGB, is drawn the same as on a Mac.

(defconstant +create-decoder-from-filename+ 3)
(defconstant +create-encoder+ 8)
(defconstant +create-format-converter+ 10)
(defconstant +decoder-get-frame+ 13)
(defconstant +source-get-size+ 3)
(defconstant +source-copy-pixels+ 7)
(defconstant +converter-initialize+ 8)
(defconstant +encoder-initialize+ 3)
(defconstant +encoder-create-new-frame+ 10)
(defconstant +encoder-commit+ 11)
(defconstant +frame-initialize+ 3)
(defconstant +frame-set-size+ 4)
(defconstant +frame-set-pixel-format+ 6)
(defconstant +frame-write-pixels+ 10)
(defconstant +frame-commit+ 12)
(defconstant +stream-seek+ 5)
(defconstant +stream-read+ 3)

(cffi:define-foreign-library ole32 (:windows "ole32.dll"))
(cffi:use-foreign-library ole32)

(defmacro with-pixel-format-prgba ((var) &body body)
  `(com:with-guid (,var #x3cc4a650 #xa527 #x4d37 #xa9 #x16 #x31 #x42 #xc7 #xeb #xed #xba) ,@body))

(defmacro with-pixel-format-bgra ((var) &body body)
  `(com:with-guid (,var #x6fddc324 #x4e03 #x4bfe #xb1 #x85 #x3d #x77 #x76 #x8d #xc9 #x0f) ,@body))

(defmacro with-com-objects ((&rest vars) &body body)
  "Bind each of VARS to NIL for BODY, and release whatever COM object each holds after it."
  `(let ,(mapcar (lambda (var) (list var nil)) vars)
     (unwind-protect (progn ,@body)
       ,@(mapcar (lambda (var) `(com:release ,var)) (reverse vars)))))

(defun make-factory ()
  "A new IWICImagingFactory, which the caller releases. COM is started on this thread first, if it
was not (any apartment will do: the factory is free-threaded)."
  (cffi:foreign-funcall "CoInitializeEx" :pointer (cffi:null-pointer) :uint32 0 :int32)
  (com:with-guid (clsid #xcacaf262 #x9370 #x4615 #xa1 #x3b #x9f #x55 #x39 #xda #x4c #x0a)
    (com:with-guid (iid #xec5ec8a9 #xc395 #x4314 #x9c #x77 #x54 #xd7 #xa9 #x35 #xff #x70)
      (com:with-out-pointer (out)
        ;; CLSCTX_INPROC_SERVER
        (com:check-hresult (cffi:foreign-funcall "CoCreateInstance" :pointer clsid :pointer (cffi:null-pointer)
                                                                    :uint32 1 :pointer iid :pointer out :int32)
                           "Making the imaging factory")
        (cffi:mem-ref out :pointer)))))

(defun make-out (call what)
  "The object a WIC method makes: CALL, a function of the place to write it, is called and its
HRESULT checked (an error naming WHAT if it failed)."
  (com:with-out-pointer (out)
    (com:check-hresult (funcall call out) what)
    (cffi:mem-ref out :pointer)))

(defun load-image (path &key scale)
  "The image in the file at PATH, as MAKE-IMAGE makes one. SCALE is how many pixels it has to a
point; by default 2 if the file's name ends in @2x, 3 if in @3x, and otherwise 1."
  (let ((file (probe-file path)))
    (unless file
      (error "There is no image file ~a." path))
    (when scale
      (check-type scale (real (0))))
    (with-com-objects (factory decoder frame converter)
      (setf factory (make-factory))
      (let ((name (namestring file)))
        (cffi:with-foreign-string (wide (substitute #\\ #\/ name) :encoding :utf-16le)
          (com:with-out-pointer (out)
            ;; GENERIC_READ, the metadata read when it is asked for.
            (when (minusp (com:com-call factory +create-decoder-from-filename+ :int32
                                        :pointer wide :pointer (cffi:null-pointer) :uint32 #x80000000
                                        :uint32 0 :pointer out))
              (error "The file ~a is not an image that can be read." name))
            (setf decoder (cffi:mem-ref out :pointer)))))
      (setf frame (make-out (lambda (out) (com:com-call decoder +decoder-get-frame+ :int32 :uint32 0 :pointer out))
                            "Reading the image's first frame")
            converter (make-out (lambda (out) (com:com-call factory +create-format-converter+ :int32 :pointer out))
                                "Making a format converter"))
      (with-pixel-format-prgba (format)
        (com:check-hresult (com:com-call converter +converter-initialize+ :int32 :pointer frame :pointer format
                                         :int32 0 :pointer (cffi:null-pointer) :double 0d0 :int32 0)
                           "Converting the image to RGBA"))
      (cffi:with-foreign-objects ((width :uint32) (height :uint32))
        (com:check-hresult (com:com-call converter +source-get-size+ :int32 :pointer width :pointer height)
                           "Reading the image's size")
        (let* ((width (cffi:mem-ref width :uint32))
               (height (cffi:mem-ref height :uint32))
               (pixels (make-array (* 4 width height) :element-type '(unsigned-byte 8))))
          (cffi:with-pointer-to-vector-data (data pixels)
            (com:check-hresult (com:com-call converter +source-copy-pixels+ :int32 :pointer (cffi:null-pointer)
                                             :uint32 (* 4 width) :uint32 (length pixels) :pointer data)
                               "Reading the image's pixels"))
          (image:make-premultiplied-image width height pixels (or scale (image:scale-from-name file))))))))

(defun png-octets (width height bgra)
  "A PNG of WIDTH by HEIGHT pixels, as a vector of bytes, from BGRA, a vector of four bytes a pixel
(blue, green, red, alpha), row by row from the top."
  (with-com-objects (factory stream encoder frame)
    (setf factory (make-factory)
          ;; A stream on memory that grows, freed with the stream.
          stream (make-out (lambda (out) (cffi:foreign-funcall "CreateStreamOnHGlobal" :pointer (cffi:null-pointer)
                                                                                     :int32 1 :pointer out :int32))
                           "Making a stream in memory"))
    (com:with-guid (png #x1b7cfaf4 #x713f #x473c #xbb #xcd #x61 #x37 #x42 #x5f #xae #xaf)
      (setf encoder (make-out (lambda (out) (com:com-call factory +create-encoder+ :int32 :pointer png
                                                          :pointer (cffi:null-pointer) :pointer out))
                              "Making a PNG encoder")))
    ;; WICBitmapEncoderNoCache
    (com:check-hresult (com:com-call encoder +encoder-initialize+ :int32 :pointer stream :int32 2)
                       "Starting the PNG")
    (setf frame (make-out (lambda (out) (com:com-call encoder +encoder-create-new-frame+ :int32 :pointer out
                                                      :pointer (cffi:null-pointer)))
                          "Making the PNG's frame"))
    (com:check-hresult (com:com-call frame +frame-initialize+ :int32 :pointer (cffi:null-pointer)) "Starting the frame")
    (com:check-hresult (com:com-call frame +frame-set-size+ :int32 :uint32 width :uint32 height) "Sizing the frame")
    (with-pixel-format-bgra (format)
      (com:check-hresult (com:com-call frame +frame-set-pixel-format+ :int32 :pointer format)
                         "Giving the frame its pixels' format"))
    (let ((pixels (coerce bgra '(simple-array (unsigned-byte 8) (*)))))
      (cffi:with-pointer-to-vector-data (data pixels)
        (com:check-hresult (com:com-call frame +frame-write-pixels+ :int32 :uint32 height :uint32 (* 4 width)
                                         :uint32 (length pixels) :pointer data)
                           "Writing the PNG's pixels")))
    (com:check-hresult (com:com-call frame +frame-commit+ :int32) "Finishing the frame")
    (com:check-hresult (com:com-call encoder +encoder-commit+ :int32) "Finishing the PNG")
    ;; The stream is at its end: its position is its size. Back to the start, and read it all.
    (cffi:with-foreign-object (position :uint64)
      (com:check-hresult (com:com-call stream +stream-seek+ :int32 :int64 0 :uint32 1 :pointer position)
                         "Measuring the PNG")
      (let ((octets (make-array (cffi:mem-ref position :uint64) :element-type '(unsigned-byte 8))))
        (com:check-hresult (com:com-call stream +stream-seek+ :int32 :int64 0 :uint32 0 :pointer (cffi:null-pointer))
                           "Going back to the PNG's start")
        (cffi:with-pointer-to-vector-data (data octets)
          (cffi:with-foreign-object (read :uint32)
            (com:check-hresult (com:com-call stream +stream-read+ :int32 :pointer data :uint32 (length octets)
                                             :pointer read)
                               "Reading the PNG")))
        octets))))
