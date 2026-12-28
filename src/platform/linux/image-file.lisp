(defpackage #:almighty-bolt/platform/linux/image-file
  (:use #:cl)
  (:local-nicknames (#:image #:almighty-bolt/image)
                    (#:posix #:almighty-bolt/platform/linux/posix))
  (:export #:load-image))

(in-package #:almighty-bolt/platform/linux/image-file)

;;; Reading an image file with gdk-pixbuf, which every desktop Linux has: PNG, JPEG, GIF (its first
;;; frame), TIFF, BMP, ICO, and WebP and SVG where their loaders are installed. gdk-pixbuf does not
;;; convert colours to sRGB, so a file in another colour space is drawn with its numbers as they are.

(cffi:define-foreign-library gdk-pixbuf (:unix "libgdk_pixbuf-2.0.so.0"))
(cffi:use-foreign-library gdk-pixbuf)

(cffi:defcfun ("gdk_pixbuf_new_from_file" pixbuf-new-from-file) :pointer (path :string) (error :pointer))
(cffi:defcfun ("gdk_pixbuf_get_width" pixbuf-width) :int (pixbuf :pointer))
(cffi:defcfun ("gdk_pixbuf_get_height" pixbuf-height) :int (pixbuf :pointer))
(cffi:defcfun ("gdk_pixbuf_get_n_channels" pixbuf-channels) :int (pixbuf :pointer))
(cffi:defcfun ("gdk_pixbuf_get_rowstride" pixbuf-row-stride) :int (pixbuf :pointer))
(cffi:defcfun ("gdk_pixbuf_read_pixels" pixbuf-pixels) :pointer (pixbuf :pointer))
(cffi:defcfun ("g_object_unref" g-object-unref) :void (object :pointer))
(cffi:defcfun ("g_error_free" g-error-free) :void (error :pointer))

(defun read-pixbuf (path)
  "The GdkPixbuf of the file at PATH, which the caller unrefs, or an error with what the loader says."
  (cffi:with-foreign-object (slot :pointer)
    (setf (cffi:mem-ref slot :pointer) (cffi:null-pointer))
    (let ((pixbuf (pixbuf-new-from-file path slot)))
      (when (cffi:null-pointer-p pixbuf)
        (let ((failure (cffi:mem-ref slot :pointer)))
          (if (cffi:null-pointer-p failure)
              (error "The file ~a is not an image that can be read." path)
              ;; GError: a domain, a code, and at 8 the message.
              (let ((message (cffi:foreign-string-to-lisp (cffi:mem-ref failure :pointer 8))))
                (g-error-free failure)
                (error "The file ~a is not an image that can be read: ~a" path message)))))
      pixbuf)))

(defun load-image (path &key scale)
  "The image in the file at PATH, as MAKE-IMAGE makes one. SCALE is how many pixels it has to a
point; by default 2 if the file's name ends in @2x, 3 if in @3x, and otherwise 1."
  (let ((file (probe-file path)))
    (unless file
      (error "There is no image file ~a." path))
    (when scale
      (check-type scale (real (0))))
    (posix:with-traps-masked
      (let ((pixbuf (read-pixbuf (uiop:native-namestring file))))
        (unwind-protect
             (let* ((width (pixbuf-width pixbuf))
                    (height (pixbuf-height pixbuf))
                    (channels (pixbuf-channels pixbuf))
                    (stride (pixbuf-row-stride pixbuf))
                    (source (pixbuf-pixels pixbuf))
                    (pixels (make-array (* 4 width height) :element-type '(unsigned-byte 8)
                                                           :initial-element 255)))
               ;; Rows of red, green, blue and, with four channels, alpha, not multiplied by it.
               (dotimes (y height)
                 (dotimes (x width)
                   (let ((from (+ (* y stride) (* x channels)))
                         (to (* 4 (+ (* y width) x))))
                     (dotimes (channel channels)
                       (setf (aref pixels (+ to channel))
                             (cffi:mem-ref source :uint8 (+ from channel)))))))
               (image:make-image width height pixels :scale (or scale (image:scale-from-name file))))
          (g-object-unref pixbuf))))))
