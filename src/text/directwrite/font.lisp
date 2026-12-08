(defpackage #:almighty-bolt/text/directwrite/font
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com)
                    (#:dwrite #:almighty-bolt/text/directwrite/dwrite))
  (:export #:font
           #:make-font
           #:system-font
           #:font-name
           #:font-size
           #:font-weight
           #:font-tracking
           #:font-face-name
           #:font-format
           #:weight-number
           #:load-font-file
           #:font-ascent
           #:font-descent
           #:font-leading
           #:font-line-height
           #:font-lines
           #:font-older-lines))

(in-package #:almighty-bolt/text/directwrite/font)

;;; A font at a size, over DirectWrite: the same API as the Core Text one (src/text/font.lisp), so
;;; that the host, the draw code and the tests ask both alike. It wraps a text format of exactly one
;;; face of a family, which lines are laid out in, and caches the lines shaped with it (see the line
;;; module). The face is chosen here, as on macOS, and not left to DirectWrite's matching, so that
;;; which face a name and a weight give is the same rule on both: the upright face of the family
;;; nearest the weight, of the family's usual width, and never one DirectWrite would make by slanting
;;; or emboldening another.
;;;
;;; Fonts are never released; they live as long as the process.

(defconstant +get-font-family-count+ 3)
(defconstant +get-font-family+ 4)
(defconstant +find-family-name+ 5)
(defconstant +get-font-count+ 4)
(defconstant +get-font+ 5)
(defconstant +get-family-names+ 6)
(defconstant +get-weight+ 4)
(defconstant +get-stretch+ 5)
(defconstant +get-style+ 6)
(defconstant +get-informational-strings+ 9)
(defconstant +get-simulations+ 10)
(defconstant +font-get-metrics+ 11)

(defconstant +style-normal+ 0)
(defconstant +stretch-normal+ 5)
(defconstant +postscript-name+ 17 "DWRITE_INFORMATIONAL_STRING_POSTSCRIPT_NAME.")

(defstruct (font (:constructor %make-font))
  (name "" :type string :read-only t)
  (size 0f0 :type single-float :read-only t)
  ;; How heavy it is, 1 to 1000 as CSS has it (400 regular, 700 bold), as asked for; and the points
  ;; of space after each character.
  (weight 400 :type (integer 1 1000) :read-only t)
  (tracking 0f0 :type single-float :read-only t)
  ;; The IDWriteTextFormat lines are laid out in, and the IDWriteFont of its face.
  (format nil :read-only t)
  (dwrite-font nil :read-only t)
  (ascent 0f0 :type single-float :read-only t)
  (descent 0f0 :type single-float :read-only t)
  (leading 0f0 :type single-float :read-only t)
  ;; The lines shaped with this font, in two generations (see GET-LINE in the line module): the
  ;; ones used lately, and the ones before them.
  (lines (make-hash-table :test 'equal))
  (older-lines (make-hash-table :test 'equal)))

(defparameter +weights+
  '((:thin 100) (:extra-light 200) (:light 300) (:regular 400) (:medium 500) (:semibold 600)
    (:bold 700) (:extra-bold 800) (:black 900))
  "The weights by name, as CSS numbers them.")

(defun weight-number (weight)
  "WEIGHT as a number from 1 to 1000: a number, or one of the names of +WEIGHTS+ (NIL is
regular)."
  (cond ((null weight) 400)
        ((and (integerp weight) (<= 1 weight 1000)) weight)
        ((second (assoc weight +weights+)))
        (t (error "~s is not a weight: a number from 1 to 1000 (400 is regular, 700 bold), or one ~
                   of ~{~(~s~)~^, ~}." weight (mapcar #'first +weights+)))))

;;; --- the fonts loaded from files ---

(defvar *loaded-collection* nil
  "The fonts loaded from files, as an IDWriteFontCollection1, or NIL before the first.")

(defvar *font-set-builder* nil
  "The IDWriteFontSetBuilder1 every file loaded is added to, which *LOADED-COLLECTION* is made from.")

(defun forget-loaded-fonts ()
  (setf *loaded-collection* nil *font-set-builder* nil))

(pushnew 'forget-loaded-fonts sb-ext:*save-hooks*)

;;; --- families and faces ---

(defun find-family (collection name)
  "The IDWriteFontFamily called NAME in COLLECTION, which the caller releases, or NIL."
  (cffi:with-foreign-objects ((index :uint32) (exists :int32))
    (dwrite:with-wide-string (wide units name)
      (com:check-hresult (com:com-call collection +find-family-name+ :int32
                                       :pointer wide :pointer index :pointer exists)
                         "FindFamilyName"))
    (unless (zerop (cffi:mem-ref exists :int32))
      (com:with-out-pointer (out)
        (com:check-hresult (com:com-call collection +get-font-family+ :int32
                                         :uint32 (cffi:mem-ref index :uint32) :pointer out)
                           "GetFontFamily")
        (cffi:mem-ref out :pointer)))))

(defun family-faces (family)
  "The IDWriteFonts of FAMILY that are faces of their own (not slanted or emboldened by DirectWrite),
which the caller releases."
  (loop :for i :below (com:com-call family +get-font-count+ :uint32)
        :for face := (com:with-out-pointer (out)
                       (com:check-hresult (com:com-call family +get-font+ :int32 :uint32 i :pointer out)
                                          "GetFont")
                       (cffi:mem-ref out :pointer))
        :if (zerop (com:com-call face +get-simulations+ :int32))
          :collect face
        :else
          :do (com:release face)))

(defun nearest-face (faces weight)
  "Of FACES, the upright one nearest WEIGHT among those nearest the usual width; if none is upright,
the one nearest among all."
  (let ((upright (remove-if-not (lambda (face) (= (com:com-call face +get-style+ :int32) +style-normal+))
                                faces))
        (best nil)
        (distance 0))
    (dolist (face (or upright faces) best)
      ;; The width first (a step in width outweighs any in weight), then the weight.
      (let ((d (+ (* 10000 (abs (- (com:com-call face +get-stretch+ :int32) +stretch-normal+)))
                  (abs (- (com:com-call face +get-weight+ :int32) weight)))))
        (when (or (null best) (< d distance))
          (setf best face distance d))))))

(defun system-ui-family ()
  "The name of the family the system draws its own text in (the message font: Segoe UI)."
  (cffi:with-foreign-object (metrics :uint8 504)
    (setf (cffi:mem-ref metrics :uint32 0) 504)  ; NONCLIENTMETRICSW, its own size first
    (if (zerop (cffi:foreign-funcall "SystemParametersInfoW" :uint32 #x29 ; SPI_GETNONCLIENTMETRICS
                                     :uint32 504 :pointer metrics :uint32 0 :int32))
        "Segoe UI"
        ;; lfMessageFont's lfFaceName.
        (dwrite:wide-to-lisp (cffi:inc-pointer metrics 436)))))

(defparameter *monospaced-families* '("Cascadia Mono" "Consolas")
  "The families \"System Mono\" is, the first the system has: Cascadia Mono, the monospaced design of
Windows 11 (with weights from extra-light to bold), and Consolas, which every Windows since Vista
has.")

(defparameter *substitutes*
  `(("Helvetica" "Arial") ("Helvetica Neue" "Arial") ("Arial" "Helvetica")
    ("Menlo" ,@*monospaced-families*) ("Monaco" ,@*monospaced-families*)
    ("SF Mono" ,@*monospaced-families*) ("Courier" "Courier New") ("Times" "Times New Roman")
    ("Lucida Grande" "Segoe UI"))
  "For a family Windows does not have that macOS does, the families to use instead, the first the
system has: those whose letters have the same widths (Arial is Helvetica's), or at least the same
kind (a monospaced one for Menlo). The library's own theme and many apps name macOS's fonts, and a
font the system lacks would otherwise be the system's, which is not monospaced.")

(defun resolve-family (name)
  "The family NAME stands for, and the collection it is in, as an IDWriteFontFamily the caller
releases: one loaded from a file before one of the system's; the system's own font for \"System\"
and a monospaced one for \"System Mono\"; for a name the system lacks, one of its *SUBSTITUTES*;
the system's own font when there is none of those."
  (flet ((find-it (name)
           (let ((loaded (and *loaded-collection* (find-family *loaded-collection* name))))
             (if loaded
                 (values loaded *loaded-collection*)
                 (let ((family (find-family (dwrite:system-collection) name)))
                   (and family (values family (cffi:null-pointer))))))))
    (cond ((string-equal name "System")
           (find-it (system-ui-family)))
          ((string-equal name "System Mono")
           (loop :for each :in *monospaced-families*
                 :do (multiple-value-bind (family collection) (find-it each)
                       (when family (return (values family collection))))
                 :finally (return (find-it (system-ui-family)))))
          (t
           (multiple-value-bind (family collection) (find-it name)
             (if family
                 (values family collection)
                 (loop :for each :in (rest (assoc name *substitutes* :test #'string-equal))
                       :do (multiple-value-bind (family collection) (find-it each)
                             (when family (return (values family collection))))
                       :finally (return (find-it (system-ui-family))))))))))

(defun family-name (family)
  "The name of FAMILY."
  (com:with-out-pointer (out)
    (com:check-hresult (com:com-call family +get-family-names+ :int32 :pointer out) "GetFamilyNames")
    (let ((names (cffi:mem-ref out :pointer)))
      (prog1 (dwrite:localized-string names)
        (com:release names)))))

(defun make-font (name size &optional weight (tracking 0))
  "The font called NAME (such as \"Segoe UI\" or \"Consolas\") at SIZE points, of WEIGHT (a number from
1 to 1000, or a name such as :regular, :medium or :bold: see WEIGHT-NUMBER), with TRACKING points of
space after each character. The face is the upright one of NAME's family whose weight is nearest
WEIGHT; if the system has no font called NAME, it is the system's own font. \"System\" is the font
Windows draws its own text in, and \"System Mono\" a monospaced one (see *MONOSPACED-FAMILIES*)."
  (let ((weight (weight-number weight)))
    (dwrite:with-traps-masked
      (multiple-value-bind (family collection) (resolve-family name)
        (let* ((faces (family-faces family))
               (face (nearest-face faces weight)))
          (dolist (other faces)
            (unless (eq other face) (com:release other)))
          (unwind-protect
               (cffi:with-foreign-object (metrics :uint8 20)
                 (com:com-call face +font-get-metrics+ :void :pointer metrics)
                 (let ((em (/ (float size 1f0) (cffi:mem-ref metrics :uint16 0))))
                   (%make-font :name name
                               :size (float size 1f0)
                               :weight weight
                               :tracking (float tracking 1f0)
                               ;; Exactly the face chosen: its own weight, slant and width.
                               :format (dwrite:create-text-format
                                        (family-name family) collection
                                        (com:com-call face +get-weight+ :int32)
                                        (com:com-call face +get-style+ :int32)
                                        (com:com-call face +get-stretch+ :int32)
                                        size)
                               :dwrite-font face
                               :ascent (* em (cffi:mem-ref metrics :uint16 2))
                               :descent (* em (cffi:mem-ref metrics :uint16 4))
                               :leading (* em (cffi:mem-ref metrics :int16 6)))))
            (com:release family)))))))

(defun font-face-name (font)
  "The PostScript name of the face FONT is drawn in, such as \"SegoeUI-Semibold\"."
  (cffi:with-foreign-object (exists :int32)
    (com:with-out-pointer (out)
      (com:check-hresult (com:com-call (font-dwrite-font font) +get-informational-strings+ :int32
                                       :int32 +postscript-name+ :pointer out :pointer exists)
                         "GetInformationalStrings")
      (let ((strings (cffi:mem-ref out :pointer)))
        (if (zerop (cffi:mem-ref exists :int32))
            ""
            (prog1 (dwrite:localized-string strings)
              (com:release strings)))))))

(defun system-font (size)
  "The system user interface font at SIZE points."
  (make-font "System" size))

(defun font-line-height (font)
  "The distance between baselines: ascent, descent and leading."
  (+ (font-ascent font) (font-descent font) (font-leading font)))

;;; --- fonts from files ---

(defun factory5 ()
  "The factory as an IDWriteFactory5 (Windows 10 1703 and later), which the caller releases."
  (com:with-guid (iid #x958db99a #xbe2a #x4f09 #xaf #x7d #x65 #x18 #x98 #x03 #xd1 #xd3)
    (com:query-interface (dwrite:factory) iid "IDWriteFactory5")))

(defun new-font-set-builder (factory5)
  (com:with-out-pointer (out)
    (com:check-hresult (com:com-call factory5 43 :int32 :pointer out) "CreateFontSetBuilder")
    (cffi:mem-ref out :pointer)))

(defun collection-of (factory5 builder)
  "A new IDWriteFontCollection1 of the fonts added to BUILDER."
  (com:with-out-pointer (set)
    (com:check-hresult (com:com-call builder 6 :int32 :pointer set) "CreateFontSet")
    (unwind-protect
         (com:with-out-pointer (out)
           (com:check-hresult (com:com-call factory5 37 :int32 :pointer (cffi:mem-ref set :pointer)
                                            :pointer out)
                              "CreateFontCollectionFromFontSet")
           (cffi:mem-ref out :pointer))
      (com:release (cffi:mem-ref set :pointer)))))

(defun collection-families (collection)
  "The names of the families of COLLECTION."
  (loop :for i :below (com:com-call collection +get-font-family-count+ :uint32)
        :collect (com:with-out-pointer (out)
                   (com:check-hresult (com:com-call collection +get-font-family+ :int32
                                                    :uint32 i :pointer out)
                                      "GetFontFamily")
                   (let ((family (cffi:mem-ref out :pointer)))
                     (prog1 (family-name family)
                       (com:release family))))))

(defun load-font-file (path)
  "Make the fonts in the file at PATH (a .ttf, .otf or .ttc) ones that this process can ask for by
name, as if they were installed, until it ends; nothing is installed for the person. Returns the
names of their families, as a font is asked for by. A file loaded already is loaded again without
complaint. Load a font before the window first asks for it: a window keeps the fonts it was given,
and one it asked for by a name it did not have then is the system font."
  (let ((file (probe-file path)))
    (unless file
      (error "There is no font file ~a." path))
    (dwrite:with-traps-masked
      (let ((factory5 (factory5)))
        (unwind-protect
             (let ((font-file (com:with-out-pointer (out)
                                (dwrite:with-wide-string (wide units (uiop:native-namestring file))
                                  (com:check-hresult (com:com-call factory5 7 :int32 ; CreateFontFileReference
                                                                   :pointer wide :pointer (cffi:null-pointer)
                                                                   :pointer out)
                                                     (format nil "Loading the font file ~a" (namestring file))))
                                (cffi:mem-ref out :pointer)))
                   (alone (new-font-set-builder factory5)))
               (unwind-protect
                    (progn
                      ;; The file's own families, from a collection of it alone.
                      (com:check-hresult (com:com-call alone 7 :int32 :pointer font-file)
                                         (format nil "The fonts in ~a could not be loaded" (namestring file)))
                      (let* ((own (collection-of factory5 alone))
                             (families (prog1 (collection-families own) (com:release own))))
                        ;; And the collection of every file loaded, which fonts are looked for in.
                        (unless *font-set-builder*
                          (setf *font-set-builder* (new-font-set-builder factory5)))
                        (com:check-hresult (com:com-call *font-set-builder* 7 :int32 :pointer font-file)
                                           "AddFontFile")
                        (let ((old *loaded-collection*))
                          (setf *loaded-collection* (collection-of factory5 *font-set-builder*))
                          ;; Text formats made from the old one keep it themselves.
                          (com:release old))
                        (remove-duplicates families :test #'string= :from-end t)))
                 (com:release alone)
                 (com:release font-file)))
          (com:release factory5))))))
