(defpackage #:almighty-bolt/text/directwrite/dwrite
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com))
  (:export #:factory
           #:system-collection
           #:with-traps-masked
           #:with-wide-string
           #:wide-to-lisp
           #:localized-string
           #:create-text-format
           #:create-text-layout
           #:set-word-wrapping
           #:+wrap+
           #:+no-wrap+
           #:set-tracking
           #:layout-width
           #:layout-line-lengths
           #:layout-caret-x
           #:layout-index-at-x
           #:draw-layout
           #:*glyphs*
           #:*glyph-fonts*
           #:*xs*
           #:*ys*
           #:*glyph-count*
           #:*run-ascent*
           #:*run-descent*
           #:run-font-face
           #:run-font-size
           #:make-glyph-run-analysis
           #:analysis-bounds
           #:analysis-alpha))

(in-package #:almighty-bolt/text/directwrite/dwrite)

;;; DirectWrite, through COM (see src/platform/windows/com.lisp): the factory, the calls the text
;;; engine makes, and the one object of ours that DirectWrite calls, a text renderer, through which a
;;; laid-out line hands over its glyphs. The slot numbers are from mingw-w64's dwrite.h, dwrite_1.h,
;;; dwrite_2.h and dwrite_3.h; a wrong one calls another method.
;;;
;;; A glyph run names its font as a font face and a size. The text engine's lines and the glyph atlas
;;; name a run's font by a number, a RUN FONT, which stands for the pair (as Core Text's lines name a
;;; CTFont, which is a face at a size): the same face at the same size is always the same number.

(cffi:define-foreign-library dwrite (t "dwrite.dll"))
(cffi:use-foreign-library dwrite)

;;; IDWriteFactory and its later versions
(defconstant +get-system-font-collection+ 3)
(defconstant +create-text-format+ 15)
(defconstant +create-text-layout+ 18)
(defconstant +create-glyph-run-analysis-2+ 30)  ; IDWriteFactory2's
;;; IDWriteTextFormat and IDWriteTextLayout
(defconstant +set-word-wrapping+ 5)
(defconstant +draw+ 58)
(defconstant +get-line-metrics+ 59)
(defconstant +get-metrics+ 60)
(defconstant +hit-test-point+ 64)
(defconstant +hit-test-text-position+ 65)
(defconstant +set-character-spacing+ 69)        ; IDWriteTextLayout1's
;;; IDWriteLocalizedStrings
(defconstant +get-string-length+ 7)
(defconstant +get-string+ 8)
;;; IDWriteFontFace
(defconstant +face-get-metrics+ 8)
;;; IDWriteGlyphRunAnalysis
(defconstant +get-alpha-texture-bounds+ 3)
(defconstant +create-alpha-texture+ 4)

(defconstant +wrap+ 0 "DWRITE_WORD_WRAPPING_WRAP: break between words, and inside one too wide.")
(defconstant +no-wrap+ 1 "DWRITE_WORD_WRAPPING_NO_WRAP.")

(defmacro with-traps-masked (&body body)
  "Run BODY with the floating-point traps masked, as DirectWrite expects of its caller (an x64 SBCL
traps on what the system's code computes on purpose)."
  `(sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
     ,@body))

;;; --- the factory ---

(defvar *factory* nil
  "The process's DirectWrite factory (IDWriteFactory2), made when first asked for.")

(defvar *system-collection* nil
  "The system's font collection, asked for once.")

(defun forget-factory ()
  ;; A saved image starts with none: the pointers were the old process's.
  (setf *factory* nil *system-collection* nil))

(pushnew 'forget-factory sb-ext:*save-hooks*)

(defun factory ()
  "The process's DirectWrite factory, an IDWriteFactory2 (Windows 8.1 and later), shared."
  (or *factory*
      (setf *factory*
            (com:with-guid (iid #x0439fc60 #xca44 #x4994 #x8d #xee #x3a #x9a #xf7 #xb7 #x32 #xec)
              (com:with-out-pointer (out)
                (com:check-hresult (cffi:foreign-funcall "DWriteCreateFactory"
                                                         :int32 0 ; DWRITE_FACTORY_TYPE_SHARED
                                                         :pointer iid :pointer out :int32)
                                   "DWriteCreateFactory")
                (cffi:mem-ref out :pointer))))))

(defun system-collection ()
  "The system's fonts, an IDWriteFontCollection."
  (or *system-collection*
      (setf *system-collection*
            (com:with-out-pointer (out)
              (com:check-hresult (com:com-call (factory) +get-system-font-collection+ :int32
                                               :pointer out :int32 0)
                                 "GetSystemFontCollection")
              (cffi:mem-ref out :pointer)))))

;;; --- strings ---

(defmacro with-wide-string ((pointer units string) &body body)
  "Bind POINTER to STRING in UTF-16, ended by a zero, in foreign memory, and UNITS to the number of
UTF-16 units it has before the zero, for BODY."
  (let ((bytes (gensym "BYTES")))
    `(cffi:with-foreign-string ((,pointer ,bytes) ,string :encoding :utf-16le)
       (let ((,units (1- (floor ,bytes 2))))
         (declare (ignorable ,units))
         ,@body))))

(defun wide-to-lisp (pointer)
  "The string of UTF-16 units at POINTER, ended by a zero."
  (cffi:foreign-string-to-lisp pointer :encoding :utf-16le))

(defun localized-string (strings)
  "The first string of the IDWriteLocalizedStrings STRINGS (for a font's names, the first is the
one in the system's language, or English)."
  (cffi:with-foreign-object (length :uint32)
    (com:check-hresult (com:com-call strings +get-string-length+ :int32 :uint32 0 :pointer length)
                       "IDWriteLocalizedStrings::GetStringLength")
    (let ((units (1+ (cffi:mem-ref length :uint32))))
      (cffi:with-foreign-object (buffer :uint16 units)
        (com:check-hresult (com:com-call strings +get-string+ :int32
                                         :uint32 0 :pointer buffer :uint32 units)
                           "IDWriteLocalizedStrings::GetString")
        (wide-to-lisp buffer)))))

;;; --- formats and layouts ---

(defun create-text-format (family collection weight style stretch size)
  "A new IDWriteTextFormat of the family called FAMILY in COLLECTION (an IDWriteFontCollection, or
null for the system's), at WEIGHT, STYLE and STRETCH (DirectWrite's numbers) and SIZE points."
  (with-wide-string (name units family)
    (with-wide-string (locale units "en-us")
      (com:with-out-pointer (out)
        (com:check-hresult (com:com-call (factory) +create-text-format+ :int32
                                         :pointer name :pointer collection
                                         :int32 weight :int32 style :int32 stretch
                                         :float (float size 1f0) :pointer locale :pointer out)
                           "CreateTextFormat")
        (cffi:mem-ref out :pointer)))))

(defun create-text-layout (format string max-width)
  "A new IDWriteTextLayout of STRING in FORMAT, MAX-WIDTH points wide."
  (with-wide-string (text units string)
    (com:with-out-pointer (out)
      (com:check-hresult (com:com-call (factory) +create-text-layout+ :int32
                                       :pointer text :uint32 units :pointer format
                                       :float (float max-width 1f0) :float 1f6 :pointer out)
                         "CreateTextLayout")
      (cffi:mem-ref out :pointer))))

(defun set-word-wrapping (layout wrapping)
  (com:check-hresult (com:com-call layout +set-word-wrapping+ :int32 :int32 wrapping) "SetWordWrapping"))

(defun set-tracking (layout tracking units)
  "Put TRACKING points of space after each of the first UNITS UTF-16 units of LAYOUT (through
IDWriteTextLayout1, which every layout of Windows 8 and later is)."
  (let ((layout1 (com:with-guid (iid #x9064d822 #x80a7 #x465c #xa9 #x86 #xdf #x65 #xf7 #x8b #x8f #xeb)
                   (com:query-interface layout iid "IDWriteTextLayout1"))))
    (unwind-protect
         ;; The range is a DWRITE_TEXT_RANGE, two 32-bit numbers, passed in one register.
         (com:check-hresult (com:com-call layout1 +set-character-spacing+ :int32
                                          :float 0f0 :float (float tracking 1f0) :float 0f0
                                          :uint64 (ash units 32))
                            "SetCharacterSpacing")
      (com:release layout1))))

(defun layout-width (layout)
  "LAYOUT's width with the space at its end, in points, and the number of lines it has."
  (cffi:with-foreign-object (metrics :uint8 36)
    (com:check-hresult (com:com-call layout +get-metrics+ :int32 :pointer metrics) "GetMetrics")
    (values (cffi:mem-ref metrics :float 12) (cffi:mem-ref metrics :uint32 32))))

(defun layout-line-lengths (layout)
  "The lengths of LAYOUT's lines, in UTF-16 units, as a list, and the baseline of the first."
  (let ((room 16))
    (loop
      (cffi:with-foreign-objects ((metrics :uint8 (* 24 room)) (count :uint32))
        (let ((result (com:com-call layout +get-line-metrics+ :int32
                                    :pointer metrics :uint32 room :pointer count))
              (lines (cffi:mem-ref count :uint32)))
          (if (> lines room)
              (setf room lines)         ; E_NOT_SUFFICIENT_BUFFER: the count says how many
              (progn
                (com:check-hresult result "GetLineMetrics")
                (return (values (loop :for i :below lines
                                      :collect (cffi:mem-ref metrics :uint32 (* 24 i)))
                                (cffi:mem-ref metrics :float 16))))))))))

(defun layout-caret-x (layout position)
  "The x of the caret at the leading edge of the UTF-16 POSITION of LAYOUT."
  (cffi:with-foreign-objects ((x :float) (y :float) (metrics :uint8 36))
    (com:check-hresult (com:com-call layout +hit-test-text-position+ :int32
                                     :uint32 position :int32 0
                                     :pointer x :pointer y :pointer metrics)
                       "HitTestTextPosition")
    (cffi:mem-ref x :float)))

(defun layout-index-at-x (layout x)
  "The UTF-16 position in LAYOUT nearest the point X on its first line."
  (cffi:with-foreign-objects ((trailing :int32) (inside :int32) (metrics :uint8 36))
    (com:check-hresult (com:com-call layout +hit-test-point+ :int32
                                     :float (float x 1f0) :float 0f0
                                     :pointer trailing :pointer inside :pointer metrics)
                       "HitTestPoint")
    (+ (cffi:mem-ref metrics :uint32 0)
       (if (zerop (cffi:mem-ref trailing :int32)) 0 (cffi:mem-ref metrics :uint32 4)))))

;;; --- run fonts ---

(defvar *run-fonts* (make-hash-table :test 'eql)
  "From a font face's address to an alist of its sizes and their run fonts.")

(declaim (type (simple-array t (*)) *run-font-faces*)
         (type (simple-array single-float (*)) *run-font-sizes* *run-font-ascents* *run-font-descents*))
(defvar *run-font-faces* (make-array 64 :initial-element nil))
(defvar *run-font-sizes* (make-array 64 :element-type 'single-float))
(defvar *run-font-ascents* (make-array 64 :element-type 'single-float))
(defvar *run-font-descents* (make-array 64 :element-type 'single-float))
(defvar *run-font-count* 0)

(defun run-font-face (run-font)
  "The IDWriteFontFace of RUN-FONT."
  (aref *run-font-faces* run-font))

(defun run-font-size (run-font)
  "The size of RUN-FONT, in points."
  (aref *run-font-sizes* run-font))

(defun grow (vector length)
  (let ((new (make-array length :element-type (array-element-type vector)
                                :initial-element (if (eq (array-element-type vector) t) nil 0f0))))
    (replace new vector)))

(defun add-run-font (face size)
  "A new run font of FACE at SIZE, which keeps FACE."
  (let ((run-font *run-font-count*))
    (when (= run-font (length *run-font-faces*))
      (let ((length (* 2 run-font)))
        (setf *run-font-faces* (grow *run-font-faces* length)
              *run-font-sizes* (grow *run-font-sizes* length)
              *run-font-ascents* (grow *run-font-ascents* length)
              *run-font-descents* (grow *run-font-descents* length))))
    ;; The run font names the face for as long as the process runs, as the address it is found by.
    (com:com-call face 1 :uint32)
    (cffi:with-foreign-object (metrics :uint8 20)
      (com:com-call face +face-get-metrics+ :void :pointer metrics)
      (let ((em (/ size (cffi:mem-ref metrics :uint16 0))))
        (setf (aref *run-font-ascents* run-font) (* em (cffi:mem-ref metrics :uint16 2))
              (aref *run-font-descents* run-font) (* em (cffi:mem-ref metrics :uint16 4)))))
    (setf (aref *run-font-faces* run-font) face
          (aref *run-font-sizes* run-font) size
          *run-font-count* (1+ run-font))
    run-font))

(defun run-font (face size)
  "The run font of FACE at SIZE. Allocates nothing for one asked for before."
  (declare (type single-float size))
  (let* ((address (cffi:pointer-address face))
         (sizes (gethash address *run-fonts*)))
    (or (loop :for (each-size . run-font) :in sizes
              :when (= each-size size)
                :return run-font)
        (let ((run-font (add-run-font face size)))
          (setf (gethash address *run-fonts*) (acons size run-font sizes))
          run-font))))

;;; --- the text renderer ---
;;;
;;; DrawGlyphRun is given each run of a layout, with where its baseline starts. Its glyphs go into the
;;; scratch arrays below, with their run fonts and positions: x from the start of the line, and y up
;;; from the line's baseline, as Core Text gives them. A run read right to left starts at its right
;;; end and goes left. What goes wrong in a callback is kept and signalled when Draw has returned:
;;; DirectWrite does not stop for a failure the renderer reports, and a non-local exit through its
;;; frames is not allowed.

(declaim (type (simple-array (unsigned-byte 16) (*)) *glyphs*)
         (type (simple-array (unsigned-byte 64) (*)) *glyph-fonts*)
         (type (simple-array single-float (*)) *xs* *ys*)
         (type fixnum *glyph-count*)
         (type single-float *baseline* *run-ascent* *run-descent*))
(defvar *glyphs* (make-array 256 :element-type '(unsigned-byte 16)))
(defvar *glyph-fonts* (make-array 256 :element-type '(unsigned-byte 64)))
(defvar *xs* (make-array 256 :element-type 'single-float))
(defvar *ys* (make-array 256 :element-type 'single-float))
(defvar *glyph-count* 0 "How many glyphs the scratch arrays hold.")
(defvar *baseline* 0f0 "Where the first line's baseline is, from the top of the layout.")
(defvar *run-ascent* 0f0 "The greatest ascent of the fonts of the runs drawn.")
(defvar *run-descent* 0f0 "The greatest descent of the fonts of the runs drawn.")
(defvar *callback-error* nil)

(defun make-room (count)
  (when (> count (length *glyphs*))
    (let ((length (max count (* 2 (length *glyphs*)))))
      (setf *glyphs* (replace (make-array length :element-type '(unsigned-byte 16)) *glyphs*)
            *glyph-fonts* (replace (make-array length :element-type '(unsigned-byte 64)) *glyph-fonts*)
            *xs* (replace (make-array length :element-type 'single-float) *xs*)
            *ys* (replace (make-array length :element-type 'single-float) *ys*)))))

(defun take-glyph-run (x y run)
  "Copy the glyphs of the DWRITE_GLYPH_RUN at RUN, whose baseline starts at X, Y, to the scratch
arrays."
  (declare (type single-float x y))
  (let* ((face (cffi:mem-ref run :pointer 0))
         (size (cffi:mem-ref run :float 8))
         (count (cffi:mem-ref run :uint32 12))
         (indices (cffi:mem-ref run :pointer 16))
         (advances (cffi:mem-ref run :pointer 24))
         (offsets (cffi:mem-ref run :pointer 32))
         (right-to-left (oddp (cffi:mem-ref run :uint32 44)))
         (run-font (run-font face size))
         (start *glyph-count*)
         (pen x)
         (up (- *baseline* y)))
    (declare (type single-float pen up) (type fixnum start count))
    (make-room (+ start count))
    (setf *run-ascent* (max *run-ascent* (aref *run-font-ascents* run-font))
          *run-descent* (max *run-descent* (aref *run-font-descents* run-font)))
    (dotimes (i count)
      (let ((advance (cffi:mem-aref advances :float i))
            (along (if (cffi:null-pointer-p offsets) 0f0 (cffi:mem-aref offsets :float (* 2 i))))
            (rise (if (cffi:null-pointer-p offsets) 0f0 (cffi:mem-aref offsets :float (1+ (* 2 i))))))
        (declare (type single-float advance along rise))
        (when right-to-left
          (decf pen advance))
        (setf (aref *glyphs* (+ start i)) (cffi:mem-aref indices :uint16 i)
              (aref *glyph-fonts* (+ start i)) run-font
              (aref *xs* (+ start i)) (if right-to-left (- pen along) (+ pen along))
              (aref *ys* (+ start i)) (+ up rise))
        (unless right-to-left
          (incf pen advance))))
    (setf *glyph-count* (+ start count))))

(defconstant +s-ok+ 0)
(defconstant +e-fail+ (- #x80004005 #x100000000))
(defconstant +e-nointerface+ (- #x80004002 #x100000000))

(cffi:defcallback renderer-query-interface :int32 ((this :pointer) (iid :pointer) (out :pointer))
  ;; IUnknown, IDWritePixelSnapping and IDWriteTextRenderer, told apart by their first 32 bits.
  (if (member (cffi:mem-ref iid :uint32) '(#x00000000 #xeaf3a2da #xef8a8135))
      (progn (setf (cffi:mem-ref out :pointer) this) +s-ok+)
      (progn (setf (cffi:mem-ref out :pointer) (cffi:null-pointer)) +e-nointerface+)))

;;; The renderer is one static object, never freed, so it is not counted.
(cffi:defcallback renderer-add-ref :uint32 ((this :pointer))
  (declare (ignore this))
  1)

(cffi:defcallback renderer-release :uint32 ((this :pointer))
  (declare (ignore this))
  1)

;;; Positions are not snapped to pixels: they are in points, and the draw code puts each glyph on a
;;; whole pixel itself, as on macOS.
(cffi:defcallback renderer-is-pixel-snapping-disabled :int32 ((this :pointer) (context :pointer)
                                                               (disabled :pointer))
  (declare (ignore this context))
  (setf (cffi:mem-ref disabled :int32) 1)
  +s-ok+)

(cffi:defcallback renderer-get-current-transform :int32 ((this :pointer) (context :pointer)
                                                          (matrix :pointer))
  (declare (ignore this context))
  (dotimes (i 6)
    (setf (cffi:mem-aref matrix :float i) (if (member i '(0 3)) 1f0 0f0)))
  +s-ok+)

(cffi:defcallback renderer-get-pixels-per-dip :int32 ((this :pointer) (context :pointer)
                                                       (pixels :pointer))
  (declare (ignore this context))
  (setf (cffi:mem-ref pixels :float) 1f0)
  +s-ok+)

(cffi:defcallback renderer-draw-glyph-run :int32 ((this :pointer) (context :pointer)
                                                   (x :float) (y :float) (mode :int32)
                                                   (run :pointer) (description :pointer)
                                                   (effect :pointer))
  (declare (ignore this context mode description effect))
  (handler-case (progn (take-glyph-run x y run) +s-ok+)
    (error (condition)
      (setf *callback-error* condition)
      +e-fail+)))

;;; Underlines, strikethroughs and inline objects: a layout of ours has none.
(cffi:defcallback renderer-draw-nothing :int32 ((this :pointer))
  (declare (ignore this))
  +s-ok+)

(defvar *renderer* nil "The text renderer object, made when first used.")

(defun forget-renderer ()
  (setf *renderer* nil))

(pushnew 'forget-renderer sb-ext:*save-hooks*)

(defun renderer ()
  (or *renderer*
      (let ((table (cffi:foreign-alloc :pointer :count 10))
            (object (cffi:foreign-alloc :pointer)))
        (loop :for callback :in (list (cffi:callback renderer-query-interface)
                                      (cffi:callback renderer-add-ref)
                                      (cffi:callback renderer-release)
                                      (cffi:callback renderer-is-pixel-snapping-disabled)
                                      (cffi:callback renderer-get-current-transform)
                                      (cffi:callback renderer-get-pixels-per-dip)
                                      (cffi:callback renderer-draw-glyph-run)
                                      (cffi:callback renderer-draw-nothing)
                                      (cffi:callback renderer-draw-nothing)
                                      (cffi:callback renderer-draw-nothing))
              :for i :from 0
              :do (setf (cffi:mem-aref table :pointer i) callback))
        (setf (cffi:mem-ref object :pointer) table
              *renderer* object))))

(defun draw-layout (layout baseline)
  "Put the glyphs of LAYOUT, whose first baseline is BASELINE from its top, in the scratch arrays:
*GLYPH-COUNT* of them, in *GLYPHS*, *GLYPH-FONTS*, *XS* and *YS*; and the greatest ascent and descent
of their fonts in *RUN-ASCENT* and *RUN-DESCENT*. Not for two threads at once."
  (setf *glyph-count* 0
        *baseline* (float baseline 1f0)
        *run-ascent* 0f0
        *run-descent* 0f0
        *callback-error* nil)
  (com:check-hresult (com:com-call layout +draw+ :int32 :pointer (cffi:null-pointer)
                                   :pointer (renderer) :float 0f0 :float 0f0)
                     "IDWriteTextLayout::Draw")
  (when *callback-error*
    (let ((condition *callback-error*))
      (setf *callback-error* nil)
      (error condition)))
  *glyph-count*)

;;; --- rasterizing ---

(defun make-glyph-run-analysis (run-font glyph scale)
  "A new IDWriteGlyphRunAnalysis of GLYPH of RUN-FONT, with its origin at 0, 0, at SCALE pixels a
point: antialiased in grey (not ClearType, whose colours depend on what is under the text), in both
directions, and not fitted to the pixel grid, so that a glyph is the same shape at every scale, as
on macOS."
  (cffi:with-foreign-objects ((run :uint8 48) (index :uint16) (advance :float) (matrix :float 6)
                              (out :pointer))
    (setf (cffi:mem-ref index :uint16) glyph
          (cffi:mem-ref advance :float) 0f0
          (cffi:mem-ref run :pointer 0) (run-font-face run-font)
          (cffi:mem-ref run :float 8) (run-font-size run-font)
          (cffi:mem-ref run :uint32 12) 1
          (cffi:mem-ref run :pointer 16) index
          (cffi:mem-ref run :pointer 24) advance
          (cffi:mem-ref run :pointer 32) (cffi:null-pointer)
          (cffi:mem-ref run :int32 40) 0
          (cffi:mem-ref run :uint32 44) 0
          (cffi:mem-ref out :pointer) (cffi:null-pointer))
    (loop :for value :in (list scale 0f0 0f0 scale 0f0 0f0)
          :for i :from 0
          :do (setf (cffi:mem-aref matrix :float i) (float value 1f0)))
    (com:check-hresult (com:com-call (factory) +create-glyph-run-analysis-2+ :int32
                                     :pointer run :pointer matrix
                                     :int32 5      ; DWRITE_RENDERING_MODE_NATURAL_SYMMETRIC
                                     :int32 0      ; DWRITE_MEASURING_MODE_NATURAL
                                     :int32 1      ; DWRITE_GRID_FIT_MODE_DISABLED
                                     :int32 1      ; DWRITE_TEXT_ANTIALIAS_MODE_GRAYSCALE
                                     :float 0f0 :float 0f0 :pointer out)
                       "CreateGlyphRunAnalysis")
    (cffi:mem-ref out :pointer)))

(defun analysis-bounds (analysis)
  "The box of the pixels ANALYSIS covers, from its origin (y down): left, top, right and bottom."
  (cffi:with-foreign-object (rect :int32 4)
    (com:check-hresult (com:com-call analysis +get-alpha-texture-bounds+ :int32
                                     :int32 0 :pointer rect) ; DWRITE_TEXTURE_ALIASED_1x1
                       "GetAlphaTextureBounds")
    (values (cffi:mem-aref rect :int32 0) (cffi:mem-aref rect :int32 1)
            (cffi:mem-aref rect :int32 2) (cffi:mem-aref rect :int32 3))))

(defun analysis-alpha (analysis left top right bottom pixels pixel-width x y)
  "Write the coverage of the box LEFT, TOP, RIGHT, BOTTOM of ANALYSIS (a byte a pixel) into PIXELS,
rows PIXEL-WIDTH bytes long, with the box's top left at X, Y."
  (let ((width (- right left)) (height (- bottom top)))
    (cffi:with-foreign-objects ((rect :int32 4) (alpha :uint8 (* width height)))
      (loop :for value :in (list left top right bottom)
            :for i :from 0
            :do (setf (cffi:mem-aref rect :int32 i) value))
      (com:check-hresult (com:com-call analysis +create-alpha-texture+ :int32
                                       :int32 0 :pointer rect :pointer alpha
                                       :uint32 (* width height))
                         "CreateAlphaTexture")
      (dotimes (row height)
        (dotimes (column width)
          (setf (aref pixels (+ x column (* pixel-width (+ y row))))
                (cffi:mem-aref alpha :uint8 (+ column (* width row))))))
      pixels)))
