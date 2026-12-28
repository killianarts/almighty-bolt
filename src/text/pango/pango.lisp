(defpackage #:almighty-bolt/text/pango/pango
  (:use #:cl)
  (:local-nicknames (#:posix #:almighty-bolt/platform/linux/posix))
  (:export #:with-text-lock
           #:+scale+
           #:+glyph-empty+
           #:+glyph-unknown+
           #:+wrap-word-char+
           ;; the shared objects
           #:font-map
           #:context
           #:fonts-changed
           #:ft-library
           ;; GObject
           #:g-object-unref
           ;; Pango
           #:pango-font-description-new
           #:pango-font-description-set-family
           #:pango-font-description-set-weight
           #:pango-font-description-set-style
           #:pango-font-description-set-stretch
           #:pango-font-description-set-absolute-size
           #:pango-layout-new
           #:pango-layout-set-text
           #:pango-layout-set-font-description
           #:pango-layout-set-width
           #:pango-layout-set-wrap
           #:pango-layout-get-line-count
           #:pango-layout-index-to-pos
           #:pango-layout-line-x-to-index
           #:set-layout-attributes
           #:layout-line
           #:line-start-index
           #:line-runs
           #:list-data
           #:list-next
           #:run-item
           #:run-glyphs
           #:run-start-x-offset
           #:run-end-x-offset
           #:item-font
           #:glyphs-count
           #:glyphs-infos
           #:+glyph-info-bytes+
           ;; run fonts
           #:run-font
           #:load-run-font
           #:run-font-record
           #:run-font-file
           #:run-font-index
           #:run-font-size
           #:run-font-coordinates
           #:run-font-face-name
           #:run-font-ascent
           #:run-font-descent
           #:run-font-leading
           #:run-font-ft-face
           ;; FreeType
           #:sized-face
           #:face-scalable-p
           #:face-glyph
           #:ft-load-glyph
           #:ft-render-glyph
           #:slot-bitmap-rows
           #:slot-bitmap-width
           #:slot-bitmap-pitch
           #:slot-bitmap-buffer
           #:slot-bitmap-pixel-mode
           #:slot-bitmap-left
           #:slot-bitmap-top
           #:face-pixels-per-em
           #:+load-no-hinting+
           #:+load-no-bitmap+
           #:+load-color+
           #:+pixel-mode-gray+
           #:+pixel-mode-bgra+
           ;; Fontconfig
           #:pattern-string
           #:pattern-integer
           #:pattern-boolean
           #:add-font-file
           #:list-faces
           #:generic-family
           #:fc-weight-to-opentype))

(in-package #:almighty-bolt/text/pango/pango)

;;; Pango, over its FreeType and Fontconfig backend (PangoFT2), which draws into no window system's
;;; surface: it shapes and lays out text, and FreeType draws each glyph. These are the runtime
;;; libraries every desktop Linux has; nothing is compiled. The offsets of the C structures' fields
;;; are those of the headers of Pango 1.56, GLib 2.88 and FreeType 2.14 on an LP64 system; the
;;; libraries keep their public structures as they are from one version to the next.
;;;
;;; The glyphs of a shaped line name their font as a PangoFont. The text engine's lines and the glyph
;;; atlas name it by a number, a RUN FONT, which stands for a face at a size: the same face at the
;;; same size is always the same number.

(cffi:define-foreign-library gobject (:unix "libgobject-2.0.so.0"))
(cffi:define-foreign-library pango (:unix "libpango-1.0.so.0"))
(cffi:define-foreign-library pangoft2 (:unix "libpangoft2-1.0.so.0"))
(cffi:define-foreign-library harfbuzz (:unix "libharfbuzz.so.0"))
(cffi:define-foreign-library fontconfig (:unix "libfontconfig.so.1"))
(cffi:define-foreign-library freetype (:unix "libfreetype.so.6"))
(cffi:use-foreign-library gobject)
(cffi:use-foreign-library pango)
(cffi:use-foreign-library pangoft2)
(cffi:use-foreign-library harfbuzz)
(cffi:use-foreign-library fontconfig)
(cffi:use-foreign-library freetype)

(defconstant +scale+ 1024 "PANGO_SCALE: Pango's units in one of ours, a point.")
(defconstant +glyph-empty+ #x0FFFFFFF "PANGO_GLYPH_EMPTY: a glyph that draws nothing and is nothing.")
(defconstant +glyph-unknown+ #x10000000 "PANGO_GLYPH_UNKNOWN_FLAG: a character no font has.")
(defconstant +wrap-word-char+ 2 "PANGO_WRAP_WORD_CHAR: break between words, and inside one too wide.")

;;; --- threads ---

;; A window's thread lays text out and draws its glyphs, and any other may measure text or load a
;; font. Neither Pango's objects nor a FreeType face may be used from two threads at once, and the
;; engine's caches are ordinary tables, so whatever touches any of them holds this.
(defvar *lock* (sb-thread:make-mutex :name "Pango"))

(defmacro with-text-lock (&body body)
  "Run BODY while no other thread is in the text engine. It may be entered again from inside."
  `(sb-thread:with-recursive-lock (*lock*)
     ,@body))

;;; --- GObject ---

(cffi:defcfun ("g_object_ref" g-object-ref) :pointer (object :pointer))
(cffi:defcfun ("g_object_unref" g-object-unref) :void (object :pointer))

;;; --- Pango ---

(cffi:defcfun ("pango_ft2_font_map_new" pango-ft2-font-map-new) :pointer)
(cffi:defcfun ("pango_ft2_font_map_set_resolution" pango-ft2-font-map-set-resolution) :void
  (map :pointer) (x :double) (y :double))
(cffi:defcfun ("pango_fc_font_map_set_default_substitute" pango-fc-font-map-set-default-substitute) :void
  (map :pointer) (function :pointer) (data :pointer) (destroy :pointer))
(cffi:defcfun ("pango_fc_font_map_config_changed" pango-fc-font-map-config-changed) :void (map :pointer))
(cffi:defcfun ("pango_fc_font_get_pattern" pango-fc-font-get-pattern) :pointer (font :pointer))
(cffi:defcfun ("pango_font_map_create_context" pango-font-map-create-context) :pointer (map :pointer))
(cffi:defcfun ("pango_context_set_round_glyph_positions" pango-context-set-round-glyph-positions) :void
  (context :pointer) (round :int))
(cffi:defcfun ("pango_context_load_font" pango-context-load-font) :pointer
  (context :pointer) (description :pointer))
(cffi:defcfun ("pango_font_get_hb_font" pango-font-get-hb-font) :pointer (font :pointer))
(cffi:defcfun ("pango_font_description_new" pango-font-description-new) :pointer)
(cffi:defcfun ("pango_font_description_free" pango-font-description-free) :void (description :pointer))
(cffi:defcfun ("pango_font_description_set_family" pango-font-description-set-family) :void
  (description :pointer) (family :string))
(cffi:defcfun ("pango_font_description_set_weight" pango-font-description-set-weight) :void
  (description :pointer) (weight :int))
(cffi:defcfun ("pango_font_description_set_style" pango-font-description-set-style) :void
  (description :pointer) (style :int))
(cffi:defcfun ("pango_font_description_set_stretch" pango-font-description-set-stretch) :void
  (description :pointer) (stretch :int))
(cffi:defcfun ("pango_font_description_set_absolute_size" pango-font-description-set-absolute-size) :void
  (description :pointer) (size :double))
(cffi:defcfun ("pango_layout_new" pango-layout-new) :pointer (context :pointer))
(cffi:defcfun ("pango_layout_set_text" pango-layout-set-text) :void
  (layout :pointer) (text :pointer) (length :int))
(cffi:defcfun ("pango_layout_set_font_description" pango-layout-set-font-description) :void
  (layout :pointer) (description :pointer))
(cffi:defcfun ("pango_layout_set_width" pango-layout-set-width) :void (layout :pointer) (width :int))
(cffi:defcfun ("pango_layout_set_wrap" pango-layout-set-wrap) :void (layout :pointer) (wrap :int))
(cffi:defcfun ("pango_layout_set_attributes" pango-layout-set-attributes) :void
  (layout :pointer) (attributes :pointer))
(cffi:defcfun ("pango_layout_get_line_count" pango-layout-get-line-count) :int (layout :pointer))
(cffi:defcfun ("pango_layout_get_line_readonly" layout-line) :pointer (layout :pointer) (line :int))
(cffi:defcfun ("pango_layout_index_to_pos" pango-layout-index-to-pos) :void
  (layout :pointer) (index :int) (rectangle :pointer))
(cffi:defcfun ("pango_layout_line_x_to_index" pango-layout-line-x-to-index) :int
  (line :pointer) (x :int) (index :pointer) (trailing :pointer))
(cffi:defcfun ("pango_attr_list_new" pango-attr-list-new) :pointer)
(cffi:defcfun ("pango_attr_list_insert" pango-attr-list-insert) :void (list :pointer) (attribute :pointer))
(cffi:defcfun ("pango_attr_list_unref" pango-attr-list-unref) :void (list :pointer))
(cffi:defcfun ("pango_attr_letter_spacing_new" pango-attr-letter-spacing-new) :pointer (spacing :int))
(cffi:defcfun ("pango_attr_insert_hyphens_new" pango-attr-insert-hyphens-new) :pointer (insert :int))
(cffi:defcfun ("pango_attr_font_features_new" pango-attr-font-features-new) :pointer (features :string))

(defun set-layout-attributes (layout &key (letter-spacing 0) (ligatures t))
  "Give LAYOUT LETTER-SPACING (in Pango's units) between characters, no ligatures unless LIGATURES,
and no hyphen where a word is broken."
  (let ((list (pango-attr-list-new)))
    (pango-attr-list-insert list (pango-attr-insert-hyphens-new 0))
    (unless (zerop letter-spacing)
      (pango-attr-list-insert list (pango-attr-letter-spacing-new letter-spacing)))
    (unless ligatures
      (pango-attr-list-insert list (pango-attr-font-features-new "liga=0, clig=0, dlig=0")))
    (pango-layout-set-attributes layout list)
    (pango-attr-list-unref list)))

;;; The structures of a shaped line: PangoLayoutLine, a GSList of PangoGlyphItem, each with its
;;; PangoItem (which names the font) and its PangoGlyphString.

(declaim (inline line-start-index line-runs list-data list-next run-item run-glyphs
                 run-start-x-offset run-end-x-offset item-font glyphs-count glyphs-infos))
(defun line-start-index (line) (cffi:mem-ref line :int 8))
(defun line-runs (line) (cffi:mem-ref line :pointer 16))
(defun list-data (cell) (cffi:mem-ref cell :pointer 0))
(defun list-next (cell) (cffi:mem-ref cell :pointer 8))
(defun run-item (run) (cffi:mem-ref run :pointer 0))
(defun run-glyphs (run) (cffi:mem-ref run :pointer 8))
(defun run-start-x-offset (run) (cffi:mem-ref run :int 20))
(defun run-end-x-offset (run) (cffi:mem-ref run :int 24))
;; The item's analysis is at 16, and the font is 16 into that.
(defun item-font (item) (cffi:mem-ref item :pointer 32))
(defun glyphs-count (string) (cffi:mem-ref string :int 0))
(defun glyphs-infos (string) (cffi:mem-ref string :pointer 8))

(defconstant +glyph-info-bytes+ 20
  "The size of a PangoGlyphInfo: the glyph, then its width, x offset and y offset, then flags (the
lowest says that the glyph starts a cluster), each 32 bits.")

;;; --- HarfBuzz ---

(cffi:defcfun ("hb_font_get_var_coords_design" hb-font-get-var-coords-design) :pointer
  (font :pointer) (length :pointer))

;;; --- Fontconfig ---

(cffi:defcfun ("FcPatternCreate" fc-pattern-create) :pointer)
(cffi:defcfun ("FcPatternDestroy" fc-pattern-destroy) :void (pattern :pointer))
(cffi:defcfun ("FcPatternDel" fc-pattern-del) :int (pattern :pointer) (object :string))
(cffi:defcfun ("FcPatternAddString" fc-pattern-add-string) :int
  (pattern :pointer) (object :string) (value :string))
(cffi:defcfun ("FcPatternAddBool" fc-pattern-add-bool) :int (pattern :pointer) (object :string) (value :int))
(cffi:defcfun ("FcPatternAddInteger" fc-pattern-add-integer) :int
  (pattern :pointer) (object :string) (value :int))
(cffi:defcfun ("FcPatternGetString" fc-pattern-get-string) :int
  (pattern :pointer) (object :string) (n :int) (value :pointer))
(cffi:defcfun ("FcPatternGetInteger" fc-pattern-get-integer) :int
  (pattern :pointer) (object :string) (n :int) (value :pointer))
(cffi:defcfun ("FcPatternGetBool" fc-pattern-get-bool) :int
  (pattern :pointer) (object :string) (n :int) (value :pointer))
(cffi:defcfun ("FcObjectSetCreate" fc-object-set-create) :pointer)
(cffi:defcfun ("FcObjectSetAdd" fc-object-set-add) :int (set :pointer) (object :string))
(cffi:defcfun ("FcObjectSetDestroy" fc-object-set-destroy) :void (set :pointer))
(cffi:defcfun ("FcFontList" fc-font-list) :pointer (config :pointer) (pattern :pointer) (objects :pointer))
(cffi:defcfun ("FcFontSetDestroy" fc-font-set-destroy) :void (set :pointer))
(cffi:defcfun ("FcConfigSubstitute" fc-config-substitute) :int (config :pointer) (pattern :pointer) (kind :int))
(cffi:defcfun ("FcDefaultSubstitute" fc-default-substitute) :void (pattern :pointer))
(cffi:defcfun ("FcFontMatch" fc-font-match) :pointer (config :pointer) (pattern :pointer) (result :pointer))
(cffi:defcfun ("FcConfigAppFontAddFile" fc-config-app-font-add-file) :int (config :pointer) (file :string))
(cffi:defcfun ("FcFreeTypeQuery" fc-free-type-query) :pointer
  (file :string) (id :uint) (blanks :pointer) (count :pointer))
(cffi:defcfun ("FcWeightToOpenType" fc-weight-to-opentype) :int (weight :int))

(defun pattern-string (pattern object)
  "The first string PATTERN has for OBJECT, or NIL."
  (cffi:with-foreign-object (value :pointer)
    (and (zerop (fc-pattern-get-string pattern object 0 value))
         (cffi:foreign-string-to-lisp (cffi:mem-ref value :pointer) :encoding :utf-8))))

(defun pattern-integer (pattern object)
  "The first integer PATTERN has for OBJECT, or NIL (a variable font's weight is a range, not one)."
  (cffi:with-foreign-object (value :int)
    (and (zerop (fc-pattern-get-integer pattern object 0 value))
         (cffi:mem-ref value :int))))

(defun pattern-boolean (pattern object)
  (cffi:with-foreign-object (value :int)
    (and (zerop (fc-pattern-get-bool pattern object 0 value))
         (plusp (cffi:mem-ref value :int)))))

(defun list-faces (family)
  "The faces of the family called FAMILY, as Fontconfig lists them (the system's and those added by
this process; it takes the name without regard to case or spaces), each a plist of :FAMILY,
:WEIGHT (as CSS numbers it, or NIL for a variable font's own entry), :SLANT and :WIDTH (as
Fontconfig numbers them)."
  (with-text-lock
    (posix:with-traps-masked
      (let ((pattern (fc-pattern-create))
            (objects (fc-object-set-create)))
        (fc-pattern-add-string pattern "family" family)
        (dolist (object '("family" "weight" "slant" "width" "file" "index"))
          (fc-object-set-add objects object))
        (let ((set (fc-font-list (cffi:null-pointer) pattern objects)))
          (unwind-protect
               (loop :with fonts := (cffi:mem-ref set :pointer 8)
                     :for i :below (cffi:mem-ref set :int 0)
                     :for face := (cffi:mem-aref fonts :pointer i)
                     :collect (let ((weight (pattern-integer face "weight")))
                                (list :family (pattern-string face "family")
                                      :weight (and weight (fc-weight-to-opentype weight))
                                      :slant (or (pattern-integer face "slant") 0)
                                      :width (or (pattern-integer face "width") 100))))
            (fc-font-set-destroy set)
            (fc-object-set-destroy objects)
            (fc-pattern-destroy pattern)))))))

(defun generic-family (name)
  "The family Fontconfig gives for the generic NAME (sans-serif, monospace), as the system is set up."
  (with-text-lock
    (posix:with-traps-masked
      (let ((pattern (fc-pattern-create)))
        (fc-pattern-add-string pattern "family" name)
        (fc-config-substitute (cffi:null-pointer) pattern 0)
        (fc-default-substitute pattern)
        (cffi:with-foreign-object (result :int)
          (let ((match (fc-font-match (cffi:null-pointer) pattern result)))
            (fc-pattern-destroy pattern)
            (when (cffi:null-pointer-p match)
              (error "The system has no fonts: Fontconfig gives none for ~a." name))
            (prog1 (pattern-string match "family")
              (fc-pattern-destroy match))))))))

;;; --- the shared objects ---

(defvar *font-map* nil "The process's PangoFT2 font map, made when first asked for.")
(defvar *context* nil "The PangoContext lines are shaped in.")
(defvar *ft-library* nil "The FreeType library glyphs are drawn with.")

(cffi:defcallback substitute-pattern :void ((pattern :pointer) (data :pointer))
  ;; How each font is to be rendered, over what the system's configuration says for screens: no
  ;; hinting, which would round advances to whole points (text is measured in points and drawn at
  ;; two pixels a point or more), grey antialiasing, and no face made bold or slanted out of another.
  (declare (ignore data))
  (flet ((truth (object value)
           (fc-pattern-del pattern object)
           (fc-pattern-add-bool pattern object value))
         (number (object value)
           (fc-pattern-del pattern object)
           (fc-pattern-add-integer pattern object value)))
    (truth "hinting" 0)
    (truth "autohint" 0)
    (truth "antialias" 1)
    (truth "embolden" 0)
    (number "hintstyle" 0)              ; FC_HINT_NONE
    (number "rgba" 5)                   ; FC_RGBA_NONE
    (fc-pattern-del pattern "matrix")))

(defun font-map ()
  "The process's font map, at 72 dots an inch, so that a size in points is that many units."
  (with-text-lock
    (or *font-map*
        (posix:with-traps-masked
          (let ((map (pango-ft2-font-map-new)))
            (pango-ft2-font-map-set-resolution map 72d0 72d0)
            (pango-fc-font-map-set-default-substitute map (cffi:callback substitute-pattern)
                                                      (cffi:null-pointer) (cffi:null-pointer))
            (setf *font-map* map))))))

(defun context ()
  (with-text-lock
    (or *context*
        (let ((map (font-map)))
          (posix:with-traps-masked
            (let ((context (pango-font-map-create-context map)))
              (pango-context-set-round-glyph-positions context 0)
              (setf *context* context)))))))

(defun fonts-changed ()
  "Tell the font map that the fonts Fontconfig has have changed."
  (with-text-lock
    (posix:with-traps-masked
      (pango-fc-font-map-config-changed (font-map)))))

(defun add-font-file (path)
  "Add the fonts in the file at PATH, a namestring, to those this process has, and return their
families' names, or NIL if it holds none that can be read."
  (with-text-lock
    (posix:with-traps-masked
      (cffi:with-foreign-object (count :int)
        (let ((families
                (loop :with faces := 1
                      :for id :from 0
                      :while (< id faces)
                      :for pattern := (fc-free-type-query path id (cffi:null-pointer) count)
                      :until (cffi:null-pointer-p pattern)
                      :do (setf faces (cffi:mem-ref count :int))
                      :collect (prog1 (pattern-string pattern "family")
                                 (fc-pattern-destroy pattern)))))
          (when (and families (plusp (fc-config-app-font-add-file (cffi:null-pointer) path)))
            (fonts-changed)
            (remove-duplicates (remove nil families) :test #'string= :from-end t)))))))

;;; --- FreeType ---

(cffi:defcfun ("FT_Init_FreeType" ft-init-freetype) :int (library :pointer))
(cffi:defcfun ("FT_New_Face" ft-new-face) :int (library :pointer) (path :string) (index :long) (face :pointer))
(cffi:defcfun ("FT_Set_Char_Size" ft-set-char-size) :int
  (face :pointer) (width :long) (height :long) (x-resolution :uint) (y-resolution :uint))
(cffi:defcfun ("FT_Select_Size" ft-select-size) :int (face :pointer) (strike :int))
(cffi:defcfun ("FT_Load_Glyph" ft-load-glyph) :int (face :pointer) (glyph :uint) (flags :int32))
(cffi:defcfun ("FT_Render_Glyph" ft-render-glyph) :int (slot :pointer) (mode :int))
(cffi:defcfun ("FT_Get_Postscript_Name" ft-get-postscript-name) :string (face :pointer))
(cffi:defcfun ("FT_Set_Var_Design_Coordinates" ft-set-var-design-coordinates) :int
  (face :pointer) (count :uint) (coordinates :pointer))

(defconstant +load-no-hinting+ #x2)
(defconstant +load-no-bitmap+ #x8)
(defconstant +load-color+ #x100000)
(defconstant +pixel-mode-gray+ 2)
(defconstant +pixel-mode-bgra+ 7)

;; FT_FaceRec, FT_Bitmap_Size, FT_SizeRec and FT_GlyphSlotRec, at their offsets.
(defun face-flags (face) (cffi:mem-ref face :long 16))
(defun face-scalable-p (face) (logtest (face-flags face) 1))
(defun face-multiple-masters-p (face) (logtest (face-flags face) #x100))
(defun face-strikes (face) (cffi:mem-ref face :int 56))
(defun face-strike-ppem (face strike)
  (/ (cffi:mem-ref (cffi:mem-ref face :pointer 64) :long (+ (* 32 strike) 24)) 64))
(defun face-units-per-em (face) (cffi:mem-ref face :uint16 136))
(defun face-ascender (face) (cffi:mem-ref face :int16 138))
(defun face-descender (face) (cffi:mem-ref face :int16 140))
(defun face-height (face) (cffi:mem-ref face :int16 142))
(defun face-glyph (face) (cffi:mem-ref face :pointer 152))
(defun face-size-metric (face offset)
  ;; FT_SizeRec's metrics are at 24; the metrics are 26.6 fixed point.
  (/ (cffi:mem-ref (cffi:mem-ref face :pointer 160) :long (+ 24 offset)) 64))

(defun slot-bitmap-rows (slot) (cffi:mem-ref slot :uint 152))
(defun slot-bitmap-width (slot) (cffi:mem-ref slot :uint 156))
(defun slot-bitmap-pitch (slot) (cffi:mem-ref slot :int 160))
(defun slot-bitmap-buffer (slot) (cffi:mem-ref slot :pointer 168))
(defun slot-bitmap-pixel-mode (slot) (cffi:mem-ref slot :uint8 178))
(defun slot-bitmap-left (slot) (cffi:mem-ref slot :int 192))
(defun slot-bitmap-top (slot) (cffi:mem-ref slot :int 196))

(defun ft-library ()
  (with-text-lock
    (or *ft-library*
        (cffi:with-foreign-object (out :pointer)
          (unless (zerop (ft-init-freetype out))
            (error "FreeType could not start."))
          (setf *ft-library* (cffi:mem-ref out :pointer))))))

(defvar *faces* (make-hash-table :test 'equal)
  "The FT_Face of each (file index) glyphs have been drawn from.")

(defun open-face (file index)
  (or (gethash (list file index) *faces*)
      (cffi:with-foreign-object (out :pointer)
        (unless (zerop (ft-new-face (ft-library) file index out))
          (error "FreeType could not open face ~d of ~a." index file))
        (setf (gethash (list file index) *faces*) (cffi:mem-ref out :pointer)))))

;;; --- run fonts ---

(defstruct (run-font-record (:conc-name run-font-) (:constructor %make-run-font-record))
  (file "" :read-only t)
  (index 0 :read-only t)
  (size 0d0 :read-only t)
  ;; A variable font's design coordinates, or NIL.
  (coordinates nil :read-only t)
  (face-name "")
  (ascent 0f0 :type single-float)
  (descent 0f0 :type single-float)
  (leading 0f0 :type single-float))

(defvar *run-fonts* (make-array 16 :adjustable t :fill-pointer 0)
  "The record of each run font: run font N is element N-1.")

(defvar *run-fonts-by-face* (make-hash-table :test 'equal)
  "The run font of each (file index size coordinates).")

(defvar *run-fonts-by-pointer* (make-hash-table :test 'eql)
  "The run font of each PangoFont met, by its address. Each is kept alive, so that no other is made at
its address.")

(defun forget-objects ()
  ;; A saved image starts with none: the pointers were the old process's.
  (setf *font-map* nil *context* nil *ft-library* nil)
  (clrhash *faces*)
  (clrhash *run-fonts-by-face*)
  (clrhash *run-fonts-by-pointer*)
  (setf (fill-pointer *run-fonts*) 0))

(pushnew 'forget-objects sb-ext:*save-hooks*)

(defun run-font-record (run-font)
  (with-text-lock
    (aref *run-fonts* (1- run-font))))

(defun variation-coordinates (font)
  (let ((hb (pango-font-get-hb-font font)))
    (cffi:with-foreign-object (length :uint)
      (let ((coordinates (hb-font-get-var-coords-design hb length)))
        (loop :for i :below (cffi:mem-ref length :uint)
              :collect (cffi:mem-aref coordinates :float i))))))

(defun sized-face (record pixels)
  "RECORD's FT_Face, set to PIXELS pixels an em (for a font of bitmaps only, to the smallest of its
sizes that is as large, or its largest) and to the record's variation."
  (let ((face (open-face (run-font-file record) (run-font-index record)))
        (coordinates (run-font-coordinates record)))
    (cond ((face-scalable-p face)
           (when (and coordinates (face-multiple-masters-p face))
             (cffi:with-foreign-object (fixed :long (length coordinates))
               (loop :for value :in coordinates
                     :for i :from 0
                     :do (setf (cffi:mem-aref fixed :long i) (round (* value 65536))))
               (ft-set-var-design-coordinates face (length coordinates) fixed)))
           (ft-set-char-size face 0 (max 1 (round (* pixels 64))) 72 72))
          (t
           (let ((best 0))
             (loop :for i :from 1 :below (face-strikes face)
                   :for ppem := (face-strike-ppem face i)
                   :for held := (face-strike-ppem face best)
                   :when (if (>= held pixels) (<= pixels ppem held) (> ppem held))
                     :do (setf best i))
             (ft-select-size face best))))
    face))

(defun face-pixels-per-em (face)
  "The pixels an em of the size FACE is set to (its y_ppem)."
  (cffi:mem-ref (cffi:mem-ref face :pointer 160) :uint16 26))

(defun run-font-ft-face (run-font pixels)
  "RUN-FONT's face set to PIXELS pixels an em. Every size of a face is the one FT_Face, so a caller
holds WITH-TEXT-LOCK for as long as it uses it."
  (sized-face (run-font-record run-font) pixels))

(defun measure-face (record)
  "Give RECORD its face's name and its line metrics, in points."
  (let* ((size (run-font-size record))
         (face (sized-face record size)))
    (setf (run-font-face-name record) (or (ft-get-postscript-name face) ""))
    (if (face-scalable-p face)
        (let ((point (/ size (face-units-per-em face)))
              (ascender (face-ascender face))
              (descender (- (face-descender face))))
          (setf (run-font-ascent record) (float (* point ascender) 1f0)
                (run-font-descent record) (float (* point descender) 1f0)
                (run-font-leading record)
                (float (* point (max 0 (- (face-height face) ascender descender))) 1f0)))
        ;; The metrics of the size selected (ascender at 24 in the metrics, descender at 32),
        ;; brought to the size asked for.
        (let ((point (/ size (max 1 (face-pixels-per-em face)))))
          (setf (run-font-ascent record) (float (* point (face-size-metric face 24)) 1f0)
                (run-font-descent record) (float (* point (- (face-size-metric face 32))) 1f0))))
    record))

(defun new-run-font (font size)
  (let* ((pattern (pango-fc-font-get-pattern font))
         (file (pattern-string pattern "file"))
         (index (or (pattern-integer pattern "index") 0))
         (coordinates (variation-coordinates font))
         (key (list file index size coordinates)))
    (or (gethash key *run-fonts-by-face*)
        (let ((record (measure-face (%make-run-font-record :file file :index index :size size
                                                           :coordinates coordinates))))
          (vector-push-extend record *run-fonts*)
          (setf (gethash key *run-fonts-by-face*) (length *run-fonts*))))))

(defun run-font (font size)
  "The run font of the PangoFont FONT, which was asked for at SIZE points (a font of bitmaps says it
is the size of its bitmaps). Allocates nothing for one met before."
  (let ((address (cffi:pointer-address font)))
    (with-text-lock
      (or (gethash address *run-fonts-by-pointer*)
          (progn (g-object-ref font)
                 (setf (gethash address *run-fonts-by-pointer*) (new-run-font font (float size 1d0))))))))

(defun load-run-font (description size)
  "The run font that Pango draws text described by DESCRIPTION, at SIZE points, in."
  (with-text-lock
    (let ((context (context)))
      (posix:with-traps-masked
        (let ((font (pango-context-load-font context description)))
          (when (cffi:null-pointer-p font)
            (error "Pango could not load a font."))
          (prog1 (run-font font size)
            (g-object-unref font)))))))
