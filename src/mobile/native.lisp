(defpackage #:almighty-bolt/mobile/native
  (:use #:cl)
  (:export #:native
           #:native-now
           #:native-request-frame
           #:native-font
           #:native-font-metrics
           #:native-shape
           #:native-line-break
           #:native-glyph-bounds
           #:native-glyph-draw
           #:native-glyphs-reset
           #:native-image-draw
           #:native-images-reset
           #:native-instances
           #:native-frame-begin
           #:native-draw-run
           #:native-frame-end
           #:native-haptic
           #:native-clipboard-text
           #:native-set-clipboard-text
           #:native-choose-file
           #:native-choose-photo
           #:native-share
           #:native-alert
           #:native-pick-date
           #:native-web-sign-in
           #:native-text-input
           #:native-announce
           #:native-accessibility-changed
           #:native-image-read
           #:native-font-register
           #:+glyph-atlas-size+
           #:+glyph-capacity+
           #:+image-atlas-size+
           #:+image-capacity+
           #:+instance-capacity+))

(in-package #:almighty-bolt/mobile/native)

;;; What a phone's native shell does for the library: text, drawing and the system's services. The
;;; Lisp side lays out, packs the atlases and says what to draw; the shell holds the textures and
;;; buffers and draws them. On ECL the shell's C functions are behind these (native-c.lisp); a test
;;; gives an object of its own. native/include/bolt_mobile.h says the same to the shell's author.
;;;
;;; Sizes and places are in points unless they say pixels, and indices into a string count UTF-16
;;; units, as both systems' text engines do. Everything is called on the system's main thread but
;;; NATIVE-REQUEST-FRAME and NATIVE-NOW, which may be called from any.

(defconstant +glyph-atlas-size+ 1024 "The pixels square of the shell's glyph texture.")
(defconstant +glyph-capacity+ 4096 "The most glyphs its table of places holds.")
(defconstant +image-atlas-size+ 2048 "The pixels square of the shell's image texture.")
(defconstant +image-capacity+ 1024 "The most images its table of places holds.")
(defconstant +instance-capacity+ 65536 "The most commands a frame may hold.")

(defclass native () ()
  (:documentation "A platform's shell: what the generic functions here are specialized on."))

(defgeneric native-now (native)
  (:documentation "Nanoseconds on the clock the shell stamps its frames with, or NIL to use the
Lisp's own.")
  (:method ((native native))
    nil))

(defgeneric native-request-frame (native)
  (:documentation "A frame is wanted: run the display link until one says no more are."))

(defgeneric native-font (native name size weight tracking)
  (:documentation "A number, from 0, for the font called NAME at SIZE points of WEIGHT (1 to 1000),
with TRACKING points after each character. \"System\" and \"System Mono\" are the system's own."))

(defgeneric native-font-metrics (native font)
  (:documentation "The ascent and descent of FONT, as two values."))

(defgeneric native-shape (native font string)
  (:documentation "STRING laid out as one line of FONT, as eight values: its width, ascent and
descent; for each glyph, in (SIMPLE-ARRAY FIXNUM (*)) its number and the font it is in (another than
FONT where FONT has not the character), and in (SIMPLE-ARRAY SINGLE-FLOAT (*)) how far right and up
of the line's start it is; and how far along the caret is before each UTF-16 unit and after the last,
also single floats."))

(defgeneric native-line-break (native font string start width)
  (:documentation "Where the line that begins at START of STRING ends, if it is to be no wider than
WIDTH: the offset after its last unit."))

(defgeneric native-glyph-bounds (native font glyph scale)
  (:documentation "The bitmap of GLYPH of FONT at SCALE pixels a point, as four values in pixels:
its width and height (0 for a glyph that marks nothing), how far right of the pen it starts and how
far above the baseline its top is."))

(defgeneric native-glyph-draw (native font glyph scale index x y width height)
  (:documentation "Draw GLYPH into the glyph texture, in the WIDTH by HEIGHT pixels at X, Y, and
note that box as the place INDEX, which drawing commands name it by."))

(defgeneric native-glyphs-reset (native)
  (:documentation "Every place in the glyph texture is free again."))

(defgeneric native-image-draw (native index x y width height pixels)
  (:documentation "Copy PIXELS (premultiplied RGBA bytes, row by row from the top) into the image
texture at X, Y, and note that box as the place INDEX."))

(defgeneric native-images-reset (native))

(defgeneric native-instances (native)
  (:documentation "The memory the drawing commands are written to, +INSTANCE-CAPACITY+ instances of
32 bytes, as a foreign pointer."))

(defgeneric native-frame-begin (native width height scale clear-p clear-color)
  (:documentation "A frame WIDTH by HEIGHT points at SCALE pixels a point begins. With CLEAR-P,
CLEAR-COLOR (0xRRGGBBAA) is what it is cleared to."))

(defgeneric native-draw-run (native first count x y width height backdrop)
  (:documentation "Draw COUNT instances from FIRST, cut to the rectangle X, Y, WIDTH, HEIGHT in
pixels, copying the frame drawn so far first if BACKDROP, for the blur it starts with."))

(defgeneric native-frame-end (native count)
  (:documentation "The frame is complete, with COUNT instances: present it."))

(defgeneric native-haptic (native kind)
  (:documentation "Play :SELECTION, :LIGHT, :MEDIUM, :HEAVY, :SUCCESS, :WARNING or :ERROR."))

(defgeneric native-clipboard-text (native)
  (:documentation "The text on the pasteboard, or NIL."))

(defgeneric native-set-clipboard-text (native string))

(defgeneric native-choose-file (native token kind types name)
  (:documentation "Show the system's file picker, for KIND :open or :save, of the extensions TYPES,
offering NAME; say what was chosen with TOKEN later (host-answer)."))

(defgeneric native-choose-photo (native token)
  (:documentation "Show the system's photo picker; answer TOKEN with the path of a copy of the picture."))

(defgeneric native-share (native text url)
  (:documentation "Show the system's share sheet for TEXT and URL, either of which may be \"\"."))

(defgeneric native-alert (native token title message buttons destructive)
  (:documentation "Show the system's alert with BUTTONS, strings, of which the one numbered
DESTRUCTIVE (or NIL) is marked so; answer TOKEN with the number of the one pressed, in digits."))

(defgeneric native-pick-date (native token date)
  (:documentation "Show the system's date picker on DATE, (year month day), or on today if NIL;
answer TOKEN with the date, as \"2026-12-29\"."))

(defgeneric native-web-sign-in (native token url scheme)
  (:documentation "Show URL in the system's sign-in sheet; answer TOKEN with the address of SCHEME
that it was sent to."))

(defgeneric native-text-input (native shown keyboard return-key secure autocorrect text
                               selection-start selection-end revision x y width height)
  (:documentation "With SHOWN, something takes text: show the software keyboard, set up as KEYBOARD,
RETURN-KEY, SECURE and AUTOCORRECT say, for a field that holds TEXT with that selection, at REVISION,
its caret at X, Y, WIDTH by HEIGHT. Without, hide it."))

(defgeneric native-announce (native text)
  (:documentation "Have the screen reader say TEXT."))

(defgeneric native-accessibility-changed (native)
  (:documentation "What the screen reader reads has changed: ask again (a11y-sync)."))

(defgeneric native-image-read (native path)
  (:documentation "The picture in the file at PATH, a namestring, as three values: its width and
height in pixels and its premultiplied RGBA bytes, row by row from the top. NIL if the file cannot
be read as a picture."))

(defgeneric native-font-register (native path)
  (:documentation "Make the fonts in the file at PATH, a namestring, ones that NATIVE-FONT finds,
and return the names of their families, or NIL if the file cannot be read as fonts."))
