(defpackage #:almighty-bolt/text/directwrite/line
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com)
                    (#:dwrite #:almighty-bolt/text/directwrite/dwrite)
                    (#:font #:almighty-bolt/text/directwrite/font)
                    (#:utf16 #:almighty-bolt/text/utf16))
  (:export #:text-line
           #:shape-line
           #:get-line
           #:*lines-per-generation*
           #:clear-line-cache
           #:text-line-string
           #:text-line-font
           #:text-line-width
           #:text-line-ascent
           #:text-line-descent
           #:text-line-glyph-count
           #:text-line-glyphs
           #:text-line-glyph-fonts
           #:text-line-xs
           #:text-line-ys
           #:text-line-atlas
           #:text-line-atlas-generation
           #:text-line-atlas-indices
           #:measure-text
           #:caret-x
           #:index-at-x
           #:caret-rect
           #:break-lines))

(in-package #:almighty-bolt/text/directwrite/line)

;;; The measurement API that layout calls, over DirectWrite: the same as the Core Text one
;;; (src/text/line.lisp, which says what each part is for). A string is shaped once into a TEXT-LINE,
;;; which keeps its glyphs, their run fonts (see the dwrite module) and positions, and the
;;; IDWriteTextLayout that the caret queries ask; lines are cached per font in two generations, as on
;;; macOS, and a lookup that finds its line allocates nothing.
;;;
;;; A line is laid out without wrapping, and its glyphs come from the layout's Draw, through the text
;;; renderer of the dwrite module: DirectWrite has chosen the fonts for characters the font lacks,
;;; ordered the runs of a line that mixes directions, and applied the font's tracking. Positions and
;;; metrics are single floats, in points; indices are Lisp string indices, converted from the UTF-16
;;; units DirectWrite counts.

(defstruct (text-line (:constructor %make-text-line))
  (string "" :type simple-string :read-only t)
  (font nil :type (or null font:font) :read-only t)
  (layout nil :read-only t)
  (width 0f0 :type single-float :read-only t)
  (ascent 0f0 :type single-float :read-only t)
  (descent 0f0 :type single-float :read-only t)
  (astral-p nil :read-only t)
  (glyph-count 0 :type fixnum :read-only t)
  (glyphs (make-array 0 :element-type '(unsigned-byte 16))
   :type (simple-array (unsigned-byte 16) (*)) :read-only t)
  (glyph-fonts (make-array 0 :element-type '(unsigned-byte 64))
   :type (simple-array (unsigned-byte 64) (*)) :read-only t)
  (xs (make-array 0 :element-type 'single-float)
   :type (simple-array single-float (*)) :read-only t)
  (ys (make-array 0 :element-type 'single-float)
   :type (simple-array single-float (*)) :read-only t)
  (atlas nil)
  (atlas-generation -1 :type fixnum)
  (atlas-indices nil :type (or null (simple-array fixnum (*)))))

(declaim (inline line-utf16 line-lisp))
(defun line-utf16 (line index)
  (if (text-line-astral-p line)
      (utf16:utf16-index (text-line-string line) index)
      index))

(defun line-lisp (line utf16-offset)
  (if (text-line-astral-p line)
      (utf16:lisp-index (text-line-string line) utf16-offset)
      utf16-offset))

;;; Shaping

(defun layout-of (font string max-width wrapping)
  "A new IDWriteTextLayout of STRING in FONT, MAX-WIDTH points wide, wrapped as WRAPPING says, with
the font's tracking."
  (let ((layout (dwrite:create-text-layout (font:font-format font) string max-width)))
    (dwrite:set-word-wrapping layout wrapping)
    (unless (zerop (font:font-tracking font))
      (dwrite:set-tracking layout (font:font-tracking font) (utf16:utf16-length string)))
    layout))

(defun shape-line (font string)
  "Shape STRING in FONT into a new TEXT-LINE, asking DirectWrite. Use GET-LINE to shape a string
once."
  (let ((string (copy-seq string)))
    (dwrite:with-traps-masked
      (let ((layout (layout-of font string 1f6 dwrite:+no-wrap+)))
        (multiple-value-bind (lengths baseline) (dwrite:layout-line-lengths layout)
          (declare (ignore lengths))
          (let* ((width (dwrite:layout-width layout))
                 (count (dwrite:draw-layout layout baseline)))
            (%make-text-line :string string
                             :font font
                             :layout layout
                             :width (float width 1f0)
                             ;; The tallest of the fonts the line is drawn in, as Core Text's line
                             ;; metrics are: a character the font lacks may come from a taller one.
                             :ascent (max (font:font-ascent font) dwrite:*run-ascent*)
                             :descent (max (font:font-descent font) dwrite:*run-descent*)
                             :astral-p (utf16:astral-string-p string)
                             :glyph-count count
                             :glyphs (subseq dwrite:*glyphs* 0 count)
                             :glyph-fonts (subseq dwrite:*glyph-fonts* 0 count)
                             :xs (subseq dwrite:*xs* 0 count)
                             :ys (subseq dwrite:*ys* 0 count))))))))

(defvar *lines-per-generation* 4096
  "How many lines a font keeps of those it used lately before the older ones are let go.")

(defun release-lines (table)
  "Release the layouts of the lines of TABLE and empty it."
  (maphash (lambda (string line)
             (declare (ignore string))
             (com:release (text-line-layout line)))
           table)
  (clrhash table))

(defun get-line (font string)
  "The TEXT-LINE for STRING in FONT, shaped the first time and kept for a while (see the note in the
Core Text line module on generations). Allocates nothing when the line is already in the first
generation."
  (let ((lines (font:font-lines font)))
    (or (gethash string lines)
        (let* ((older (font:font-older-lines font))
               (line (gethash string older)))
          (cond (line
                 ;; Used again: it moves to the generation of the lines used lately.
                 (remhash (text-line-string line) older)
                 (setf (gethash (text-line-string line) lines) line))
                (t
                 (when (>= (hash-table-count lines) *lines-per-generation*)
                   ;; The generation before is let go, and this one becomes it.
                   (release-lines older)
                   (rotatef (font:font-lines font) (font:font-older-lines font))
                   (setf lines (font:font-lines font)))
                 (let ((new (shape-line font string)))
                   (setf (gethash (text-line-string new) lines) new))))))))

(defun clear-line-cache (font)
  "Forget every line shaped in FONT and release its layouts."
  (release-lines (font:font-lines font))
  (release-lines (font:font-older-lines font)))

(defun measure-text (font string)
  "The width, ascent and descent of STRING in FONT, in points, as three values."
  (let ((line (get-line font string)))
    (values (text-line-width line) (text-line-ascent line) (text-line-descent line))))

;;; Carets

(defun caret-x (line index)
  "How far from the start of LINE the caret sits before the character at INDEX
(INDEX may be the length of the string, for the caret after the last one)."
  (let ((length (length (text-line-string line))))
    (unless (<= 0 index length)
      (error "Index ~d is outside a string of ~d characters." index length))
    ;; The leading edge of the character at INDEX; at the end of the line, the line's end.
    (dwrite:with-traps-masked
      (dwrite:layout-caret-x (text-line-layout line) (line-utf16 line index)))))

(defun index-at-x (line x)
  "The index of the character that the point X, measured from the start of
LINE, is closest to: where a click there would put the caret."
  (let ((offset (dwrite:with-traps-masked
                  (dwrite:layout-index-at-x (text-line-layout line) x))))
    (min (length (text-line-string line))
         (max 0 (line-lisp line offset)))))

(defun caret-rect (line index)
  "The rectangle of the caret at INDEX, relative to the top left of LINE, as
four values: x, y, width and height. It is one point wide and as tall as the line."
  (values (caret-x line index) 0f0 1f0 (+ (text-line-ascent line) (text-line-descent line))))

;;; Breaking a paragraph

(defun break-lines (font string width)
  "Break STRING into lines no wider than WIDTH points where it can (a single
word wider than WIDTH is broken inside it). Returns a list of (START END)
index pairs, one for each line, covering the string without gaps. A newline
ends a line."
  (let* ((string (copy-seq string))
         (astral (utf16:astral-string-p string))
         (lengths (dwrite:with-traps-masked
                    (let ((layout (layout-of font string (max 0 width) dwrite:+wrap+)))
                      (unwind-protect (dwrite:layout-line-lengths layout)
                        (com:release layout)))))
         (start 0)
         (lines '()))
    (flet ((to-lisp (offset) (if astral (utf16:lisp-index string offset) offset)))
      ;; DirectWrite gives an empty string one empty line, and a string that ends with a newline an
      ;; empty line after it: neither is a line of text.
      (dolist (length lengths)
        (when (plusp length)
          (push (list (to-lisp start) (to-lisp (+ start length))) lines)
          (incf start length))))
    (nreverse lines)))
