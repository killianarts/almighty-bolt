(defpackage #:almighty-bolt/text/pango/line
  (:use #:cl)
  (:local-nicknames (#:posix #:almighty-bolt/platform/linux/posix)
                    (#:pango #:almighty-bolt/text/pango/pango)
                    (#:font #:almighty-bolt/text/pango/font)
                    (#:utf8 #:almighty-bolt/text/utf8))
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

(in-package #:almighty-bolt/text/pango/line)

;;; The measurement API that layout calls, over Pango: the same as the Core Text one
;;; (src/text/line.lisp, which says what each part is for). A string is shaped once into a TEXT-LINE,
;;; which keeps its glyphs, their run fonts (see the pango module) and positions, and the PangoLayout
;;; that the caret queries ask; lines are cached per font in two generations, as on the other
;;; platforms, and a lookup that finds its line allocates nothing.
;;;
;;; A line is laid out without wrapping: Pango has chosen the fonts for characters the font lacks and
;;; ordered the runs of a line that mixes directions. Positions and metrics are single floats, in
;;; points; indices are Lisp string indices, converted from the bytes of UTF-8 Pango counts.
;;;
;;; Tracking is space after each character, the last too, as the other platforms have it. Pango's
;;; letter spacing is between characters only, so a line is shaped without it and the space added
;;; here, after each cluster of glyphs; only breaking a paragraph uses Pango's.

(defstruct (text-line (:constructor %make-text-line))
  (string "" :type simple-string :read-only t)
  ;; The string as Pango has it (see ON-ONE-LINE): the same characters, one for one, so an index into
  ;; one is an index into the other.
  (shaped "" :type simple-string :read-only t)
  (font nil :type (or null font:font) :read-only t)
  ;; NIL once the cache has let the line go (see CALL-WITH-LAYOUT).
  (layout nil)
  (width 0f0 :type single-float :read-only t)
  (ascent 0f0 :type single-float :read-only t)
  (descent 0f0 :type single-float :read-only t)
  (ascii-p t :read-only t)
  ;; For a font with tracking, where each cluster of glyphs starts before the tracking is added, from
  ;; the left; NIL otherwise.
  (clusters nil :type (or null (simple-array single-float (*))) :read-only t)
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

(declaim (inline line-bytes line-lisp))
(defun line-bytes (line index)
  (if (text-line-ascii-p line)
      index
      (utf8:utf8-byte-index (text-line-shaped line) index)))

(defun line-lisp (line byte-offset)
  (if (text-line-ascii-p line)
      byte-offset
      (utf8:lisp-index-from-utf8 (text-line-shaped line) byte-offset)))

;;; Shaping

(defvar *text* (cffi:null-pointer) "The bytes of the string being laid out.")
(defvar *text-size* 0 "How many bytes *TEXT* has room for.")

;; Where a line's glyphs are gathered before they are copied into the line's own arrays.
(defvar *glyphs* (make-array 256 :element-type '(unsigned-byte 16)))
(defvar *glyph-fonts* (make-array 256 :element-type '(unsigned-byte 64)))
(defvar *xs* (make-array 256 :element-type 'single-float))
(defvar *ys* (make-array 256 :element-type 'single-float))

(defun forget-buffer ()
  (setf *text* (cffi:null-pointer) *text-size* 0))

(pushnew 'forget-buffer sb-ext:*save-hooks*)

(defun layout-of (font string &key spaced)
  "A new PangoLayout of STRING in FONT: without the ligatures tracking would pull apart, and, if
SPACED, with the font's tracking as Pango's letter spacing."
  (let ((size (1+ (* 4 (length string)))))
    (when (> size *text-size*)
      (unless (zerop *text-size*)
        (cffi:foreign-free *text*))
      (setf *text-size* (max 1024 (* 2 size))
            *text* (cffi:foreign-alloc :uint8 :count *text-size*))))
  (let ((layout (pango:pango-layout-new (pango:context))))
    (pango:pango-layout-set-font-description layout (font:font-description font))
    (pango:set-layout-attributes layout
                                 :letter-spacing (if spaced
                                                     (round (* (font:font-tracking font) pango:+scale+))
                                                     0)
                                 :ligatures (zerop (font:font-tracking font)))
    (pango:pango-layout-set-text layout *text* (utf8:encode-utf8 string *text*))
    layout))

(defun grow-buffers (count)
  (let ((size (max count (* 2 (length *glyphs*)))))
    (flet ((grow (old)
             (replace (make-array size :element-type (array-element-type old)) old)))
      (setf *glyphs* (grow *glyphs*)
            *glyph-fonts* (grow *glyph-fonts*)
            *xs* (grow *xs*)
            *ys* (grow *ys*)))))

(defvar *clusters* (make-array 256 :element-type 'single-float))

(defun gather-glyphs (line size tracking)
  "Put the glyphs of the PangoLayoutLine LINE, shaped at SIZE points, in the order they are seen,
into the buffers, with TRACKING points after each cluster. Returns how many glyphs there are, the
line's width in points, the greatest ascent and descent of the fonts they are from, and how many
clusters there are."
  (let ((count 0)
        (clusters 0)
        (x 0)
        (ascent 0f0)
        (descent 0f0))
    (declare (type fixnum count clusters x) (type single-float size tracking ascent descent))
    (loop :for cell := (pango:line-runs line) :then (pango:list-next cell)
          :until (cffi:null-pointer-p cell)
          :do (let* ((run (pango:list-data cell))
                     (run-font (pango:run-font (pango:item-font (pango:run-item run)) size))
                     (record (pango:run-font-record run-font))
                     (string (pango:run-glyphs run))
                     (infos (pango:glyphs-infos string)))
                (setf ascent (max ascent (pango:run-font-ascent record))
                      descent (max descent (pango:run-font-descent record)))
                (incf x (pango:run-start-x-offset run))
                (dotimes (i (pango:glyphs-count string))
                  (let* ((at (* i pango:+glyph-info-bytes+))
                         (glyph (cffi:mem-ref infos :uint32 at)))
                    (when (logtest (cffi:mem-ref infos :uint32 (+ at 16)) 1)
                      (when (>= clusters (length *clusters*))
                        (setf *clusters* (replace (make-array (* 2 clusters) :element-type 'single-float)
                                                  *clusters*)))
                      (setf (aref *clusters* clusters)
                            (/ (float x 1f0) (float pango:+scale+ 1f0)))
                      (incf clusters))
                    (unless (= glyph pango:+glyph-empty+)
                      (when (>= count (length *glyphs*))
                        (grow-buffers (1+ count)))
                      (setf (aref *glyphs* count)
                            ;; A character no font has is drawn as the font's own missing glyph, 0.
                            (if (logtest glyph pango:+glyph-unknown+) 0 (ldb (byte 16 0) glyph))
                            (aref *glyph-fonts* count) run-font
                            (aref *xs* count)
                            (+ (/ (float (+ x (cffi:mem-ref infos :int32 (+ at 8))) 1f0)
                                  (float pango:+scale+ 1f0))
                               (* tracking (max 0 (1- clusters))))
                            ;; Pango's y is down; a line's is up, as Core Text has it.
                            (aref *ys* count)
                            (/ (float (- (cffi:mem-ref infos :int32 (+ at 12))) 1f0)
                               (float pango:+scale+ 1f0)))
                      (incf count))
                    (incf x (cffi:mem-ref infos :int32 (+ at 4)))))
                (incf x (pango:run-end-x-offset run))))
    (values count
            (+ (/ (float x 1f0) (float pango:+scale+ 1f0)) (* tracking clusters))
            ascent descent clusters)))

(defun line-break-p (character)
  "Whether CHARACTER would start another line: a line feed, vertical tab, form feed, return, next
line, line separator or paragraph separator."
  (case (char-code character)
    ((#x0A #x0B #x0C #x0D #x85 #x2028 #x2029) t)))

(defun on-one-line (string)
  "STRING as it is shaped: each character that would start another line is a zero width space, so the
line is one line and the character has no width, as Core Text has it."
  (if (some #'line-break-p string)
      ;; A string that may hold any character: STRING may be one of ASCII only.
      (nsubstitute-if (code-char #x200B) #'line-break-p
                      (make-array (length string) :element-type 'character :initial-contents string))
      string))

(defun shape-line (font string)
  "Shape STRING in FONT into a new TEXT-LINE, asking Pango. Use GET-LINE to shape a string once."
  (let* ((string (copy-seq string))
         (shaped (on-one-line string)))
    (pango:with-text-lock
      (posix:with-traps-masked
        (let ((layout (layout-of font shaped)))
          (multiple-value-bind (count width ascent descent clusters)
              (gather-glyphs (pango:layout-line layout 0) (font:font-size font) (font:font-tracking font))
            (%make-text-line :string string
                             :shaped shaped
                             :font font
                             :layout layout
                             :width width
                             ;; The tallest of the fonts the line is drawn in, as Core Text's line
                             ;; metrics are: a character the font lacks may come from a taller one.
                             :ascent (max (font:font-ascent font) ascent)
                             :descent (max (font:font-descent font) descent)
                             :ascii-p (utf8:ascii-string-p shaped)
                             :clusters (unless (zerop (font:font-tracking font))
                                         (subseq *clusters* 0 clusters))
                             :glyph-count count
                             :glyphs (subseq *glyphs* 0 count)
                             :glyph-fonts (subseq *glyph-fonts* 0 count)
                             :xs (subseq *xs* 0 count)
                             :ys (subseq *ys* 0 count))))))))

(defvar *lines-per-generation* 4096
  "How many lines a font keeps of those it used lately before the older ones are let go.")

(defun release-lines (table)
  "Release the layouts of the lines of TABLE and empty it."
  (maphash (lambda (string line)
             (declare (ignore string))
             (pango:g-object-unref (shiftf (text-line-layout line) nil)))
           table)
  (clrhash table))

(defun get-line (font string)
  "The TEXT-LINE for STRING in FONT, shaped the first time and kept for a while (see the note in the
Core Text line module on generations). Allocates nothing when the line is already in the first
generation."
  (pango:with-text-lock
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
                     (setf (gethash (text-line-string new) lines) new)))))))))

(defun clear-line-cache (font)
  "Forget every line shaped in FONT and release its layouts."
  (pango:with-text-lock
    (release-lines (font:font-lines font))
    (release-lines (font:font-older-lines font))))

(defun measure-text (font string)
  "The width, ascent and descent of STRING in FONT, in points, as three values."
  (let ((line (get-line font string)))
    (values (text-line-width line) (text-line-ascent line) (text-line-descent line))))

;;; Carets

(defun tracking-before (line x)
  "How much tracking has been added to the left of X, a place in LINE as Pango measures it."
  (let ((clusters (text-line-clusters line)))
    (if clusters
        (* (font:font-tracking (text-line-font line))
           (loop :for start :across clusters :count (< start (- x 0.01f0))))
        0f0)))

(defun untracked-x (line x)
  "The place in LINE as Pango measures it that X, a place with the tracking in it, is. A cluster of
glyphs and the space after it are taken together, and X goes as far along the cluster as it is along
the two, so that a click goes to the nearer of the carets on either side, and never past the next."
  (let* ((clusters (text-line-clusters line))
         (tracking (font:font-tracking (text-line-font line)))
         (at (and clusters
                  (loop :for i :downfrom (1- (length clusters)) :to 0
                        :when (<= (+ (aref clusters i) (* tracking i)) x) :return i))))
    (if at
        (let* ((start (aref clusters at))
               (end (if (< (1+ at) (length clusters))
                        (aref clusters (1+ at))
                        (- (text-line-width line) (* tracking (length clusters)))))
               (width (- end start))
               (both (+ width tracking))
               (along (- x (+ start (* tracking at)))))
          (+ start (if (plusp both) (* width (min 1f0 (/ along both))) width)))
        x)))

(defun call-with-layout (line function)
  "Call FUNCTION with LINE's PangoLayout or, if the cache has let the line go since it was asked for
\(another thread may ask enough of the same font for that), with one made again for the call."
  (pango:with-text-lock
    (posix:with-traps-masked
      (let ((kept (text-line-layout line)))
        (if kept
            (funcall function kept)
            (let ((layout (layout-of (text-line-font line) (text-line-shaped line))))
              (unwind-protect (funcall function layout)
                (pango:g-object-unref layout))))))))

(defmacro with-layout ((layout line) &body body)
  `(flet ((use (,layout) ,@body))
     (declare (dynamic-extent #'use))
     (call-with-layout ,line #'use)))

(defun caret-x (line index)
  "How far from the start of LINE the caret sits before the character at INDEX
(INDEX may be the length of the string, for the caret after the last one)."
  (let ((length (length (text-line-string line))))
    (unless (<= 0 index length)
      (error "Index ~d is outside a string of ~d characters." index length))
    ;; The leading edge of the character at INDEX.
    (with-layout (layout line)
      (cffi:with-foreign-object (rectangle :int32 4)
        (pango:pango-layout-index-to-pos layout (line-bytes line index) rectangle)
        (let ((x (/ (float (cffi:mem-aref rectangle :int32 0) 1f0) (float pango:+scale+ 1f0))))
          (+ x (tracking-before line x)))))))

(defun index-at-x (line x)
  "The index of the character that the point X, measured from the start of
LINE, is closest to: where a click there would put the caret."
  (with-layout (layout line)
    (cffi:with-foreign-objects ((index :int) (trailing :int))
      (pango:pango-layout-line-x-to-index (pango:layout-line layout 0)
                                          (round (* (untracked-x line (max -1f6 (min 1f6 x)))
                                                    pango:+scale+))
                                          index trailing)
      ;; The character's first byte, and how many characters of its cluster X is past.
      (min (length (text-line-string line))
           (max 0 (+ (line-lisp line (cffi:mem-ref index :int))
                     (cffi:mem-ref trailing :int)))))))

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
  (let ((string (coerce string 'simple-string)))
    (pango:with-text-lock
      (posix:with-traps-masked
        (let ((layout (layout-of font string :spaced t)))
          (unwind-protect
               (progn
                 (pango:pango-layout-set-width layout (floor (* (max 0 (min 1f6 width)) pango:+scale+)))
                 (pango:pango-layout-set-wrap layout pango:+wrap-word-char+)
                 ;; A line reaches to where the next starts, so that the newline that ended it is in
                 ;; it. An empty string, or one that ends with a newline, has a last line with nothing
                 ;; in it, which is not a line of text.
                 (let ((starts (append (loop :for i :below (pango:pango-layout-get-line-count layout)
                                             :collect (utf8:lisp-index-from-utf8
                                                       string
                                                       (pango:line-start-index (pango:layout-line layout i))))
                                       (list (length string)))))
                   (loop :for (start end) :on starts
                         :while end
                         :when (< start end) :collect (list start end))))
            (pango:g-object-unref layout)))))))
