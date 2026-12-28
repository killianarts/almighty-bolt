(defpackage #:almighty-bolt/mobile/text
  (:use #:cl)
  (:local-nicknames (#:n #:almighty-bolt/mobile/native)
                    (#:app-instance #:almighty-bolt/app-instance)
                    (#:dl #:almighty-bolt/display-list)
                    (#:image #:almighty-bolt/image)
                    (#:shelf #:almighty-bolt/render/atlas)
                    (#:utf16 #:almighty-bolt/text/utf16))
  (:export #:font
           #:make-font
           #:font-handle
           #:font-ascent
           #:font-descent
           #:measure
           #:caret-x
           #:index-at-x
           #:caret-rect
           #:break-lines
           #:atlases
           #:make-atlases
           #:atlases-scale
           #:clear-atlases
           #:atlas-full
           #:image-index
           #:push-line))

(in-package #:almighty-bolt/mobile/text)

;;; Text on a phone: the shell's engine lays out a line and draws a glyph (native.lisp), and this
;;; keeps the lines and packs the glyphs, and the images, into the shell's two textures. It is to
;;; Core Text on an iPhone and HarfBuzz on Android what src/text/ and a renderer's atlases are on a
;;; desktop, with the same results where the engines agree.

(defconstant +lines-kept+ 4096
  "The most lines a font keeps laid out; past it they are all laid out again as they are wanted.")

(defstruct (font (:constructor %make-font (handle ascent descent)))
  "A font of the shell's, and the lines laid out in it, by their strings."
  (handle 0 :type fixnum :read-only t)
  (ascent 0f0 :type single-float :read-only t)
  (descent 0f0 :type single-float :read-only t)
  (lines (make-hash-table :test 'equal) :read-only t))

(defun make-font (native name size weight tracking)
  "The font the shell has for NAME at SIZE points of WEIGHT, a number, with TRACKING."
  (let ((handle (n:native-font native name (float size 1f0) weight (float tracking 1f0))))
    (multiple-value-bind (ascent descent) (n:native-font-metrics native handle)
      (%make-font handle (float ascent 1f0) (float descent 1f0)))))

(defstruct (line (:constructor %make-line (string width ascent descent glyphs fonts xs ys carets)))
  (string "" :type string :read-only t)
  (width 0f0 :type single-float :read-only t)
  (ascent 0f0 :type single-float :read-only t)
  (descent 0f0 :type single-float :read-only t)
  (glyphs nil :type (simple-array fixnum (*)) :read-only t)
  (fonts nil :type (simple-array fixnum (*)) :read-only t)
  (xs nil :type (simple-array single-float (*)) :read-only t)
  (ys nil :type (simple-array single-float (*)) :read-only t)
  (carets nil :type (simple-array single-float (*)) :read-only t)
  ;; Where each glyph is in the glyph texture, while it is the same one (GENERATION).
  (places nil)
  (generation 0 :type fixnum))

(defun line-of (native font string)
  "STRING laid out in FONT: the one kept, or a new one."
  (let ((lines (font-lines font)))
    (or (gethash string lines)
        (multiple-value-bind (width ascent descent glyphs fonts xs ys carets)
            (n:native-shape native (font-handle font) string)
          (when (>= (hash-table-count lines) +lines-kept+)
            (clrhash lines))
          (let ((copy (copy-seq string)))
            (setf (gethash copy lines)
                  (%make-line copy (float width 1f0) (float ascent 1f0) (float descent 1f0)
                              glyphs fonts xs ys carets)))))))

;;; --- measuring ---

(defun measure (native font string)
  "The width, ascent and descent of STRING in FONT."
  (let ((line (line-of native font string)))
    (values (line-width line) (line-ascent line) (line-descent line))))

(defun line-caret (line index)
  (aref (line-carets line) (utf16:utf16-index (line-string line) index)))

(defun caret-x (native font string index)
  "How far along the caret is before the character INDEX of STRING."
  (line-caret (line-of native font string) index))

(defun index-at-x (native font string x)
  "The index of the character whose caret is nearest X."
  (let ((line (line-of native font string))
        (best 0)
        (near most-positive-single-float))
    (loop :for index :from 0 :to (length string)
          :for far = (abs (- (line-caret line index) (float x 1f0)))
          :when (< far near)
            :do (setf best index
                      near far))
    best))

(defun caret-rect (native font string index)
  "The rectangle of the caret before INDEX, from the top left of the line: x, y, width, height."
  (let ((line (line-of native font string)))
    (values (line-caret line index) 0f0 1f0 (+ (line-ascent line) (line-descent line)))))

;;; --- breaking a paragraph ---

(defun hard-break-p (character)
  (member (char-code character) '(10 13 #x2028 #x2029)))

(defun break-lines (native font string width)
  "STRING as lines no wider than WIDTH where it can be: a list of (START END) that covers it. What
ends a line is its last character."
  (let ((string (coerce string 'simple-string))
        (length (length string))
        (lines '())
        (start 0))
    (if (zerop length)
        (list (list 0 0))
        (loop :while (< start length)
              :do (let* ((feed (position-if #'hard-break-p string :start start))
                         (stop (if feed (1+ feed) length))
                         (piece (subseq string start stop))
                         (from 0))
                    (loop :while (< from (length piece))
                          :do (let* ((units (n:native-line-break native (font-handle font) piece
                                                                 (utf16:utf16-index piece from)
                                                                 (float width 1f0)))
                                     ;; Never none, or this would not end.
                                     (to (min (length piece)
                                              (max (1+ from) (utf16:lisp-index piece units)))))
                                (push (list (+ start from) (+ start to)) lines)
                                (setf from to)))
                    (setf start stop))
              :finally (return (nreverse lines))))))

;;; --- the textures ---

(define-condition atlas-full (app-instance:glyphs-full)
  ((what :initarg :what :reader atlas-full-what))
  (:report (lambda (condition stream)
             (format stream "A texture is full (~a)." (atlas-full-what condition)))))

(defstruct (atlases (:constructor %make-atlases (scale)))
  "What is where in the shell's glyph and image textures."
  (scale 2f0 :type single-float)
  ;; A glyph's place by (font, glyph), and -1 for one that marks nothing.
  (glyphs (make-hash-table :test 'eql) :read-only t)
  (glyph-count 0 :type fixnum)
  (generation 1 :type fixnum)
  (glyph-packer (shelf:make-shelf-packer n:+glyph-atlas-size+ n:+glyph-atlas-size+) :read-only t)
  (widths (make-array n:+glyph-capacity+ :element-type 'single-float :initial-element 0f0)
   :type (simple-array single-float (*)) :read-only t)
  (heights (make-array n:+glyph-capacity+ :element-type 'single-float :initial-element 0f0)
   :type (simple-array single-float (*)) :read-only t)
  (bearing-xs (make-array n:+glyph-capacity+ :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (*)) :read-only t)
  (bearing-ys (make-array n:+glyph-capacity+ :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (*)) :read-only t)
  (images (make-hash-table :test 'eql) :read-only t)
  (image-packer (shelf:make-shelf-packer n:+image-atlas-size+ n:+image-atlas-size+) :read-only t))

(defun make-atlases (scale)
  "Empty textures, whose glyphs are drawn at SCALE pixels a point."
  (%make-atlases (float scale 1f0)))

(defun clear-atlases (native atlases)
  "Forget every glyph and image, so that the textures have all their room."
  (clrhash (atlases-glyphs atlases))
  (setf (atlases-glyph-count atlases) 0)
  (incf (atlases-generation atlases))
  (shelf:reset-shelf-packer (atlases-glyph-packer atlases))
  (clrhash (atlases-images atlases))
  (shelf:reset-shelf-packer (atlases-image-packer atlases))
  (n:native-glyphs-reset native)
  (n:native-images-reset native))

(defun glyph-place (native atlases font glyph)
  "Where GLYPH of FONT is in the glyph texture, drawn there now if it was not; -1 if it marks
nothing."
  (let ((key (+ (* font #x1000000) glyph))
        (scale (atlases-scale atlases)))
    (or (gethash key (atlases-glyphs atlases))
        (setf (gethash key (atlases-glyphs atlases))
              (multiple-value-bind (width height bearing-x bearing-y)
                  (n:native-glyph-bounds native font glyph scale)
                (if (or (zerop width) (zerop height))
                    -1
                    (let ((index (atlases-glyph-count atlases)))
                      (when (>= index n:+glyph-capacity+)
                        (error 'atlas-full :what "no room for another glyph's place"))
                      (multiple-value-bind (x y)
                          (shelf:shelf-pack (atlases-glyph-packer atlases) (1+ width) (1+ height))
                        (unless x
                          (error 'atlas-full :what "no room for another glyph"))
                        (n:native-glyph-draw native font glyph scale index x y width height)
                        (setf (aref (atlases-widths atlases) index) (/ width scale)
                              (aref (atlases-heights atlases) index) (/ height scale)
                              (aref (atlases-bearing-xs atlases) index) bearing-x
                              (aref (atlases-bearing-ys atlases) index) bearing-y)
                        (incf (atlases-glyph-count atlases))
                        index))))))))

(defun image-index (native atlases image)
  "Where IMAGE is in the image texture, copied there now if it was not."
  (let ((table (atlases-images atlases))
        (id (image:image-id image)))
    (or (gethash id table)
        (let ((index (hash-table-count table))
              (width (image:image-pixel-width image))
              (height (image:image-pixel-height image)))
          (when (or (> width n:+image-atlas-size+) (> height n:+image-atlas-size+))
            (error 'image:image-too-large :width width :height height :size n:+image-atlas-size+))
          (when (>= index n:+image-capacity+)
            (error 'atlas-full :what "no room for another image's place"))
          (multiple-value-bind (x y)
              (shelf:shelf-pack (atlases-image-packer atlases) width height)
            (unless x
              (error 'atlas-full :what "no room for another image"))
            (n:native-image-draw native index x y width height (image:image-pixels image))
            (setf (gethash id table) index))))))

;;; --- glyph commands ---

(defun places-of (native atlases line)
  "The place of each glyph of LINE, found once and kept with it."
  (unless (= (line-generation line) (atlases-generation atlases))
    (let ((places (make-array (length (line-glyphs line)) :element-type 'fixnum)))
      (dotimes (i (length places))
        (setf (aref places i)
              (glyph-place native atlases (aref (line-fonts line) i) (aref (line-glyphs line) i))))
      (setf (line-places line) places
            (line-generation line) (atlases-generation atlases))))
  (line-places line))

(defun push-line (native atlases display-list font string x baseline color turn)
  "Append a glyph command for each glyph of STRING in FONT, which starts at X with its baseline at
BASELINE, turned TURN (NIL, :UP or :DOWN, as CONTEXT-PUSH-TEXT). Glyphs are put on whole pixels, as
a desktop's renderers put them. Returns how many commands were added."
  (let* ((line (line-of native font string))
         (places (places-of native atlases line))
         (scale (atlases-scale atlases))
         (inverse (/ 1f0 scale))
         (x (float x 1f0))
         (baseline (float baseline 1f0))
         (start-x (round (* scale x)))
         (start-y (round (* scale baseline)))
         (added 0))
    (dotimes (i (length places) added)
      (let ((index (aref (the (simple-array fixnum (*)) places) i)))
        (when (>= index 0)
          (let ((width (aref (atlases-widths atlases) index))
                (height (aref (atlases-heights atlases) index))
                (bearing-x (aref (atlases-bearing-xs atlases) index))
                (bearing-y (aref (atlases-bearing-ys atlases) index))
                (along (aref (line-xs line) i))
                (up (aref (line-ys line) i))
                (parameter (float index 1f0)))
            (ecase turn
              ((nil)
               (dl:push-glyph display-list
                              (* inverse (+ (round (* scale (+ x along))) bearing-x))
                              (* inverse (- (round (* scale (- baseline up))) bearing-y))
                              width height parameter color))
              (:up
               (let ((forward (+ (round (* scale along)) bearing-x))
                     (across (- (+ (round (* scale up)) bearing-y))))
                 (dl:push-glyph display-list
                                (* inverse (+ start-x across))
                                (* inverse (- start-y forward (round (* scale width))))
                                height width parameter color :up)))
              (:down
               (let ((forward (+ (round (* scale along)) bearing-x))
                     (across (- (+ (round (* scale up)) bearing-y))))
                 (dl:push-glyph display-list
                                (* inverse (- start-x across (round (* scale height))))
                                (* inverse (+ start-y forward))
                                height width parameter color :down))))
            (incf added)))))))
