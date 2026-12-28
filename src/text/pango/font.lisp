(defpackage #:almighty-bolt/text/pango/font
  (:use #:cl)
  (:local-nicknames (#:common #:almighty-bolt/text/common)
                    (#:pango #:almighty-bolt/text/pango/pango))
  (:export #:font
           #:make-font
           #:system-font
           #:font-name
           #:font-size
           #:font-weight
           #:font-tracking
           #:font-face-name
           #:font-description
           #:weight-number
           #:load-font-file
           #:font-ascent
           #:font-descent
           #:font-leading
           #:font-line-height
           #:font-lines
           #:font-older-lines))

(in-package #:almighty-bolt/text/pango/font)

;;; A font at a size, over Pango: the same API as the Core Text and DirectWrite ones, so that the
;;; host, the draw code and the tests ask all alike. It wraps a font description of exactly one face
;;; of a family, which lines are laid out in, and caches the lines shaped with it (see the line
;;; module). The face is chosen here, as on the other platforms, and not left to Fontconfig's
;;; matching: the upright face of the family nearest the weight, of the family's usual width.
;;;
;;; Fonts are never released; they live as long as the process.

(defstruct (font (:constructor %make-font))
  (name "" :type string :read-only t)
  (size 0f0 :type single-float :read-only t)
  ;; How heavy it is, 1 to 1000 as CSS has it (400 regular, 700 bold), as asked for; and the points
  ;; of space after each character.
  (weight 400 :type (integer 1 1000) :read-only t)
  (tracking 0f0 :type single-float :read-only t)
  ;; The PangoFontDescription lines are laid out in, and the run font of its face.
  (description nil :read-only t)
  (run-font 0 :type fixnum :read-only t)
  (ascent 0f0 :type single-float :read-only t)
  (descent 0f0 :type single-float :read-only t)
  (leading 0f0 :type single-float :read-only t)
  ;; The lines shaped with this font, in two generations (see GET-LINE in the line module).
  (lines (make-hash-table :test 'equal))
  (older-lines (make-hash-table :test 'equal)))

(defun weight-number (weight)
  "WEIGHT as a number from 1 to 1000: a number, or one of the names of +WEIGHTS+ (NIL is regular)."
  (common:weight-number weight))

;;; --- families and faces ---

(defparameter *substitutes*
  (let ((sans '("Liberation Sans" "Arimo" "Nimbus Sans" "TeX Gyre Heros"))
        (mono '("DejaVu Sans Mono" "Liberation Mono" "Noto Sans Mono"))
        (courier '("Liberation Mono" "Cousine" "Nimbus Mono PS"))
        (times '("Liberation Serif" "Tinos" "Nimbus Roman"))
        (grande '("DejaVu Sans" "Noto Sans")))
    `(("Helvetica" ,@sans) ("Helvetica Neue" ,@sans) ("Arial" ,@sans)
      ("Menlo" ,@mono) ("Monaco" ,@mono) ("SF Mono" ,@mono) ("Consolas" ,@mono)
      ("Courier" ,@courier) ("Courier New" ,@courier)
      ("Times" ,@times) ("Times New Roman" ,@times)
      ("Lucida Grande" ,@grande) ("Geneva" ,@grande) ("Segoe UI" ,@grande)))
  "For a family a Linux system may not have that macOS or Windows does, the families to use instead,
the first the system has: those whose letters have the same widths (Liberation Sans is Arial's, which
are Helvetica's), or at least the same kind (DejaVu Sans Mono, which Menlo was made from). The
library's own theme and many apps name those systems' fonts, and a font the system lacks would
otherwise be the system's, which is not monospaced.")

(defun resolve-family (name)
  "The faces (see PANGO:LIST-FACES) of the family NAME stands for: \"System\" is the system's
sans-serif and \"System Mono\" its monospaced font; a name the system lacks is one of its
*SUBSTITUTES*, or the system's own when there is none of those."
  (cond ((string-equal name "System")
         (pango:list-faces (pango:generic-family "sans-serif")))
        ((string-equal name "System Mono")
         (pango:list-faces (pango:generic-family "monospace")))
        (t
         (or (pango:list-faces name)
             (loop :for each :in (rest (assoc name *substitutes* :test #'string-equal))
                   :thereis (pango:list-faces each))
             (resolve-family "System")))))

(defun nearest-face (faces weight)
  "Of FACES, the upright one nearest WEIGHT among those nearest the usual width; if none is upright,
the one nearest among all. Of two as near, the lighter."
  ;; A variable font's own entry has no one weight; its named faces do, and are listed beside it.
  (let* ((weighted (or (remove-if-not (lambda (face) (getf face :weight)) faces) faces))
         (upright (remove-if-not (lambda (face) (zerop (getf face :slant))) weighted))
         (best nil)
         (distance nil))
    (dolist (face (or upright weighted) best)
      ;; The width first (a step in width outweighs any in weight), then the weight.
      (let* ((heavy (or (getf face :weight) weight))
             (d (list (abs (- (getf face :width) 100)) (abs (- heavy weight)) heavy)))
        (when (or (null best)
                  (loop :for mine :in d
                        :for held :in distance
                        :when (/= mine held) :return (< mine held)))
          (setf best face distance d))))))

(defun stretch-of (width)
  "Pango's stretch (0, ultra condensed, to 8, ultra expanded; 4 is the usual) for Fontconfig's WIDTH."
  (let ((widths '(50 63 75 87 100 113 125 150 200)))
    (position (reduce (lambda (a b) (if (<= (abs (- width a)) (abs (- width b))) a b)) widths)
              widths)))

(defun describe-face (face weight size)
  "A new PangoFontDescription of exactly FACE, at SIZE points."
  (let ((description (pango:pango-font-description-new)))
    (pango:pango-font-description-set-family description (getf face :family))
    (pango:pango-font-description-set-weight description (or (getf face :weight) weight))
    ;; PANGO_STYLE_NORMAL, _OBLIQUE, _ITALIC, for Fontconfig's slants 0, 110 and 100.
    (pango:pango-font-description-set-style description
                                            (case (getf face :slant) (0 0) (100 2) (t 1)))
    (pango:pango-font-description-set-stretch description (stretch-of (getf face :width)))
    (pango:pango-font-description-set-absolute-size description (* size (float pango:+scale+ 1d0)))
    description))

(defun make-font (name size &optional weight (tracking 0))
  "The font called NAME (such as \"DejaVu Sans\" or \"Noto Sans Mono\") at SIZE points, of WEIGHT (a
number from 1 to 1000, or a name such as :regular, :medium or :bold: see WEIGHT-NUMBER), with TRACKING
points of space after each character. The face is the upright one of NAME's family whose weight is
nearest WEIGHT; if the system has no font called NAME, it is the system's own font. \"System\" is the
system's sans-serif font, and \"System Mono\" its monospaced one."
  (pango:with-text-lock
    (let* ((weight (weight-number weight))
           (face (nearest-face (resolve-family name) weight))
           (description (describe-face face weight (float size 1d0)))
           (run-font (pango:load-run-font description size))
           (record (pango:run-font-record run-font)))
      (%make-font :name name
                  :size (float size 1f0)
                  :weight weight
                  :tracking (float tracking 1f0)
                  :description description
                  :run-font run-font
                  :ascent (pango:run-font-ascent record)
                  :descent (pango:run-font-descent record)
                  :leading (pango:run-font-leading record)))))

(defun font-face-name (font)
  "The PostScript name of the face FONT is drawn in, such as \"DejaVuSans-Bold\"."
  (pango:run-font-face-name (pango:run-font-record (font-run-font font))))

(defun system-font (size)
  "The system user interface font at SIZE points."
  (make-font "System" size))

(defun font-line-height (font)
  "The distance between baselines: ascent, descent and leading."
  (+ (font-ascent font) (font-descent font) (font-leading font)))

;;; --- fonts from files ---

(defvar *loaded-files* (make-hash-table :test 'equal)
  "The families of each font file loaded, by its name.")

(defun forget-loaded-fonts ()
  (clrhash *loaded-files*))

(pushnew 'forget-loaded-fonts sb-ext:*save-hooks*)

(defun load-font-file (path)
  "Make the fonts in the file at PATH (a .ttf, .otf or .ttc) ones that this process can ask for by
name, as if they were installed, until it ends; nothing is installed for the person. Returns the
names of their families, as a font is asked for by. A file loaded already is loaded again without
complaint. Load a font before the window first asks for it: a window keeps the fonts it was given,
and one it asked for by a name it did not have then is the system font."
  (let ((file (probe-file path)))
    (unless file
      (error "There is no font file ~a." path))
    (let ((name (uiop:native-namestring file)))
      (pango:with-text-lock
        (or (gethash name *loaded-files*)
            (setf (gethash name *loaded-files*)
                  (or (pango:add-font-file name)
                      (error "The fonts in ~a could not be loaded." name))))))))
