(defpackage #:almighty-bolt/t/text/line
  (:use #:cl #:lisp-unit2)
  (:local-nicknames #+darwin (#:objc #:almighty-bolt/platform/macos/objc)
                    #+darwin (#:font #:almighty-bolt/text/font)
                    #+darwin (#:line #:almighty-bolt/text/line)
                    #+darwin (#:macos-host #:almighty-bolt/platform/macos/host)
                    #+win32 (#:font #:almighty-bolt/text/directwrite/font)
                    #+win32 (#:line #:almighty-bolt/text/directwrite/line)
                    #+win32 (#:windows-host #:almighty-bolt/platform/windows/host)
                    #+linux (#:font #:almighty-bolt/text/pango/font)
                    #+linux (#:line #:almighty-bolt/text/pango/line)
                    #+linux (#:linux-host #:almighty-bolt/platform/linux/host)
                    #+linux (#:raster #:almighty-bolt/text/pango/glyph-raster)
                    (#:core #:almighty-bolt/internals)))

(in-package #:almighty-bolt/t/text/line)

;;; The text engine through the measurement API: Core Text on macOS, DirectWrite on Windows, Pango
;;; on Linux, the same tests for all. They use fonts that ship with the system (each platform's
;;; below), and compare widths with each other and with bounds rather than with exact numbers, which
;;; change a little between operating system versions. A Linux distribution does not fix which fonts
;;; it has: these need Liberation, DejaVu, Noto Sans CJK and Lato (Debian's and Ubuntu's
;;; fonts-liberation, fonts-dejavu-core, fonts-noto-cjk and fonts-lato).

;;; --- what differs between the platforms: their fonts, and how a text engine is called ---

(defparameter *sans* #+darwin "Helvetica" #+win32 "Arial" #+linux "Liberation Sans"
  "A proportional font every machine of the platform has.")

(defparameter *mono* #+darwin "Menlo" #+win32 "Consolas" #+linux "DejaVu Sans Mono"
  "A monospaced one.")

(defparameter *family-of-weights* #+darwin "Helvetica Neue" #+win32 "Segoe UI" #+linux "Lato"
  "A family with faces of several weights.")

(defparameter *faces-by-weight*
  ;; What each weight asked of *FAMILY-OF-WEIGHTS* gives: by name and by number the face of that
  ;; weight, and between two the nearer. Helvetica Neue's black face is condensed, and one as narrow
  ;; is not what was asked for, so its heaviest as wide as the regular is its bold. Segoe UI's
  ;; medium would be 500, which it has not: 400 and 600 are as near, and the lighter is taken. Lato
  ;; has a face of each weight here.
  #+darwin '((:regular "HelveticaNeue") (400 "HelveticaNeue") (:light "HelveticaNeue-Light")
             (300 "HelveticaNeue-Light") (:medium "HelveticaNeue-Medium") (500 "HelveticaNeue-Medium")
             (:bold "HelveticaNeue-Bold") (700 "HelveticaNeue-Bold") (:black "HelveticaNeue-Bold")
             (520 "HelveticaNeue-Medium") (680 "HelveticaNeue-Bold"))
  #+win32 '((:regular "SegoeUI") (400 "SegoeUI") (:light "SegoeUI-Light") (300 "SegoeUI-Light")
             (:medium "SegoeUI") (500 "SegoeUI") (600 "SegoeUI-Semibold") (:bold "SegoeUI-Bold")
             (700 "SegoeUI-Bold") (:black "SegoeUIBlack") (520 "SegoeUI-Semibold") (680 "SegoeUI-Bold"))
  #+linux '((:regular "Lato-Regular") (400 "Lato-Regular") (:light "Lato-Light") (300 "Lato-Light")
            (:medium "Lato-Medium") (500 "Lato-Medium") (:bold "Lato-Bold") (700 "Lato-Bold")
            (:black "Lato-Black") (520 "Lato-Medium") (680 "Lato-Bold")))

(defparameter *system-faces*
  ;; The faces of "System" at 400 and 700, and a name that is not the system's font asked for by
  ;; its own name: San Francisco has none Core Text knows (it gives Helvetica for "SF Pro"), and
  ;; Windows's is the message font, Segoe UI, not Windows 11's Segoe UI Variable. On Linux the
  ;; system's font is the one Fontconfig gives for "sans-serif", which each distribution chooses.
  #+darwin '(".SFNS-Regular" ".SFNS-Bold" "SF Pro")
  #+win32 '("SegoeUI" "SegoeUI-Bold" "Segoe UI Variable Text")
  #+linux (flet ((fontconfigs (pattern)
                   (uiop:run-program (list "fc-match" "-f" "%{postscriptname}" pattern)
                                     :output :string)))
            (list (fontconfigs "sans-serif") (fontconfigs "sans-serif:bold") "Liberation Serif")))

(defmacro with-text-engine (&body body)
  "Run BODY as the text engine is called: on macOS with the floating-point traps masked and in an
autorelease pool."
  #+darwin `(objc:with-masked-float-traps (objc:with-autorelease-pool ,@body))
  #-darwin `(progn ,@body))

(defun font-object (font)
  "What the system makes of FONT: two fonts are two of these."
  #+darwin (font:font-ct-font font)
  #+win32 (font:font-format font)
  #+linux (font:font-description font))

(defun make-window-context ()
  "The context of a host, with no window, whose fonts are the text engine's."
  #+darwin (macos-host:make-mac-context :width 100f0 :height 100f0 :scale 1f0)
  #+win32 (windows-host:make-win-context :width 100f0 :height 100f0 :scale 1f0)
  #+linux (linux-host:make-linux-context :width 100f0 :height 100f0 :scale 1f0))

(defmacro with-fonts ((sans mono) &body body)
  `(with-text-engine
     (let ((,sans (font:make-font *sans* 16))
           (,mono (font:make-font *mono* 12)))
       (declare (ignorable ,sans ,mono))
       ,@body)))

(defun close-to (expected actual &optional (tolerance 0.01))
  (<= (abs (- expected actual)) tolerance))

;;; --- measuring ---

(define-test a-font-knows-its-metrics ()
  (with-fonts (sans mono)
    (assert-eql 16f0 (font:font-size sans))
    (assert-true (< 10 (font:font-ascent sans) 20))
    (assert-true (< 1 (font:font-descent sans) 8))
    (assert-true (< (* 0.9 (font:font-size sans))
                    (font:font-line-height sans)
                    (* 1.5 (font:font-size sans))))
    (assert-true (typep (font:font-ascent sans) 'single-float))))

(define-test the-width-of-a-string-is-reasonable ()
  (with-fonts (sans mono)
    (assert-eql 0f0 (line:measure-text sans ""))
    (let ((width (line:measure-text sans "Hello")))
      (assert-true (typep width 'single-float))
      (assert-true (< 25 width 60) width))
    (assert-true (> (line:measure-text sans "Hello, world")
                    (line:measure-text sans "Hello")))))

(define-test measuring-returns-width-ascent-and-descent ()
  (with-fonts (sans mono)
    (multiple-value-bind (width ascent descent) (line:measure-text sans "Hello")
      (assert-true (plusp width))
      (assert-true (close-to (font:font-ascent sans) ascent 0.5))
      (assert-true (close-to (font:font-descent sans) descent 0.5)))))

(define-test a-monospaced-font-gives-every-character-the-same-width ()
  (with-fonts (sans mono)
    (let ((one (line:measure-text mono "i")))
      (assert-true (close-to one (line:measure-text mono "W")))
      (assert-true (close-to (* 4 one) (line:measure-text mono "iiii")))
      (assert-true (close-to (line:measure-text mono "iiii") (line:measure-text mono "WWWW"))))))

(define-test system-and-system-mono-are-the-systems-own-fonts-at-any-weight ()
  (with-text-engine
    (flet ((width (name weight text)
             (line:measure-text (font:make-font name 13 weight) text))
           (face (name weight)
             (font:font-face-name (font:make-font name 13 weight))))
      (destructuring-bind (regular bold other) *system-faces*
        (assert-equal regular (face "System" 400))
        (assert-equal bold (face "System" 700))
        (assert-false (equal (face other 400) (face "System" 400))))
      ;; Its monospaced design: every character as wide, at each weight.
      (dolist (weight '(400 500 700))
        (assert-true (close-to (width "System Mono" weight "iiii")
                               (width "System Mono" weight "MMMM"))
                     weight))
      (assert-false (close-to (width "System" 400 "iiii") (width "System" 400 "MMMM")))
      (assert-false (equal (face "System Mono" 400) (face "System Mono" 700))))))

(define-test the-fonts-the-librarys-theme-names-are-on-every-platform ()
  ;; The theme's text is in Helvetica and its code in Menlo, which macOS has. Windows has neither,
  ;; and gives Arial, whose letters are Helvetica's widths, so that a window is laid out as on the
  ;; Mac, and a monospaced font for Menlo.
  (with-text-engine
    (let ((helvetica (font:make-font "Helvetica" 16))
          (menlo (font:make-font "Menlo" 13)))
      (assert-true (close-to 36.46 (line:measure-text helvetica "Hello") 0.05)
                   (line:measure-text helvetica "Hello"))
      (assert-true (close-to (line:measure-text menlo "iiii") (line:measure-text menlo "MMMM"))))))

(define-test the-width-of-two-letters-is-about-the-sum-of-their-widths ()
  ;; Kerning moves them a little, so this is not exact.
  (with-fonts (sans mono)
    (assert-true (close-to (+ (line:measure-text sans "a") (line:measure-text sans "b"))
                           (line:measure-text sans "ab") 1.0))))

(define-test text-in-other-scripts-gets-fonts-that-have-the-glyphs ()
  ;; The font has no Japanese: the text engine substitutes a font for those glyphs, and the line
  ;; records which font each glyph came from.
  (with-fonts (sans mono)
    (let ((line (line:get-line sans "Hello こんにちは")))
      (assert-true (> (length (remove-duplicates (line:text-line-glyph-fonts line))) 1))
      (assert-true (> (line:text-line-width line) (line:measure-text sans "Hello"))))))

(define-test a-line-partly-in-a-taller-font-is-as-tall-as-that-font ()
  ;; The font substituted for the Japanese is taller than the Latin one (on macOS by 1.8 points at
  ;; 16, on Windows by 2.8), and so is the line it is in, so that the line's box holds it.
  (with-fonts (sans mono)
    (let ((latin (nth-value 1 (line:measure-text sans "Hello")))
          (mixed (nth-value 1 (line:measure-text sans "Hello こんにちは"))))
      (assert-true (> mixed (+ latin 1)) latin mixed))))

(define-test a-line-holds-a-glyph-and-position-for-each-character ()
  (with-fonts (sans mono)
    (let ((line (line:get-line sans "abc")))
      (assert-eql 3 (line:text-line-glyph-count line))
      (assert-eql 3 (length (line:text-line-glyphs line)))
      (assert-eql 0f0 (aref (line:text-line-xs line) 0))
      (assert-true (< (aref (line:text-line-xs line) 0)
                      (aref (line:text-line-xs line) 1)
                      (aref (line:text-line-xs line) 2))))))

;;; --- carets ---

(define-test the-caret-moves-from-the-start-to-the-end-of-the-line ()
  (with-fonts (sans mono)
    (let* ((text "Hello, world")
           (line (line:get-line sans text)))
      (assert-true (close-to 0f0 (line:caret-x line 0)))
      (assert-true (close-to (line:text-line-width line) (line:caret-x line (length text)) 0.1))
      (loop :for i :from 1 :to (length text)
            :do (assert-true (> (line:caret-x line i) (line:caret-x line (1- i)))
                             i)))))

(define-test a-click-at-a-caret-finds-that-index ()
  (with-fonts (sans mono)
    (let* ((text "Hello, world")
           (line (line:get-line sans text)))
      (dotimes (i (length text))
        (assert-eql i (line:index-at-x line (+ (line:caret-x line i) 0.5f0)) i)))))

(define-test a-click-outside-the-line-finds-the-ends ()
  (with-fonts (sans mono)
    (let ((line (line:get-line sans "Hello")))
      (assert-eql 0 (line:index-at-x line -50f0))
      (assert-eql 5 (line:index-at-x line 500f0)))))

(define-test the-caret-rectangle-is-a-point-wide-and-a-line-tall ()
  (with-fonts (sans mono)
    (let ((line (line:get-line sans "Hello")))
      (multiple-value-bind (x y width height) (line:caret-rect line 2)
        (assert-true (close-to (line:caret-x line 2) x))
        (assert-eql 0f0 y)
        (assert-eql 1f0 width)
        (assert-true (close-to (+ (line:text-line-ascent line) (line:text-line-descent line))
                               height))))))

(define-test an-index-outside-the-string-is-an-error ()
  (with-fonts (sans mono)
    (let ((line (line:get-line sans "Hello")))
      (assert-error 'error (line:caret-x line 6))
      (assert-error 'error (line:caret-x line -1)))))

(define-test indices-count-characters-not-utf-16-units ()
  ;; The emoji is two UTF-16 units but one character.
  (with-fonts (sans mono)
    (let* ((text (format nil "a~cb" (code-char #x1F600)))
           (line (line:get-line sans text)))
      (assert-eql 3 (length text))
      (assert-true (< (line:caret-x line 0) (line:caret-x line 1)
                      (line:caret-x line 2) (line:caret-x line 3)))
      (assert-eql 2 (line:index-at-x line (+ (line:caret-x line 2) 0.5f0)))
      (assert-eql 3 (line:index-at-x line 1000f0)))))

;; Not on Windows, where it has not been run: DirectWrite breaks a line at these even when it is not
;; wrapping.
#-win32
(define-test a-line-stays-one-line-whatever-would-break-it ()
  (with-fonts (sans mono)
    (let ((joined (line:get-line sans "abcd")))
      ;; Line feed, return, both, the line and paragraph separators, next line, the two tabs down.
      (dolist (codes '((10) (13) (13 10) (#x2028) (#x2029) (#x85) (11) (12)))
        (let* ((text (format nil "ab~{~c~}cd" (mapcar #'code-char codes)))
               (line (line:get-line sans text))
               (end (length text)))
          ;; None of them has a width, and what follows them is after what came before.
          (assert-true (close-to (line:text-line-width joined) (line:text-line-width line) 0.1) codes)
          (assert-true (close-to (line:caret-x joined 3) (line:caret-x line (1- end)) 0.1) codes)
          (assert-true (close-to (line:text-line-ascent joined) (line:text-line-ascent line)) codes)
          (assert-eql end (line:index-at-x line 500f0) codes))))))

;;; --- breaking a paragraph ---

(define-test a-paragraph-breaks-into-lines-that-fit ()
  (with-fonts (sans mono)
    (let* ((text "the quick brown fox jumps over the lazy dog")
           (lines (line:break-lines sans text 100)))
      (assert-true (>= (length lines) 3) lines)
      ;; They cover the string without gaps or overlap.
      (assert-eql 0 (first (first lines)))
      (assert-eql (length text) (second (car (last lines))))
      (loop :for (previous next) :on lines
            :while next
            :do (assert-eql (second previous) (first next)))
      ;; And each fits, trailing space aside.
      (dolist (range lines)
        (let ((piece (string-right-trim " " (subseq text (first range) (second range)))))
          (assert-true (<= (line:measure-text sans piece) 100.5) piece))))))

(define-test a-wide-enough-width-gives-one-line ()
  (with-fonts (sans mono)
    (assert-equal '((0 11)) (line:break-lines sans "hello world" 1000))
    (assert-equal '() (line:break-lines sans "" 100))))

(define-test a-newline-ends-a-line ()
  (with-fonts (sans mono)
    (let ((lines (line:break-lines sans (format nil "ab~%cd") 1000)))
      (assert-eql 2 (length lines))
      (assert-equal '(0 3) (first lines)))))

(define-test a-word-wider-than-the-width-gets-a-line-of-its-own ()
  (with-fonts (sans mono)
    (let ((lines (line:break-lines sans "unbelievably long" 10)))
      (assert-true (>= (length lines) 2))
      (assert-eql 0 (first (first lines)))
      (assert-eql 17 (second (car (last lines)))))))

(define-test breaking-counts-characters-after-an-emoji ()
  (with-fonts (sans mono)
    (let* ((text (format nil "~c ~c ~c" (code-char #x1F600) (code-char #x1F601) (code-char #x1F602)))
           (lines (line:break-lines sans text 1000)))
      (assert-equal (list (list 0 (length text))) lines))))

;;; --- the cache ---

(define-test the-same-string-in-the-same-font-is-one-line ()
  (with-fonts (sans mono)
    (assert-true (eq (line:get-line sans "Hello") (line:get-line sans "Hello")))
    (assert-false (eq (line:get-line sans "Hello") (line:get-line mono "Hello")))
    (assert-false (eq (line:get-line sans "Hello") (line:get-line sans "Hello!")))))

(define-test the-cache-is-not-fooled-by-a-string-that-changes ()
  (with-fonts (sans mono)
    (let* ((text (make-array 3 :element-type 'character :initial-contents "abc" :adjustable t))
           (line (line:get-line sans text)))
      (setf (char text 0) #\z)
      ;; The cache kept its own copy, so the old key still finds the old line.
      (assert-true (eq line (line:get-line sans "abc")))
      (assert-false (eq line (line:get-line sans text))))))

(define-test clearing-the-cache-forgets-lines ()
  (with-fonts (sans mono)
    (let ((line (line:get-line sans "Hello")))
      (line:clear-line-cache sans)
      (assert-false (eq line (line:get-line sans "Hello"))))))

;;; The cache is of two generations: what is used lately and what was used
;;; before; a font holds at most twice *LINES-PER-GENERATION* lines whatever it is asked to shape.

(defun cached (font)
  (+ (hash-table-count (font:font-lines font)) (hash-table-count (font:font-older-lines font))))

(define-test the-cache-holds-at-most-two-generations-of-lines ()
  (with-fonts (sans mono)
    (let ((line:*lines-per-generation* 10))
      (dotimes (i 500)
        (line:get-line sans (format nil "row ~d" i))
        (assert-true (<= (cached sans) 20) i))
      (assert-true (>= (cached sans) 10)))))

(define-test a-line-that-is-used-again-is-kept-and-one-that-is-not-is-let-go ()
  (with-fonts (sans mono)
    (let ((line:*lines-per-generation* 10))
      (let ((keep (line:get-line sans "keep"))
            (lose (line:get-line sans "lose")))
        ;; Eight more fill the first generation; the next turns it over.
        (dotimes (i 8) (line:get-line sans (format nil "a ~d" i)))
        (dotimes (i 3) (line:get-line sans (format nil "b ~d" i)))
        ;; "keep" is used now, and comes back to the first generation as it was.
        (assert-true (eq keep (line:get-line sans "keep")))
        ;; Two more turnovers: "lose" was in the one that went first.
        (dotimes (i 25) (line:get-line sans (format nil "c ~d" i)))
        (assert-false (eq lose (line:get-line sans "lose")))))))

(define-test a-line-shaped-again-after-it-was-let-go-is-the-same-line-to-the-eye ()
  (with-fonts (sans mono)
    (let* ((line:*lines-per-generation* 4)
           (width (line:measure-text sans "The same string")))
      (dotimes (i 100) (line:get-line sans (format nil "other ~d" i)))
      (assert-true (close-to width (line:measure-text sans "The same string"))))))

(define-test the-cache-of-another-font-is-not-touched-by-the-turnover-of-this-one ()
  (with-fonts (sans mono)
    (let ((line:*lines-per-generation* 5))
      (let ((mine (line:get-line mono "mine")))
        (dotimes (i 200) (line:get-line sans (format nil "row ~d" i)))
        (assert-true (eq mine (line:get-line mono "mine")))))))

;;; --- threads ---

;;; Pango's engine alone: the Core Text and DirectWrite ones take no lock.

#+linux
(define-test a-line-still-held-after-the-cache-let-it-go-still-answers ()
  ;; Another thread that asks much of a font can turn its cache over while this one has a line.
  (with-fonts (sans mono)
    (let* ((line (line:get-line sans "Held on to"))
           (caret (line:caret-x line 4)))
      (line:clear-line-cache sans)
      (dotimes (i 50) (line:get-line sans (format nil "taking its place ~d" i)))
      (assert-eql caret (line:caret-x line 4))
      (assert-eql 4 (line:index-at-x line (+ caret 0.5f0))))))

#+linux
(defun drawn (line i)
  "The glyph at I of LINE rasterized: its bitmap's width, height and ink, or NIL for one with none."
  (let ((bitmap (raster:rasterize-glyph (aref (line:text-line-glyph-fonts line) i)
                                        (aref (line:text-line-glyphs line) i)
                                        2)))
    (and bitmap (list (raster:glyph-bitmap-width bitmap)
                      (raster:glyph-bitmap-height bitmap)
                      (reduce #'+ (raster:glyph-bitmap-pixels bitmap))))))

#+linux
(defun measured-and-drawn (size shared)
  "What a thread that works in *SANS* at SIZE points, and measures in the font SHARED, is told."
  (let ((line:*lines-per-generation* 8)
        (own (font:make-font *sans* size)))
    (append
     (loop :for i :below 150
           :for text := (format nil "row ~d of the text" i)
           :for line := (line:get-line own text)
           :collect (list (line:text-line-width line)
                          (line:caret-x line 5)
                          (line:measure-text shared text)
                          (length (line:break-lines own text 40))
                          (drawn line 0)))
     ;; Every size of a face is one FreeType face, which each thread sets to its own: much drawing,
     ;; so that the others are often in the middle of theirs.
     (let ((line (line:get-line own "The quick brown fox jumps over the lazy dog")))
       (loop :repeat 60
             :append (loop :for i :below (line:text-line-glyph-count line)
                           :collect (drawn line i)))))))

#+linux
(define-test text-is-measured-and-drawn-from-several-threads-at-once ()
  ;; The same face at several sizes, and one font that all share, with little room in its cache.
  (let* ((sizes '(11 14 19 27))
         (shared (font:make-font *mono* 12))
         (alone (mapcar (lambda (size) (measured-and-drawn size shared)) sizes))
         (together (mapcar #'sb-thread:join-thread
                           (mapcar (lambda (size)
                                     (sb-thread:make-thread
                                      (lambda ()
                                        (handler-case (measured-and-drawn size shared)
                                          (error (condition) (princ-to-string condition))))))
                                   sizes))))
    (loop :for size :in sizes
          :for expected :in alone
          :for got :in together
          :do (assert-true (equalp expected got) size))))

;;; --- font files ---

(defun font-fixture ()
  "A font file that no system has installed, its family and its face's name: DejaVu Sans Mono's
oblique face (free to copy, its licence beside it), which neither macOS nor Windows has. Linux often
has it, so there the file is a copy whose names say BoltVu where they said DejaVu."
  (let ((file (asdf:system-relative-pathname "almighty-bolt/tests"
                                             "t/fixtures/fonts/DejaVuSansMono-Oblique.ttf")))
    #-linux (values file "DejaVu Sans Mono" "DejaVuSansMono-Oblique")
    #+linux (let ((bytes (with-open-file (in file :element-type '(unsigned-byte 8))
                           (let ((all (make-array (file-length in) :element-type '(unsigned-byte 8))))
                             (read-sequence all in)
                             all)))
                  ;; The same file every run, written over.
                  (copy (merge-pathnames "almighty-bolt-boltvu.ttf" (uiop:temporary-directory))))
              ;; The names are there as one byte a character, and as two (UTF-16, high byte first).
              (flet ((rename (old new)
                       (loop :for at := (search old bytes) :then (search old bytes :start2 (1+ at))
                             :while at
                             :do (replace bytes new :start1 at))))
                (rename (map 'vector #'char-code "DejaVu") (map 'vector #'char-code "BoltVu"))
                (rename (utf-16 "DejaVu") (utf-16 "BoltVu")))
              (with-open-file (out copy :direction :output :if-exists :supersede
                                        :element-type '(unsigned-byte 8))
                (write-sequence bytes out))
              (values copy "BoltVu Sans Mono" "BoltVuSansMono-Oblique"))))

#+linux
(defun utf-16 (string)
  (coerce (loop :for character :across string
                :append (list 0 (char-code character)))
          'vector))

;;; --- allocation ---
;;;
;;; The loops are functions compiled with this file: lisp-unit2 evaluates test
;;; bodies under a policy that allocates where compiled code does not.

(defun measure-repeatedly (font count)
  (let ((total 0f0))
    (declare (single-float total))
    (dotimes (i count)
      (incf total (line:measure-text font "Hello, world"))
      (incf total (line:text-line-width (line:get-line font "The quick brown fox"))))
    total))

(define-test shaping-a-new-line-allocates-little-more-than-the-line ()
  ;; A line of 37 characters is the arrays of its glyphs (18 bytes a glyph), its string and its
  ;; structure: about 950 bytes. Looking up the names of the system's constants made 340 bytes each,
  ;; a lookup of them five times a line, and the positions of the glyphs of a run were made in a
  ;; new array: together 1,400 bytes more.
  (with-fonts (sans mono)
    (let ((strings (coerce (loop :for i :below 3000
                                 :collect (format nil "~d the quick brown fox jumps over" (+ 100000 i)))
                           'vector)))
      (assert-eql 37 (length (aref strings 0)))
      (dotimes (i 100) (line:get-line mono (aref strings i)))
      (sb-ext:gc :full t)
      (let ((before (sb-ext:get-bytes-consed)))
        (loop :for i :from 100 :below 3000
              :do (line:get-line mono (aref strings i)))
        (let ((each (/ (- (sb-ext:get-bytes-consed) before) 2900.0)))
          (assert-true (< each 1500) each))))))

(define-test the-glyphs-of-a-line-are-the-same-whether-or-not-the-buffer-for-their-positions-was-big-enough ()
  ;; The buffer for the positions of a run grows when a run is longer than it; the line that makes
  ;; it grow and the ones after it must still be right.
  (with-fonts (sans mono)
    (let* ((short (line:shape-line mono "abc"))
           (long (line:shape-line mono (make-string 600 :initial-element #\m)))
           (again (line:shape-line mono "abc")))
      (assert-eql 600 (line:text-line-glyph-count long))
      (assert-true (close-to (* 599 (aref (line:text-line-xs long) 1))
                             (aref (line:text-line-xs long) 599) 0.5))
      (assert-equalp (line:text-line-xs short) (line:text-line-xs again))
      (assert-equalp (line:text-line-glyphs short) (line:text-line-glyphs again)))))

(define-test measuring-a-string-already-seen-allocates-nothing ()
  (with-fonts (sans mono)
    (measure-repeatedly sans 10)
    (let ((before (sb-ext:get-bytes-consed)))
      (measure-repeatedly sans 200000)
      (let ((delta (- (sb-ext:get-bytes-consed) before)))
        ;; 400,000 lookups. A cons or a boxed float each would be megabytes.
        (assert-true (< delta 300000) delta)))))

(define-test a-bold-font-is-another-font-and-wider ()
  (with-fonts (sans mono)
    (let ((bold (font:make-font *sans* 16 :bold)))
      (assert-false (eql (font-object sans) (font-object bold)))
      (assert-true (> (line:measure-text bold "Candle lighting 16:22")
                      (line:measure-text sans "Candle lighting 16:22"))))))

(define-test a-font-of-any-weight-is-the-face-of-its-family-nearest-it ()
  (with-text-engine
    (flet ((face (weight) (font:font-face-name (font:make-font *family-of-weights* 16 weight))))
      (loop :for (weight face) :in *faces-by-weight*
            :do (assert-equal face (face weight) weight))
      ;; A weight that is not one is said to be wrong.
      (assert-error 'error (font:make-font *family-of-weights* 16 :heavyish))
      (assert-error 'error (font:make-font *family-of-weights* 16 0)))))

(define-test tracking-is-space-after-each-character-in-measuring-carets-and-breaking ()
  (with-text-engine
    (let ((plain (font:make-font *sans* 16))
          (tracked (font:make-font *sans* 16 :regular 3)))
      (assert-false (eql (font-object plain) (font-object tracked)))
      ;; Three points after each of the six characters.
      (assert-true (< (abs (- (line:measure-text tracked "tracks")
                              (+ (line:measure-text plain "tracks") 18)))
                      0.01)
                   (list (line:measure-text tracked "tracks") (line:measure-text plain "tracks")))
      ;; The caret after the second character is further on by the space after the first and
      ;; by up to the space after the second (Core Text puts it in the middle of that space, DirectWrite
      ;; after it).
      (let ((further (- (line:caret-x (line:get-line tracked "tracks") 2)
                        (line:caret-x (line:get-line plain "tracks") 2))))
        (assert-true (<= 4.4 further 6.01) further))
      ;; Wider text breaks sooner: what fits in a width plainly does not when tracked.
      (let* ((text "one two three four five six")
             (width (line:measure-text plain text)))
        (assert-eql 1 (length (line:break-lines plain text (+ width 1))))
        (assert-true (> (length (line:break-lines tracked text (+ width 1))) 1))))))

;;; A click with wide tracking is as often in the space between two letters as on a letter.
(define-test a-click-in-wide-tracking-finds-the-nearer-caret ()
  (with-text-engine
    (let* ((line (line:get-line (font:make-font *sans* 16 :regular 20) "abcd"))
           (carets (loop :for i :to 4 :collect (line:caret-x line i))))
      (loop :for (left right) :on carets
            :for i :from 0
            :while right
            :do (flet ((at (part) (line:index-at-x line (+ left (* part (- right left))))))
                  (assert-eql i (at 0.4f0) i)
                  (assert-eql (1+ i) (at 0.6f0) i)))
      ;; Going right never goes back.
      (let ((found (loop :for x :from 0 :to (+ 5 (ceiling (line:text-line-width line)))
                         :collect (line:index-at-x line (float x 1f0)))))
        (assert-equal (sort (copy-list found) #'<) found)
        (assert-equal '(0 1 2 3 4) (remove-duplicates found))))))

(define-test a-window-s-fonts-are-kept-by-name-size-weight-and-tracking ()
  (with-text-engine
    (let ((context (make-window-context)))
      (flet ((font (&rest arguments) (apply #'core:context-font context *family-of-weights* 16
                                            arguments)))
        ;; The same object for the same arguments, so that asking again each frame makes nothing.
        (assert-eq (font :medium 2) (font :medium 2))
        (assert-eq (font) (font))
        ;; Another weight or tracking is another font.
        (assert-false (eq (font :medium) (font :bold)))
        (assert-false (eq (font :medium 2) (font :medium 0)))
        (assert-equal (second (assoc 500 *faces-by-weight*)) (font:font-face-name (font 500)))
        (assert-eql 2f0 (font:font-tracking (font :medium 2)))))))

(define-test a-font-file-is-loaded-and-its-fonts-asked-for-by-name ()
  ;; A family with no upright face, which the system does not have (see FONT-FIXTURE).
  (with-text-engine
    (multiple-value-bind (file family name) (font-fixture)
      (flet ((face () (font:font-face-name (font:make-font family 14))))
        ;; Unless it was loaded before (the process keeps it), the system has none of that name.
        (unless (equal name (face))
          (assert-false (search (subseq family 0 6) (face))))
        (assert-equal (list family) (font:load-font-file file))
        (assert-equal name (face))
        ;; Loaded again: no complaint. A weight asked of a family with no upright face is the face
        ;; it has.
        (assert-equal (list family) (font:load-font-file file))
        (assert-equal name (font:font-face-name (font:make-font family 14 :bold)))
        ;; A file that is not there says so.
        (assert-error 'error (font:load-font-file "/no/such/font.ttf"))))))
