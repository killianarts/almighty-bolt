(defpackage #:almighty-bolt/text-edit
  (:use #:cl)
  (:local-nicknames (#:event #:almighty-bolt/event))
  (:export #:text-state
           #:make-text-state
           #:text-state-string
           #:text-state-caret
           #:text-state-anchor
           #:text-state-upstream
           #:text-state-selection-start
           #:text-state-selection-end
           #:text-state-selection-p
           #:text-state-selected-string
           #:text-state=
           #:text-insert
           #:text-delete-backward
           #:text-delete-forward
           #:text-move
           #:text-select-all
           #:unit-range
           #:text-select-units
           #:text-place-caret
           #:text-replace
           #:edit-text))

(in-package #:almighty-bolt/text-edit)

;;; The editing of one line of text, as values, shared by everything that edits text. A
;;; TEXT-STATE is a string, a caret and an anchor: the text between them is the
;;; selection, and when they are the same there is none. It is never changed; each
;;; operation returns a new one (or the same one, if nothing happened), so that a
;;; widget can keep it in a box or in a table, and compare it with EQ to
;;; see whether an edit did anything. Indexes are in characters. How wide anything is
;;; comes from the text engine, which a state knows nothing about.

(defstruct (text-state (:constructor %make-text-state (string caret anchor &optional upstream))
                       (:copier nil))
  (string "" :type simple-string :read-only t)
  (caret 0 :type fixnum :read-only t)
  (anchor 0 :type fixnum :read-only t)
  ;; Where a long line goes on in the next, the end of the one and the start of the other are the same
  ;; index. True if a caret there is at the end of the line before (Cocoa's upstream affinity). Every
  ;; move and edit that does not say so leaves it false.
  (upstream nil :type boolean :read-only t))

(defun make-text-state (string &key (caret (length string)) (anchor caret))
  "A state holding STRING, with the caret at CARET (by default the end) and no selection
unless ANCHOR is given."
  (let ((string (coerce string 'simple-string))
        (end (length string)))
    (%make-text-state string (max 0 (min caret end)) (max 0 (min anchor end)))))

(defun text-state-selection-start (state)
  (min (text-state-caret state) (text-state-anchor state)))

(defun text-state-selection-end (state)
  (max (text-state-caret state) (text-state-anchor state)))

(defun text-state-selection-p (state)
  "True if some text is selected."
  (/= (text-state-caret state) (text-state-anchor state)))

(defun text-state-selected-string (state)
  (subseq (text-state-string state)
          (text-state-selection-start state) (text-state-selection-end state)))

(defun text-state= (a b)
  "True if A and B hold the same text, caret and anchor."
  (and (or (eq a b)
           (string= (text-state-string a) (text-state-string b)))
       (= (text-state-caret a) (text-state-caret b))
       (= (text-state-anchor a) (text-state-anchor b))))

(defun text-replace (state start end replacement)
  "STATE with the characters from START to END replaced by REPLACEMENT, and the caret
after what was put in."
  (let* ((string (text-state-string state))
         (new (concatenate 'simple-string (subseq string 0 start) replacement (subseq string end)))
         (caret (+ start (length replacement))))
    (%make-text-state new caret caret)))

(defun text-insert (state text)
  "STATE with TEXT in place of the selection, or at the caret if there is none."
  (if (and (zerop (length text)) (not (text-state-selection-p state)))
      state
      (text-replace state (text-state-selection-start state) (text-state-selection-end state)
                    text)))

(defun text-delete-backward (state &key word)
  "STATE without the selection, or without the character before the caret (with WORD, the part of a
word before it, and the spaces between)."
  (let ((caret (text-state-caret state)))
    (cond ((text-state-selection-p state) (text-insert state ""))
          ((zerop caret) state)
          (t (text-replace state (if word (word-start (text-state-string state) caret) (1- caret))
                           caret "")))))

(defun text-delete-forward (state &key word)
  "STATE without the selection, or without the character after the caret (with WORD, the part of a
word after it, and the spaces before)."
  (let ((caret (text-state-caret state))
        (string (text-state-string state)))
    (cond ((text-state-selection-p state) (text-insert state ""))
          ((= caret (length string)) state)
          (t (text-replace state caret (if word (word-right string caret) (1+ caret)) "")))))

(defun word-character-p (character)
  (or (alphanumericp character) (char= character #\_)))

(defun word-start (string index)
  "The index of the start of the word before INDEX."
  (let ((i index))
    (loop :while (and (plusp i) (not (word-character-p (char string (1- i))))) :do (decf i))
    (loop :while (and (plusp i) (word-character-p (char string (1- i)))) :do (decf i))
    i))

(defun word-end (string index)
  "The index of the end of the word after INDEX."
  (let ((i index) (end (length string)))
    (loop :while (and (< i end) (not (word-character-p (char string i)))) :do (incf i))
    (loop :while (and (< i end) (word-character-p (char string i))) :do (incf i))
    i))

(defun word-right (string index)
  "Where a move by a word to the right of INDEX goes: the end of the word on a Mac and on Linux, and
on Windows the start of the next one."
  #-win32 (word-end string index)
  #+win32 (let ((i index) (end (length string)))
            (loop :while (and (< i end) (word-character-p (char string i))) :do (incf i))
            (loop :while (and (< i end) (not (word-character-p (char string i)))) :do (incf i))
            i))

(defun paragraph-start (string index)
  "Where the paragraph that INDEX is in (the text between line feeds) starts."
  (let ((before (position #\Linefeed string :end index :from-end t)))
    (if before (1+ before) 0)))

(defun paragraph-end (string index)
  "Where the paragraph that INDEX is in ends, before its line feed."
  (or (position #\Linefeed string :start index) (length string)))

(defun text-place-caret (state index &key extend upstream)
  "STATE with the caret at INDEX, and with the anchor moved there too unless EXTEND,
which makes a selection from the old anchor. With UPSTREAM, a caret where a long line goes on is at
the end of the line before."
  (let* ((index (max 0 (min index (length (text-state-string state)))))
         (anchor (if extend (text-state-anchor state) index)))
    (if (and (= index (text-state-caret state)) (= anchor (text-state-anchor state))
             (eq (and upstream t) (text-state-upstream state)))
        state
        (%make-text-state (text-state-string state) index anchor (and upstream t)))))

(defun text-move (state direction &key extend word)
  "STATE with the caret moved: DIRECTION is :left, :right, :start or :end. With EXTEND
the selection grows or shrinks; without, a selection is dropped, and :left or :right
put the caret at its edge. WORD moves by a word."
  (let* ((string (text-state-string state))
         (caret (text-state-caret state)))
    (if (and (not extend) (text-state-selection-p state) (member direction '(:left :right)))
        (let ((edge (if (eq direction :left)
                        (text-state-selection-start state)
                        (text-state-selection-end state))))
          (text-place-caret state edge))
        (text-place-caret
         state
         (ecase direction
           (:left (if word (word-start string caret) (max 0 (1- caret))))
           (:right (if word (word-right string caret) (min (length string) (1+ caret))))
           (:start 0)
           (:end (length string)))
         :extend extend))))

(defun text-select-all (state)
  "STATE with all of its text selected."
  (let ((end (length (text-state-string state))))
    (if (and (zerop (text-state-anchor state)) (= (text-state-caret state) end))
        state
        (%make-text-state (text-state-string state) end 0))))

(defun word-range (string index)
  "The start and end of the word that the character at INDEX is in. A character that is in no word is
a range of its own, and so is a run of spaces."
  (let ((length (length string)))
    (if (zerop length)
        (values 0 0)
        (let* ((index (max 0 (min index (1- length))))
               (character (char string index)))
          (flet ((same-kind-p (other)
                   (cond ((word-character-p character) (word-character-p other))
                         ((member character '(#\Space #\Tab)) (member other '(#\Space #\Tab)))
                         (t nil))))
            (let ((start index) (end (1+ index)))
              (loop :while (and (plusp start) (same-kind-p (char string (1- start))))
                    :do (decf start))
              (loop :while (and (< end length) (same-kind-p (char string end)))
                    :do (incf end))
              (values start end)))))))

(defun line-range (string index)
  "The start and end of the paragraph that the character at INDEX is in (the text between line feeds),
with the line feed that ends it."
  (let* ((length (length string))
         (index (max 0 (min index length)))
         (before (position #\Linefeed string :end index :from-end t))
         (after (position #\Linefeed string :start index)))
    (values (if before (1+ before) 0)
            (if after (1+ after) length))))

(defun unit-range (string index unit)
  "The start and end of the UNIT (:word or :line) that the character at INDEX is in."
  (ecase unit
    (:word (word-range string index))
    (:line (line-range string index))))

(defun text-select-units (state index unit from to)
  "STATE with the text from FROM to TO (the UNIT, :word or :line, that a double or triple press chose)
selected, and as many more whole units as reach the character at INDEX, which a drag after the press
is over. The anchor is at the end of FROM to TO that is away from INDEX."
  (let ((string (text-state-string state)))
    (multiple-value-bind (start end) (unit-range string index unit)
      (multiple-value-bind (caret anchor)
          (if (< start from) (values start to) (values (max end to) from))
        (if (and (= caret (text-state-caret state)) (= anchor (text-state-anchor state)))
            state
            (%make-text-state string caret anchor))))))

(defun move-by-paragraph (state down extend)
  "STATE with the caret at the end (DOWN) or the start of its paragraph, or if it is there already, of
the next or the one before. On Windows, down goes to the start of the next."
  (let* ((string (text-state-string state))
         (caret (text-state-caret state))
         (length (length string)))
    (text-place-caret
     state
     (cond ((not down)
            (paragraph-start string (if (and (plusp caret) (= caret (paragraph-start string caret)))
                                        (1- caret)
                                        caret)))
           (t
            #+win32 (min length (1+ (paragraph-end string caret)))
            #-win32 (paragraph-end string (if (and (< caret length)
                                                   (= caret (paragraph-end string caret)))
                                              (1+ caret)
                                              caret))))
     :extend extend)))

;;; Cocoa's text keys that are Control chords (StandardKeyBinding.dict), as its own text fields have
;;; them. What Control-K deletes is kept apart from the clipboard, for Control-Y to put back.

#+darwin (defvar *killed* "" "What Control-K last deleted.")
#+darwin (defvar *killed-from* nil
           "The state the last Control-K left: one straight after it adds to what it deleted.")

#+darwin
(defun text-kill (state)
  "STATE without the selection, or without the rest of the paragraph (at its end, the line feed)."
  (let* ((string (text-state-string state))
         (start (text-state-selection-start state))
         (end (cond ((text-state-selection-p state) (text-state-selection-end state))
                    ((= start (paragraph-end string start)) (min (length string) (1+ start)))
                    (t (paragraph-end string start)))))
    (if (= start end)
        state
        (let ((new (text-replace state start end "")))
          (setf *killed* (concatenate 'string
                                      (if (eq state *killed-from*) *killed* "")
                                      (subseq string start end))
                *killed-from* new)
          new))))

#+darwin
(defun text-transpose (state)
  "STATE with the characters on the two sides of the caret changed round (at the end of a paragraph,
the two before it), and the caret after them."
  (let* ((string (text-state-string state))
         (caret (text-state-caret state))
         (second (if (= caret (paragraph-end string caret)) (1- caret) caret)))
    (if (or (text-state-selection-p state) (< second 1) (>= second (length string)))
        state
        (text-replace state (1- second) (1+ second)
                      (coerce (list (char string second) (char string (1- second))) 'string)))))

#+darwin
(defun control-key (state key shift option)
  "What KEY does to the text STATE with Control held on a Mac (and SHIFT, or OPTION): the new state,
or NIL if it is not one of the text's."
  (let ((string (text-state-string state))
        (caret (text-state-caret state))
        (key (char-downcase key)))
    (cond (option
           (case key
             (#\b (text-move state :left :extend shift :word t))
             (#\f (text-move state :right :extend shift :word t))
             (#\Backspace (text-delete-backward state :word t))))
          ((or (eql key #\a) (eql key event:+key-left+))
           (text-place-caret state (paragraph-start string caret) :extend shift))
          ((or (eql key #\e) (eql key event:+key-right+))
           (text-place-caret state (paragraph-end string caret) :extend shift))
          (t
           (case key
             (#\b (text-move state :left :extend shift))
             (#\f (text-move state :right :extend shift))
             (#\p (text-move state :start :extend shift))
             (#\n (text-move state :end :extend shift))
             (#\d (text-delete-forward state))
             ((#\h #\Backspace) (text-delete-backward state))
             (#\k (text-kill state))
             (#\y (text-insert state *killed*))
             (#\t (text-transpose state)))))))

(defun printable-p (character)
  "True for a character that a key puts into text: not a control character, and not one
of the private use characters that name keys with no character."
  (and (graphic-char-p character)
       (not (<= #xE000 (char-code character) #xF8FF))))

(defun edit-text (state event)
  "What the key event EVENT does to the text STATE, as two values: the new state, and
true if the key was one that edits (so that nothing else should act on it). The keys are those the
platform's own text fields have: typing a character; Backspace and forward delete; the arrows (with
Shift to select; with the platform's +MODIFIER-WORD+, Option on macOS and Control elsewhere, these
move and delete by a word); Home and End; and the shortcut that selects everything (Command-A, or
Control-A). On macOS: Command with an arrow goes to the start or end, Command-Backspace deletes back to
the start of the paragraph, Up and Down go to the start and end (with Option, by a paragraph), and the
Control keys of Cocoa's text (A, E, B, F, N, P, D, H, K, Y, T) do what they do there. Elsewhere
Control with Up or Down moves by a paragraph. A key is taken with just the modifiers named here, and
Shift: with others held it is the app's. Tab, Return and Escape are not, since what they mean is up to
the field. Only keys going down count."
  (check-type event event:key-event)
  (if (not (eq (event:key-event-kind event) :down))
      (values state nil)
      (let* ((key (event:key-event-logical-key event))
             (modifiers (event:key-event-modifiers event))
             (shift (event:modifier-down-p modifiers event:+modifier-shift+))
             ;; What is held besides Shift.
             (held (logandc2 modifiers event:+modifier-shift+))
             (word (eql held event:+modifier-word+))
             (to-end (and (eql event:+modifier-shortcut+ event:+modifier-super+)
                          (eql held event:+modifier-super+)))
             (moves (or (zerop held) word to-end))
             ;; Home and End: with Control elsewhere than on a Mac too, the ends of the whole text.
             (ends (or (zerop held)
                       #-darwin (eql held event:+modifier-control+)))
             (vertical (and (member key (list event:+key-up+ event:+key-down+)) t))
             (down (eql key event:+key-down+)))
        (flet ((changed (new)
                 ;; A key that has nowhere to take the caret is left for the app.
                 (values new (not (eq new state)))))
          (cond
            ((null key) (values state nil))
            #+darwin
            ((and (event:modifier-down-p modifiers event:+modifier-control+)
                  (zerop (logandc2 held (logior event:+modifier-control+ event:+modifier-alt+))))
             (let ((new (control-key state key shift
                                     (event:modifier-down-p modifiers event:+modifier-alt+))))
               (if new (values new t) (values state nil))))
            #+darwin
            ((and to-end (eql key #\Backspace))
             (let ((start (paragraph-start (text-state-string state) (text-state-caret state))))
               (values (if (or (text-state-selection-p state) (= start (text-state-caret state)))
                           (text-delete-backward state)
                           (text-replace state start (text-state-caret state) ""))
                       t)))
            #+darwin
            ((and to-end (eql key event:+key-delete-forward+)) (values state t))
            #+darwin
            ((and vertical word) (changed (move-by-paragraph state down shift)))
            #+darwin
            ((and vertical moves)
             (changed (text-move state (if down :end :start) :extend shift)))
            #-darwin
            ((and vertical (eql held event:+modifier-control+))
             (changed (move-by-paragraph state down shift)))
            ((and moves (eql key #\Backspace))
             (values (text-delete-backward state :word word) t))
            ((and moves (eql key event:+key-delete-forward+))
             (values (text-delete-forward state :word word) t))
            ((and moves (eql key event:+key-left+))
             (values (text-move state (if to-end :start :left) :extend shift :word word) t))
            ((and moves (eql key event:+key-right+))
             (values (text-move state (if to-end :end :right) :extend shift :word word) t))
            ((and ends (eql key event:+key-home+))
             (values (text-move state :start :extend shift) t))
            ((and ends (eql key event:+key-end+))
             (values (text-move state :end :extend shift) t))
            ((and (eql modifiers event:+modifier-shortcut+) (char-equal key #\a))
             (values (text-select-all state) t))
            ((event:command-modifiers-p modifiers) (values state nil))
            ((printable-p key) (values (text-insert state (string key)) t))
            (t (values state nil)))))))
