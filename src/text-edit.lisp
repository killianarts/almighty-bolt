(defpackage #:almighty-bolt/text-edit
  (:use #:cl)
  (:local-nicknames (#:event #:almighty-bolt/event))
  (:export #:text-state
           #:make-text-state
           #:text-state-string
           #:text-state-caret
           #:text-state-anchor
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

(defstruct (text-state (:constructor %make-text-state (string caret anchor))
                       (:copier nil))
  (string "" :type simple-string :read-only t)
  (caret 0 :type fixnum :read-only t)
  (anchor 0 :type fixnum :read-only t))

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
          (t (text-replace state caret (if word (word-end string caret) (1+ caret)) "")))))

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

(defun text-place-caret (state index &key extend)
  "STATE with the caret at INDEX, and with the anchor moved there too unless EXTEND,
which makes a selection from the old anchor."
  (let* ((index (max 0 (min index (length (text-state-string state)))))
         (anchor (if extend (text-state-anchor state) index)))
    (if (and (= index (text-state-caret state)) (= anchor (text-state-anchor state)))
        state
        (%make-text-state (text-state-string state) index anchor))))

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
           (:right (if word (word-end string caret) (min (length string) (1+ caret))))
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

(defun printable-p (character)
  "True for a character that a key puts into text: not a control character, and not one
of the private use characters that name keys with no character."
  (and (graphic-char-p character)
       (not (<= #xE000 (char-code character) #xF8FF))))

(defun edit-text (state event)
  "What the key event EVENT does to the text STATE, as two values: the new state, and
true if the key was one that edits (so that nothing else should act on it). Typing a
character, Backspace and forward delete, the arrows (with Shift to select; with the platform's
+MODIFIER-WORD+, Option on macOS and Control elsewhere, these move and delete by a word), Home, End,
and the
shortcut that selects everything (Command-A, or Control-A) are handled; on macOS Command with an
arrow goes to the start or end. A key is taken with just the modifiers named here, and Shift: with
others held it is the app's. Tab, Return and Escape are not, since what they mean is up to the
field. Only keys going down count."
  (check-type event event:key-event)
  (if (not (eq (event:key-event-kind event) :down))
      (values state nil)
      (let* ((key (event:key-event-logical-key event))
             (modifiers (event:key-event-modifiers event))
             (shift (event:modifier-down-p modifiers event:+modifier-shift+))
             ;; What is held besides Shift: a key that moves or deletes does so with nothing, with
             ;; the word's modifier, or with Command on a Mac, and with anything else is the app's.
             (held (logandc2 modifiers event:+modifier-shift+))
             (word (eql held event:+modifier-word+))
             (to-end (and (eql event:+modifier-shortcut+ event:+modifier-super+)
                          (eql held event:+modifier-super+)))
             (moves (or (zerop held) word to-end))
             ;; Home and End: with Control elsewhere than on a Mac too, the ends of the whole text.
             (ends (or (zerop held)
                       #-darwin (eql held event:+modifier-control+))))
        (cond
          ((null key) (values state nil))
          ((and moves (eql key #\Backspace)) (values (text-delete-backward state :word word) t))
          ((and moves (eql key event:+key-delete-forward+))
           (values (text-delete-forward state :word word) t))
          ((and moves (eql key event:+key-left+))
           (values (text-move state (if to-end :start :left) :extend shift :word word) t))
          ((and moves (eql key event:+key-right+))
           (values (text-move state (if to-end :end :right) :extend shift :word word) t))
          ((and ends (eql key event:+key-home+)) (values (text-move state :start :extend shift) t))
          ((and ends (eql key event:+key-end+)) (values (text-move state :end :extend shift) t))
          ((and (eql modifiers event:+modifier-shortcut+) (char-equal key #\a))
           (values (text-select-all state) t))
          ((event:command-modifiers-p modifiers) (values state nil))
          ((printable-p key) (values (text-insert state (string key)) t))
          (t (values state nil))))))
