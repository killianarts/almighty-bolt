(defpackage #:almighty-bolt/ui/text-widgets
  (:use #:cl)
  (:local-nicknames (#:box #:almighty-bolt/ui/box)
                    (#:ui #:almighty-bolt/ui/ui)
                    (#:core #:almighty-bolt/internals)
                    (#:theme #:almighty-bolt/ui/theme)
                    (#:widgets #:almighty-bolt/ui/widgets)
                    (#:edit-bar #:almighty-bolt/ui/edit-bar)
                    (#:utf16 #:almighty-bolt/text/utf16))
  (:export #:text-field
           #:*leaves-up-and-down*
           #:text-area
           #:code-view
           #:field-state
           #:field-state-state
           #:field-state-view-start
           #:field-state-placeholder
           #:field-state-align
           #:field-text-offset
           #:editable-secure
           #:mask
           #:area-state
           #:area-state-state
           #:area-state-offset
           #:area-state-lines
           #:area-lines
           #:area-line-of
           #:area-line-height
           #:area-state-generation
           #:area-state-inner-width
           #:area-state-inner-height
           #:area-state-numbered
           #:area-state-gutter
           #:area-state-marks
           #:area-state-placeholder
           #:area-state-read-only
           #:area-left
           #:area-gutter
           #:editable-marked-selection
           #:editable-marked-selection-length
           #:editable-caret-shown
           #:shown-text-state
           #:marked-range))

(in-package #:almighty-bolt/ui/text-widgets)

;;; --- copy, cut and paste ---

(defun one-line (text)
  "TEXT with each line break in it (a return, a line feed, or the two together) made a space."
  (with-output-to-string (out)
    (let ((after-return nil))
      (loop :for character :across text
            :do (cond ((char= character #\Return) (write-char #\Space out) (setf after-return t))
                      ((char= character #\Linefeed)
                       (unless after-return (write-char #\Space out))
                       (setf after-return nil))
                      (t (write-char character out) (setf after-return nil)))))))

(defun newlines (text)
  "TEXT with each line break in it (a return, a line feed, or the two together) made a line feed."
  (if (not (find #\Return text))
      text
      (with-output-to-string (out)
        (loop :for i :from 0 :below (length text)
              :for character = (char text i)
              :do (cond ((char/= character #\Return) (write-char character out))
                        ((and (< (1+ i) (length text)) (char= (char text (1+ i)) #\Linefeed)))
                        (t (write-char #\Linefeed out)))))))

(defun clipboard-edit (state event context &key single-line secure)
  "What the key EVENT does to the text STATE if it asks for the clipboard (see CORE:CLIPBOARD-KEY), as
two values: the new state, and true if it did. Copy and cut take the selection, and do nothing without
one; paste puts the clipboard's text in place of the selection, with its line breaks made spaces if
SINGLE-LINE and line feeds if not. Nothing is copied or cut from a SECURE one."
  (let ((command (core:clipboard-key event)))
    (if (null command)
        (values state nil)
        (values (cond ((eq command :paste)
                       (let ((text (core:context-clipboard-text context)))
                         (if text
                             (core:text-insert state (if single-line (one-line text) (newlines text)))
                             state)))
                      ;; A password is not copied, or cut.
                      ((or secure (not (core:text-state-selection-p state))) state)
                      (t (core:context-set-clipboard-text context (core:text-state-selected-string state))
                         (if (eq command :cut) (core:text-insert state "") state)))
                t))))

;;; --- a line of editable text ---

(defvar *leaves-up-and-down* nil
  "Bound true by a widget that is a field and more, such as a combo box: Up and Down are not the
field's to move the caret with.")

;;; --- undo ---
;;;
;;; Text that is edited keeps what it was before each edit, to be put back by Command-Z (and taken
;;; again by Command-Shift-Z). A run of typing is one edit, and so is a run of deleting, as in a Mac
;;; app; any other edit (a paste, a cut, a Return) is one of its own, and a press of the pointer or a
;;; key that only moves the caret ends a run. Text the app gives instead of what was edited starts
;;; the history again.

(defconstant +undo-limit+ 100 "The most edits that can be undone.")

(defstruct (editable (:include widgets:text-press) (:constructor nil))
  ;; The states before each edit, the latest first, and the states undone, the latest first.
  (undo '() :type list)
  (redo '() :type list)
  ;; :typing or :deleting while a run of them goes on, which the next of the same kind joins.
  (run nil)
  ;; True of a field for a password: it is shown, and read out, as a dot for each character. What
  ;; was last shown so, and what it was made from, are kept.
  (secure nil)
  (mask-of nil)
  (mask nil)
  ;; What the input method is composing (MARKED), or NIL: shown at the caret, underlined, but not
  ;; in the text until it is committed. The part of it that the input method has selected (the
  ;; clause it is converting) starts at MARKED-SELECTION and is MARKED-SELECTION-LENGTH long.
  (marked nil :type (or null string))
  (marked-selection 0 :type fixnum)
  (marked-selection-length 0 :type fixnum)
  ;; Whether the caret is in the half of its blink that shows it, the time the blink started, and the
  ;; text and the caret it started with (see BLINK-CARET); NIL while it has no caret to show.
  (caret-shown t :type boolean)
  (blink-start 0 :type (unsigned-byte 62))
  (blink-text nil)
  (blink-caret 0 :type fixnum))

(defun forget-edits (editable)
  (setf (editable-undo editable) '()
        (editable-redo editable) '()
        (editable-run editable) nil
        (editable-marked editable) nil))

;;; --- the caret's blink ---

(defconstant +blink-ns+ 530000000 "How long a caret shows, and then does not, as it blinks.")

(defun blink-caret (ui editable state)
  "Say whether the caret of EDITABLE, which has the keyboard and is shown as STATE, shows in this frame,
and ask for a frame when that changes. It shows from when it comes and from each time it moves or the
text changes, so that it is not out of sight while someone types; and then goes and comes back. STATE is
NIL for an editable that has no caret to show."
  (let ((text (and state (not (core:text-state-selection-p state)) (core:text-state-string state)))
        (caret (if state (core:text-state-caret state) 0))
        (now (core:now-ns)))
    (unless (and text (eq text (editable-blink-text editable)) (= caret (editable-blink-caret editable)))
      (setf (editable-blink-text editable) text
            (editable-blink-caret editable) caret
            (editable-blink-start editable) now))
    (let ((halves (floor (max 0 (- now (editable-blink-start editable))) +blink-ns+)))
      (setf (editable-caret-shown editable) (or (null text) (evenp halves)))
      (when text
        (core:request-frame-at (ui:ui-context ui)
                               (+ (editable-blink-start editable) (* (1+ halves) +blink-ns+)))))))

;;; --- text from the input method ---
;;;
;;; While an editable text has the keyboard it says so to the context, with where its caret is in
;;; the window (SAY-TEXT-INPUT-CARET), and a window then sends what is typed through the system's
;;; input method: text comes as text events (a letter, an accent made with a dead key, a character
;;; chosen from a palette), and keys that are commands (an arrow, Return, Delete) as keys. What the
;;; input method composes (the reading of Japanese or Chinese before it is converted) comes as
;;; composition events: it is shown at the caret, underlined, and goes into the text only when it is
;;; committed, which is one edit to undo. The app is given only text that is committed.

(defun shown-text-state (editable state)
  "The text STATE of EDITABLE as it is shown: with what the input method is composing at the caret,
and the caret where the input method has it in that."
  (let ((shown (let ((marked (editable-marked editable)))
                 (if (null marked)
                     state
                     (let ((at (core:text-state-caret state))
                           (string (core:text-state-string state)))
                       (core:make-text-state
                        (concatenate 'string (subseq string 0 at) marked (subseq string at))
                        :caret (+ at (editable-marked-selection editable))))))))
    (cond ((not (editable-secure editable)) shown)
          ((and (editable-mask-of editable)
                (core:text-state= shown (editable-mask-of editable)))
           (editable-mask editable))
          (t (setf (editable-mask-of editable) shown
                   (editable-mask editable)
                   (core:make-text-state (mask (core:text-state-string shown))
                                         :caret (core:text-state-caret shown)
                                         :anchor (core:text-state-anchor shown)))))))

(defun mask (string)
  "STRING as a password field shows it: a dot for each character."
  (make-string (length string) :initial-element (code-char #x2022)))

(defun marked-range (editable state)
  "Where what the input method composes is in the text of EDITABLE as it is shown (SHOWN-TEXT-STATE
of STATE): its start and end, and the start and end of the part the input method has selected; NIL
if nothing is being composed."
  (let ((marked (editable-marked editable)))
    (when marked
      (let* ((at (core:text-state-caret state))
             (from (+ at (editable-marked-selection editable))))
        (values at (+ at (length marked))
                from (+ from (editable-marked-selection-length editable)))))))

(defun replace-range (state event text)
  "STATE with TEXT in place of the range that EVENT, an EDIT-EVENT, names, and the selection where it
says. Its offsets count UTF-16 units, as the systems' keyboards do, and are kept inside the text."
  (let* ((string (core:text-state-string state))
         (from (utf16:lisp-index string (core:edit-event-start event)))
         (to (utf16:lisp-index string (max (core:edit-event-start event) (core:edit-event-end event))))
         (new (concatenate 'string (subseq string 0 from) text (subseq string to))))
    (core:make-text-state new
                          :caret (utf16:lisp-index new (core:edit-event-selection-end event))
                          :anchor (utf16:lisp-index new (core:edit-event-selection-start event)))))

(defun current-edit-p (ui event)
  "False for an EDIT-EVENT made against text that has changed since."
  (let ((traits (ui:ui-input-traits ui)))
    (or (not (typep event 'core:edit-event))
        (and traits
             (= (core:edit-event-revision event) (core:input-traits-revision traits))))))

(defun type-input (editable state event single-line)
  "What EVENT, text that the input method gives or a step of what it composes, does to the text
STATE of EDITABLE, as two values: the new state and T. Only text that is committed goes into the
state; what is composed is kept in EDITABLE until then. Line breaks are made spaces if SINGLE-LINE."
  (flet ((clean (text) (if single-line (one-line text) (newlines text))))
    (etypecase event
      (core:text-input-event
       (setf (editable-marked editable) nil)
       (values (core:text-insert state (clean (core:text-input-event-text event))) t))
      (core:edit-event
       (setf (editable-marked editable) nil)
       (values (replace-range state event (clean (core:edit-event-text event))) t))
      (core:composition-event
       (let ((text (core:composition-event-text event)))
         (cond ((or (eq (core:composition-event-kind event) :committed) (zerop (length text)))
                (setf (editable-marked editable) nil)
                (values (if (zerop (length text)) state (core:text-insert state (clean text))) t))
               (t
                ;; What is composed takes the place of the selection, as what is typed does.
                (let* ((state (if (core:text-state-selection-p state) (core:text-insert state "") state))
                       (start (min (length text) (core:composition-event-selection-start event)))
                       (length (min (- (length text) start)
                                    (core:composition-event-selection-length event))))
                  (setf (editable-marked editable) text
                        (editable-marked-selection editable) start
                        (editable-marked-selection-length editable) length)
                  (values state t)))))))))

(defun take-text-input (ui editable state event single-line)
  "Take EVENT, a text or composition event, for EDITABLE, whose text is STATE: the new state, as
TYPE-INPUT gives it, with the edit noted to be undone."
  (ui:consume-input ui event)
  (if (current-edit-p ui event)
      (values (edit-with-history editable state event
                                 (lambda (state event)
                                   (type-input editable state event single-line))))
      state))

;;; A composition ends as it does in the system's own text fields: what was being composed stays in
;;; the field, where it was, when the keyboard goes elsewhere or a press moves the caret. The field
;;; commits it, and the input method, which would otherwise go on with it, is told to drop it.

(defun commit-composition (editable state single-line)
  "Put what the input method is composing in EDITABLE, whose text is STATE, into the text: the new
state, with the edit noted to be undone; STATE if nothing is being composed."
  (let ((marked (editable-marked editable)))
    (if marked
        (values (edit-with-history editable state
                                   (core:make-composition-event :timestamp 0 :kind :committed
                                                                :text marked)
                                   (lambda (state event)
                                     (type-input editable state event single-line))))
        state)))

(defun end-input-method-composition (ui)
  "Have the window tell the input method that what it was composing is over."
  (let ((context (ui:ui-context ui)))
    (when context
      (setf (core:context-text-input-moved context) t))))

(defun say-text-input-caret (ui x y height)
  "Say that what is being described takes text, with its caret at X, Y in the window and HEIGHT
tall: the window sends what is typed through the input method, and puts its candidates there. While
something is composed, X, Y is at INPUT-METHOD-POSITION, not always where the caret is drawn."
  (let ((context (ui:ui-context ui)))
    (when context
      (core:set-text-input-caret context (float x 1f0) (float y 1f0) 1.5f0 (float height 1f0)))))

;;; An input method puts its candidates where it is told the caret is. A Mac's and Windows's own
;;; fields tell it the start of what is composed, or of the clause being converted, so the candidates
;;; stay where they are as more is typed; GTK's tell it the caret inside the composition
;;; (gtk_text_get_cursor_locations), so on Linux they follow it.
(defun input-method-position (editable state)
  "Where in the text of EDITABLE, as SHOWN-TEXT-STATE shows STATE, the input method is told the
caret is."
  (let ((at (core:text-state-caret state)))
    (if (editable-marked editable)
        (+ at
           #+linux (editable-marked-selection editable)
           #-linux (if (plusp (editable-marked-selection-length editable))
                       (editable-marked-selection editable)
                       0))
        at)))

(defun edit-kind (event)
  "What the key EVENT does to text, if it edits it: :typing, :deleting or :other. Text from the input
method is typing, and what it composes, once committed, an edit of its own."
  (typecase event
    (core:text-input-event :typing)
    (core:composition-event :other)
    ;; A letter put in where the caret is, as a software keyboard types it.
    (core:edit-event (if (and (= (core:edit-event-start event) (core:edit-event-end event))
                              (= (length (core:edit-event-text event)) 1))
                         :typing
                         :other))
    (t (key-edit-kind event))))

(defun key-edit-kind (event)
  (let ((key (core:key-event-logical-key event))
        (modifiers (core:key-event-modifiers event)))
    (cond ((core:command-modifiers-p modifiers) :other)
          ((or (eql key #\Backspace) (eql key core:+key-delete-forward+)) :deleting)
          ((and (characterp key) (graphic-char-p key)) :typing)
          (t :other))))

(defun undo-key (event)
  "The key EVENT as :undo (the shortcut key with Z: Command-Z, or Control-Z) or :redo (with Shift as
well; on Windows and Linux Control-Y too), or NIL (for any other event too)."
  (let ((key (and (typep event 'core:key-event) (core:key-event-logical-key event)))
        (modifiers (if (typep event 'core:key-event) (core:key-event-modifiers event) 0)))
    (and (typep event 'core:key-event)
         (eq (core:key-event-kind event) :down)
         (characterp key)
         (eql (logandc2 modifiers core:+modifier-shift+) core:+modifier-shortcut+)
         (cond ((char-equal key #\z)
                (if (core:modifier-down-p modifiers core:+modifier-shift+) :redo :undo))
               #-darwin
               ((and (char-equal key #\y) (not (core:modifier-down-p modifiers core:+modifier-shift+)))
                :redo)))))

(defun edit-with-history (editable state event edit)
  "What the key EVENT does to the text STATE of EDITABLE, as two values, the new state and true if the
key was taken: Command-Z and Command-Shift-Z undo and redo, and any other key is EDIT's (a function of
the state and the event that gives the same two values). An edit that changes the text is noted so
that it can be undone."
  (let ((undo (undo-key event)))
    (cond
      ((eq undo :undo)
       (setf (editable-run editable) nil
             (editable-marked editable) nil)
       (let ((before (pop (editable-undo editable))))
         (cond (before (push state (editable-redo editable))
                       (values before t))
               (t (values state t)))))
      ((eq undo :redo)
       (setf (editable-run editable) nil
             (editable-marked editable) nil)
       (let ((after (pop (editable-redo editable))))
         (cond (after (push state (editable-undo editable))
                      (values after t))
               (t (values state t)))))
      (t
       (multiple-value-bind (new taken) (funcall edit state event)
         (when taken
           (if (string= (core:text-state-string new) (core:text-state-string state))
               ;; Only the caret or the selection moved: the next edit is one of its own.
               (setf (editable-run editable) nil)
               (let ((kind (edit-kind event)))
                 (unless (and (member kind '(:typing :deleting))
                              (eq kind (editable-run editable)))
                   (push state (editable-undo editable))
                   (when (> (length (editable-undo editable)) +undo-limit+)
                     (setf (editable-undo editable)
                           (subseq (editable-undo editable) 0 +undo-limit+))))
                 (setf (editable-redo editable) '()
                       (editable-run editable) (and (member kind '(:typing :deleting)) kind)))))
         (values new taken))))))

(defstruct (field-state (:include editable) (:constructor make-field-state ()))
  (state (core:make-text-state "") :type core:text-state)
  (view-start 0 :type fixnum)
  ;; Memoized inputs of KEEP-CARET-VISIBLE so unchanged fields skip subseq + CFFI caret lookup.
  (last-shown nil)
  (last-inner -1f0 :type single-float)
  (last-font nil)
  ;; What it shows while it is empty (see TEXT-FIELD), as it was last described.
  (placeholder "" :type string)
  ;; Where its text is when it is shorter than the field: :LEFT or :CENTER (see TEXT-FIELD).
  (align :left :type (member :left :center)))

(defun field-text-offset (context font field inner)
  "How far right of the field's padding its text starts, for a field whose state is FIELD, INNER
points wide inside its padding, in FONT: 0, or, aligned :CENTER, half the room its text leaves while
all of it shows. Drawing, the pointer and the input method's caret all start the text here."
  (if (and (eq (field-state-align field) :center) (zerop (field-state-view-start field)))
      (let* ((string (core:text-state-string (shown-text-state field (field-state-state field))))
             (width (core:context-caret-x context font string (length string))))
        (max 0f0 (/ (- inner width) 2f0)))
      0f0))

(defun field-index-at (ui key state x)
  "Two values: the index in the text of the field KEY that the pointer, at X, is nearest, and the
index of the character it is over."
  (let ((rect (ui:rect-of ui key))
        (context (ui:ui-context ui)))
    (if (and rect context)
        (let* ((string (core:text-state-string
                        (if (editable-secure state)
                            (shown-text-state state (field-state-state state))
                            (field-state-state state))))
               (start (field-state-view-start state))
               (font (widgets:ui-font context))
               (side (theme:theme-field-padding-x theme:*theme*))
               (offset (field-text-offset context font state (- (ui:rect-w rect) (* 2 side)))))
          (multiple-value-bind (index character)
              (widgets:index-at context font (subseq string start)
                                (- x (ui:rect-x rect) side offset))
            (values (+ start index) (+ start character))))
        (let ((caret (core:text-state-caret (field-state-state state))))
          (values caret caret)))))

(defun keep-caret-visible (ui key state width)
  "Show the caret of the field KEY in the width it was laid out at last (WIDTH, the width it asks for,
before it has been), which a field that flexes makes more than it asked for; and its text from as
far back as there is room for the rest of it."
  (let ((context (ui:ui-context ui))
        (rect (ui:rect-of ui key)))
    (when context
      (let* ((font (widgets:ui-font context))
             (shown (shown-text-state state (field-state-state state)))
             (inner (- (if rect (ui:rect-w rect) width)
                       (* 2 (theme:theme-field-padding-x theme:*theme*)))))
        (unless (and (eq shown (field-state-last-shown state))
                     (= inner (field-state-last-inner state))
                     (eq font (field-state-last-font state)))
          (let* ((string (core:text-state-string shown))
                 (caret (core:text-state-caret shown))
                 (start (min (field-state-view-start state) caret)))
            (flet ((fits-p (from)
                     (let ((slice (if (zerop from) string (subseq string from))))
                       (<= (core:context-caret-x context font slice (- caret from)) inner))))
              (loop :while (and (< start caret) (not (fits-p start)))
                    :do (incf start))
              ;; Back as far as there is room for the rest of the text, as when the field has been
              ;; made wider (and not to show more before the caret, which would move the text under
              ;; a press that moved the caret).
              (loop :while (and (plusp start)
                                (let* ((from (1- start))
                                       (slice (if (zerop from) string (subseq string from))))
                                  (<= (core:context-caret-x context font slice (- (length string) from))
                                      inner)))
                    :do (decf start)))
            (setf (field-state-view-start state) start
                  (field-state-last-shown state) shown
                  (field-state-last-inner state) inner
                  (field-state-last-font state) font)))))))

(defun field-position (ui key field index)
  "Where the place INDEX in the text of the field KEY, whose state is FIELD, is in the window: its x
and the top and bottom of the line; NIL where it is not in sight."
  (let ((rect (ui:rect-of ui key))
        (context (ui:ui-context ui)))
    (when (and rect context)
      (let* ((string (core:text-state-string (shown-text-state field (field-state-state field))))
             (start (field-state-view-start field))
             (pad (theme:theme-field-padding-y theme:*theme*))
             (side (theme:theme-field-padding-x theme:*theme*))
             (font (widgets:ui-font context))
             (inner (- (ui:rect-w rect) (* 2 side))))
        (when (<= start index (length string))
          (let ((x (core:context-caret-x context font (subseq string start) (- index start))))
            (when (<= x (+ inner 1f0))
              (values (+ (ui:rect-x rect) side (field-text-offset context font field inner) x)
                      (+ (ui:rect-y rect) pad)
                      (- (+ (ui:rect-y rect) (ui:rect-h rect)) pad)))))))))

(defun noted-edit (editable before after)
  "Note that the text of EDITABLE was changed from BEFORE to AFTER by something other than a key, so
that it can be undone."
  (unless (string= (core:text-state-string before) (core:text-state-string after))
    (push before (editable-undo editable))
    (when (> (length (editable-undo editable)) +undo-limit+)
      (setf (editable-undo editable) (subseq (editable-undo editable) 0 +undo-limit+)))
    (setf (editable-redo editable) '()
          (editable-run editable) nil)
    t))

(defun say-field-caret (ui key field)
  "Say where in the window the input method is to take the caret of the text field KEY, whose state
is FIELD, to be (see INPUT-METHOD-POSITION), from where the field was laid out last."
  (let ((rect (ui:rect-of ui key))
        (context (ui:ui-context ui)))
    (if (not (and rect context))
        (say-text-input-caret ui 0f0 0f0 0f0)
        (let* ((shown (shown-text-state field (field-state-state field)))
               (start (field-state-view-start field))
               (pad (theme:theme-field-padding-y theme:*theme*))
               (side (theme:theme-field-padding-x theme:*theme*))
               (font (widgets:ui-font context))
               (x (core:context-caret-x context font
                                        (subseq (core:text-state-string shown) start)
                                        (max 0 (- (input-method-position field (field-state-state field))
                                                  start))))
               (offset (field-text-offset context font field (- (ui:rect-w rect) (* 2 side)))))
          (say-text-input-caret ui (+ (ui:rect-x rect) side offset x)
                                (+ (ui:rect-y rect) pad -1)
                                (max 0f0 (- (ui:rect-h rect) (* 2 (- pad 1)))))))))

(defun say-input-traits (ui state keyboard return-key secure autocorrect)
  "Tell the context what a software keyboard is to be for the field that takes text, whose text is
STATE. The same traits are told again while nothing of them changes."
  (let ((context (ui:ui-context ui)))
    (when context
      (let ((traits (ui:ui-input-traits ui))
            (text (core:text-state-string state))
            (from (core:text-state-selection-start state))
            (to (core:text-state-selection-end state)))
        (unless (and traits
                     (eq keyboard (core:input-traits-keyboard-type traits))
                     (eq return-key (core:input-traits-return-key traits))
                     (eq secure (core:input-traits-secure-p traits))
                     (eq autocorrect (core:input-traits-autocorrect-p traits))
                     (eq text (core:input-traits-text traits))
                     (= from (core:input-traits-selection-start traits))
                     (= to (core:input-traits-selection-end traits)))
          (setf traits (core:make-input-traits :keyboard-type keyboard :return-key return-key
                                               :secure-p secure :autocorrect-p autocorrect :text text
                                               :selection-start from :selection-end to
                                               :revision (if traits
                                                             (1+ (core:input-traits-revision traits))
                                                             1))
                (ui:ui-input-traits ui) traits))
        (setf (core:context-input-traits context) traits)))))

#+darwin
(defun field-scroll-key (ui state event width)
  "A Mac's Home and End show the start and the end of the text and leave the caret where it is. True
if EVENT was one of them."
  (let ((key (core:key-event-logical-key event))
        (context (ui:ui-context ui)))
    (when (and context
               (eql (core:key-event-modifiers event) 0)
               (member key (list core:+key-home+ core:+key-end+)))
      (let ((from 0))
        (when (eql key core:+key-end+)
          (let ((font (widgets:ui-font context))
                (string (core:text-state-string (field-state-state state))))
            (loop :while (and (< from (length string))
                              (> (core:context-caret-x context font (subseq string from)
                                                       (- (length string) from))
                                 (- width (* 2 (theme:theme-field-padding-x theme:*theme*)))))
                  :do (incf from))))
        (setf (field-state-view-start state) from))
      t)))

(defun text-field (string
                   &key (id (widgets:required-id 'text-field)) tooltip labelled-by
                     (width 180) invalid (enabled t) (flex 0) font plain placeholder focus (align :left)
                     secure (keyboard :default) (return-key :default) (autocorrect (not secure)))
  "An editable line showing STRING, in FONT (see LABEL; the theme's body font if not given). Returns the text now, whether the person changed it this
frame, and whether Return was pressed. ALIGN :CENTER puts text shorter than the field in its middle (a
number in a stepper); :LEFT, the default, at its start. A PLAIN field is drawn as its text alone, with no box, until it
has the keyboard (or is INVALID): a value in a table that is edited where it is shown. PLACEHOLDER
is what an empty field shows, dimmed, until something is typed: what to type there. On a frame FOCUS
is true the field takes the keyboard, as a press on it would: a field that has just appeared for
typing (a word pressed to edit it). The shortcut key (Command on a Mac, Control elsewhere) with C,
X and V copies, cuts and pastes (a line break that is pasted becomes a space). Pass what it returned back in the next frame; if the
application passes something else, that is what is shown. A SECURE field is for a password: it shows
a dot for each character, and nothing is copied from it. KEYBOARD (:default, :email, :number,
:phone, :url or :decimal), RETURN-KEY (:default, :done, :go, :next, :search or :send) and
AUTOCORRECT are what a phone's software keyboard is while the field is typed into."
  ;; Checked before the box is opened, so that a wrong one leaves no box open.
  (check-type align (member :left :center))
  (check-type keyboard (member :default :email :number :phone :url :decimal))
  (check-type return-key (member :default :done :go :next :search :send))
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :text-field :id id :tooltip tooltip :labelled-by labelled-by))
         (key (box:box-key box))
         (widgets:*face* (setf (box:box-font box) (widgets:widget-face font :body)))
         (state (ui:state-of ui key #'make-field-state))
         (changed nil)
         (submitted nil))
    (unless (string= (core:text-state-string (field-state-state state)) string)
      (setf (field-state-state state) (core:make-text-state string)
            (field-state-view-start state) 0)
      (forget-edits state))
    (setf (box:box-enabled box) enabled
          (box:box-interactive box) enabled
          (box:box-focusable box) enabled
          (box:box-pref-w box) (float width 1f0)
          (box:box-n3 box) (if invalid 1 0)
          (box:box-n2 box) (if plain 1f0 0f0)
          (field-state-placeholder state) (or placeholder "")
          (field-state-align state) align
          (editable-secure state) secure
          (widgets:text-press-selects state) enabled
          (box:box-data box) state
          (box:box-flex box) (float flex 1f0))
    (when (and enabled focus (/= (ui:ui-focus ui) key))
      (setf (ui:ui-focus ui) key))
    ;; Tab to a field selects what is in it, as in the platforms' own.
    (when (= (ui:ui-tabbed-to ui) key)
      (setf (ui:ui-tabbed-to ui) 0
            (field-state-state state) (core:text-select-all (field-state-state state))))
    (when enabled
      (ui:want-cursor ui key :text)
      (let ((x (ui:ui-pointer-x ui)))
        ;; A press on the field gives it the keyboard and puts the caret there (two select a word,
        ;; three all of it).
        (when (and (= (ui:ui-hot ui) key) (ui:ui-pressed ui))
          (ui:consume-press ui)
          (ui:focus-by-click ui key)
          (setf (ui:ui-active ui) key
                ;; What is typed after a press is an edit of its own.
                (editable-run state) nil)
          (when (editable-marked state)
            (setf (field-state-state state) (commit-composition state (field-state-state state) t)
                  changed t)
            (end-input-method-composition ui))
          (multiple-value-bind (index character) (field-index-at ui key state x)
            (setf (field-state-state state)
                  (widgets:press-text state (field-state-state state) index character
                                      (ui:ui-click-count ui))))
          (widgets:touch-selected ui state (field-state-state state)))
        ;; Dragging with the button down extends the selection.
        (when (and (= (ui:ui-active ui) key) (ui:ui-down ui))
          (multiple-value-bind (index character) (field-index-at ui key state x)
            (setf (field-state-state state)
                  (widgets:drag-text state (field-state-state state) index character))))
        (when (and (= (ui:ui-active ui) key) (ui:ui-released ui))
          (ui:consume-release ui)
          (setf (ui:ui-active ui) 0)))
      ;; What was typed, in the order it came: keys (those another widget did not take) and text
      ;; and compositions from the input method.
      (when (= (ui:ui-focus ui) key)
        (when (ui:ui-inputs ui)
          (setf (widgets:text-press-controls state) nil))
        (dolist (event (copy-list (ui:ui-inputs ui)))
          (cond
            ((not (typep event 'core:key-event))
             (let ((new (take-text-input ui state (field-state-state state) event t)))
               (unless (string= (core:text-state-string new)
                                (core:text-state-string (field-state-state state)))
                 (setf changed t))
               (setf (field-state-state state) new)))
            ((not (member event (ui:ui-keys ui) :test #'eq)))
            ((and *leaves-up-and-down*
                  (member (core:key-event-logical-key event) (list core:+key-up+ core:+key-down+))))
            #+darwin
            ((field-scroll-key ui state event
                               (let ((rect (ui:rect-of ui key)))
                                 (if rect (ui:rect-w rect) (float width 1f0))))
             (ui:consume-key ui event))
            ((and (eql (core:key-event-logical-key event) #\Return)
                  (core:plain-modifiers-p (core:key-event-modifiers event)))
             (ui:consume-key ui event)
             (setf submitted t))
            (t
             (multiple-value-bind (new edited)
                 (edit-with-history
                  state (field-state-state state) event
                  (lambda (text event)
                    (multiple-value-bind (pasted command)
                        (clipboard-edit text event (ui:ui-context ui) :single-line t :secure secure)
                      (if command
                          (values pasted t)
                          (core:edit-text text event)))))
               (when edited
                 (ui:consume-key ui event)
                 (unless (string= (core:text-state-string new)
                                  (core:text-state-string (field-state-state state)))
                   (setf changed t))
                 (setf (field-state-state state) new))))))))
    (when (and enabled (or (ui:ui-touch-p ui) (widgets:text-press-controls state)))
      (edit-bar:edit-controls
       ui key state
       :secure secure
       :text (lambda () (field-state-state state))
       :replace (lambda (new &optional edit)
                  (when (and edit (noted-edit state (field-state-state state) new))
                    (setf changed t))
                  (setf (field-state-state state) new))
       :index-at (lambda (x y)
                   (declare (ignore y))
                   (field-index-at ui key state x))
       :position (lambda (index) (field-position ui key state index))))
    ;; The keyboard has gone elsewhere: what was composed stays here. A field that no longer takes
    ;; text drops it.
    (cond ((not enabled)
           (setf (editable-marked state) nil))
          ((and (editable-marked state) (/= (ui:ui-focus ui) key))
           (setf (field-state-state state) (commit-composition state (field-state-state state) t)
                 changed t)))
    (keep-caret-visible ui key state (float width 1f0))
    (when (and enabled (= (ui:ui-focus ui) key))
      (say-field-caret ui key state)
      (say-input-traits ui (field-state-state state) keyboard return-key secure autocorrect))
    (let ((shown (shown-text-state state (field-state-state state))))
      (blink-caret ui state (and enabled (= (ui:ui-focus ui) key) shown))
      (setf (box:box-look box) (widgets:look-of ui key enabled)
            (box:box-text box) (core:text-state-string shown)))
    (ui:close-box ui)
    (values (core:text-state-string (field-state-state state)) changed submitted)))

;;; --- several lines of editable text ---
;;;
;;; The text is one string with line feeds in it, edited as a text field's is (EDIT-TEXT), and broken
;;; into the lines that are shown at the width of the area: a line that is too long goes on in the next.
;;; Those lines are kept with the text and the width they were made for, and made again when either
;;; changes; the keys that go up and down and the pointer find their place by them. The area shows
;;; ROWS lines and scrolls itself to keep the caret in sight.

(defstruct (area-state (:include editable) (:constructor make-area-state ()))
  (state (core:make-text-state "") :type core:text-state)
  ;; How far down the lines are scrolled, in points, and how far they can be.
  (offset 0f0 :type single-float)
  (most 0f0 :type single-float)
  ;; The lines that are shown, each (START . END), END before the line feed that ends it if one does;
  ;; with the text and the width they were made for. A new generation says they are not the ones
  ;; drawn before.
  (lines #() :type simple-vector)
  (lines-text "" :type string)
  (wrapped-at -1f0 :type single-float)
  ;; The font, which is another when the person sets text larger.
  (font nil)
  (theme-id 0 :type fixnum)
  ;; The face the lines were made in.
  (face nil)
  (generation 0 :type fixnum)
  ;; The room inside the box for lines, from the last layout (0 before there is one).
  (inner-width 0f0 :type single-float)
  (inner-height 0f0 :type single-float)
  ;; The x that Up and Down keep to, from the first of them in a row.
  (goal-x nil)
  ;; A code view's: whether its lines are numbered, how wide the column of numbers is with the
  ;; gap after it (from the last layout; 0 if they are not numbered), and the lines marked, each
  ;; (LINE COLOUR BAND NOTE) with LINE from 1, the mark's colour, the colour of the band behind
  ;; the line, and what the mark says or NIL.
  (numbered nil)
  (gutter 0f0 :type single-float)
  (marks '() :type list)
  (placeholder "" :type string)
  (read-only nil :type boolean))

(defun area-line-height (context &optional (face (widgets:ui-face)))
  "How far apart the lines of a text area in FACE are (see TEXT-METRICS)."
  (values (widgets:text-metrics context face)))

(defun area-lines (context state string width &optional (face (widgets:ui-face)))
  "The lines that STRING is shown in at WIDTH in FACE, as a vector of (START . END), from STATE if they
were made for this string, width and face. There is always one: an empty text, and a text that ends in a line
feed, end in an empty line, where the caret can be."
  (unless (and (= (area-state-wrapped-at state) width)
               (= (area-state-theme-id state) (theme:theme-id theme:*theme*))
               (eq (area-state-face state) face)
               (eq (area-state-font state) (widgets:face-font context face))
               (string= (area-state-lines-text state) string))
    (let* ((length (length string))
           (lines (loop :for (start end) :in (if (zerop length)
                                                  '()
                                                  (core:context-break-lines context
                                                                            (widgets:face-font context face)
                                                                            string width))
                        :collect (cons start (if (and (> end start)
                                                      (char= (char string (1- end)) #\Linefeed))
                                                 (1- end)
                                                 end)))))
      (when (or (zerop length) (char= (char string (1- length)) #\Linefeed))
        (setf lines (append lines (list (cons length length)))))
      (setf (area-state-lines state) (coerce lines 'simple-vector)
            (area-state-lines-text state) (copy-seq string)
            (area-state-wrapped-at state) width
            (area-state-theme-id state) (theme:theme-id theme:*theme*)
            (area-state-face state) face
            (area-state-font state) (widgets:face-font context face))
      (incf (area-state-generation state))))
  (area-state-lines state))

(defun area-line-of (lines index &optional upstream)
  "The number of the line that the caret at INDEX is on: the last that starts at or before it. Where
a long line goes on, that is the next line, unless the caret is UPSTREAM: at the end of the one
before."
  (let ((found 0))
    (loop :for line :across lines
          :for i :from 0
          :while (<= (car line) index)
          :do (setf found i))
    (if (and upstream (plusp found)
             (= (car (svref lines found)) index)
             (= (cdr (svref lines (1- found))) index))
        (1- found)
        found)))

(defun area-inner-width (state width)
  (if (plusp (area-state-inner-width state))
      (area-state-inner-width state)
      (- width (* 2 (theme:theme-field-padding-x theme:*theme*)) (area-state-gutter state))))

(defun area-left (state)
  "How far from the left of a text area its lines start: past its padding and, in a code view,
the numbers of its lines."
  (+ (theme:theme-field-padding-x theme:*theme*) (area-state-gutter state)))

(defun line-count (string)
  "How many lines STRING has: one more than its line feeds."
  (1+ (count #\Linefeed string)))

(defun area-gutter (context state string face)
  "How wide the numbers of the lines of STRING are in FACE, with the gap after them, if STATE's
lines are numbered (as wide as the widest number, and as two digits at the least); 0 if not."
  (if (not (area-state-numbered state))
      0f0
      (let ((digits (max 2 (length (princ-to-string (line-count string))))))
        (float (+ (core:context-caret-x context (widgets:face-font context face)
                                        (make-string digits :initial-element #\0) digits)
                  (theme:theme-field-padding-x theme:*theme*))
               1f0))))

(defun line-of (string index)
  "The number of the line, from 1, that INDEX in STRING is on."
  (1+ (count #\Linefeed string :end index)))

(defun area-index-at (ui key area x y)
  "Three values: the index in the text of the area KEY that the pointer at X, Y is nearest, the
index of the character it is over, and true if that nearest place is the end of the line there."
  (let* ((rect (ui:rect-of ui key))
         (context (ui:ui-context ui))
         (state (area-state-state area))
         (string (core:text-state-string state)))
    (if (not (and rect context))
        (values (core:text-state-caret state) (core:text-state-caret state))
        (let* ((lines (area-lines context area string (area-inner-width area (ui:rect-w rect))))
               (height (area-line-height context))
               (row (max 0 (min (1- (length lines))
                                (floor (+ (- y (ui:rect-y rect) (theme:theme-field-padding-y theme:*theme*)) (area-state-offset area))
                                       height))))
               (line (svref lines row)))
          (multiple-value-bind (index character)
              (widgets:index-at context (widgets:ui-font context) (subseq string (car line) (cdr line))
                                (- x (ui:rect-x rect) (area-left area)))
            (values (+ (car line) index) (+ (car line) character)
                    (= (+ (car line) index) (cdr line))))))))

(defun area-move-vertically (context area lines down extend)
  "The text state of AREA with the caret a line up (or DOWN), at the x it was at when Up or Down
was first pressed; at the first or last line, to the start or the end."
  (let* ((state (area-state-state area))
         (string (core:text-state-string state))
         (caret (core:text-state-caret state))
         (font (widgets:ui-font context))
         (row (area-line-of lines caret (core:text-state-upstream state)))
         (line (svref lines row))
         (x (or (area-state-goal-x area)
                (setf (area-state-goal-x area)
                      (float (core:context-caret-x context font (subseq string (car line) (cdr line))
                                                   (- caret (car line)))
                             1f0))))
         (target (+ row (if down 1 -1))))
    (cond ((< target 0) (core:text-place-caret state 0 :extend extend))
          ((>= target (length lines)) (core:text-place-caret state (length string) :extend extend))
          (t (let* ((line (svref lines target))
                    (index (+ (car line)
                              (core:context-index-at-x context font
                                                       (subseq string (car line) (cdr line)) x))))
               (core:text-place-caret state index
                                      :extend extend :upstream (= index (cdr line))))))))

(defun area-page (ui area)
  "How many lines a page of the text AREA is: those it shows, but one."
  (let ((context (ui:ui-context ui)))
    (max 1 (1- (floor (area-state-inner-height area) (area-line-height context))))))

(defun vertical-key-p (event)
  "True if the key EVENT moves the caret up or down a text area, which keeps the x it started from."
  (let ((key (core:key-event-logical-key event)))
    (or (member key (list core:+key-up+ core:+key-down+ core:+key-page-up+ core:+key-page-down+))
        #+darwin (and (characterp key)
                      (eql (logandc2 (core:key-event-modifiers event) core:+modifier-shift+)
                           core:+modifier-control+)
                      (member key '(#\n #\p #\v) :test #'char-equal)))))

#+darwin
(defun area-scroll-key (ui area event)
  "A Mac's Home, End, Page Up and Page Down scroll the text AREA and leave the caret where it is. True
if EVENT was one of them."
  (let ((key (core:key-event-logical-key event))
        (context (ui:ui-context ui)))
    (when (and context
               (eql (core:key-event-modifiers event) 0)
               (member key (list core:+key-home+ core:+key-end+
                                 core:+key-page-up+ core:+key-page-down+)))
      (let ((page (* (area-page ui area) (area-line-height context)))
            (offset (area-state-offset area)))
        (setf (area-state-offset area)
              (cond ((eql key core:+key-home+) 0f0)
                    ((eql key core:+key-end+) most-positive-single-float)
                    ((eql key core:+key-page-up+) (max 0f0 (- offset page)))
                    (t (+ offset page)))))
      t)))

(defun area-key (ui area event width)
  "What the key EVENT does to the text of AREA, as two values: the new text state and true if the
key was one for the area."
  (let* ((context (ui:ui-context ui))
         (state (area-state-state area))
         (key (core:key-event-logical-key event))
         (modifiers (core:key-event-modifiers event))
         (shift (core:modifier-down-p modifiers core:+modifier-shift+))
         (plain (core:plain-modifiers-p modifiers))
         (held (logandc2 modifiers core:+modifier-shift+))
         (arrow (member key (list core:+key-up+ core:+key-down+ core:+key-left+ core:+key-right+)))
         ;; Command with an arrow goes to an end on macOS; elsewhere Control with one moves by a
         ;; word or a paragraph, which EDIT-TEXT does, and Home and End go to the ends of the line.
         (command #+darwin (and arrow (eql held core:+modifier-super+)) #-darwin nil)
         ;; The keys of Cocoa's text that need the lines: Control with an arrow to the side, N, P, V, O.
         (control #+darwin (and (eql held core:+modifier-control+) (characterp key)
                                (char-downcase key))
                  #-darwin nil)
         (line-ends #-darwin (and plain (member key (list core:+key-home+ core:+key-end+)))
                    #+darwin nil)
         (to-line-ends (or line-ends
                           (and (or command (member control (list core:+key-left+ core:+key-right+)))
                                (member key (list core:+key-left+ core:+key-right+)))))
         (page (and (member key (list core:+key-page-up+ core:+key-page-down+))
                    (or plain #+darwin (eql held core:+modifier-alt+))))
         (down (eq (core:key-event-kind event) :down)))
    (declare (ignorable held arrow control))
    (flet ((lines ()
             (area-lines context area (core:text-state-string state) (area-inner-width area width)))
           (line-at (state)
             (let ((lines (area-lines context area (core:text-state-string state)
                                      (area-inner-width area width))))
               (svref lines (area-line-of lines (core:text-state-caret state)
                                          (core:text-state-upstream state))))))
      (cond
        ((not down) (values state nil))
        ;; Return, or on a Mac Option-Return as well, as in its own text views.
        ((and (eql key #\Return)
              (or plain
                  #+darwin (eql (logandc2 modifiers core:+modifier-shift+) core:+modifier-alt+)))
         (values (core:text-insert state (string #\Linefeed)) t))
        ((and (or (eql key core:+key-up+) (eql key core:+key-down+)) command)
         (values (core:text-move state (if (eql key core:+key-up+) :start :end) :extend shift) t))
        ;; The x it keeps to is kept for the next Up or Down; any other key forgets it (TEXT-AREA).
        ((or (and plain (or (eql key core:+key-up+) (eql key core:+key-down+)))
             #+darwin (member control '(#\n #\p)))
         (values (area-move-vertically context area (lines)
                                       (or (eql key core:+key-down+) (eql control #\n))
                                       shift)
                 t))
        ((or page #+darwin (eql control #\v))
         (let ((new state))
           (loop :repeat (area-page ui area)
                 :do (setf (area-state-state area) new
                           new (area-move-vertically context area (lines)
                                                     (not (eql key core:+key-page-up+)) shift)))
           (setf (area-state-state area) state)
           (values new t)))
        #+darwin
        ((eql control #\o)
         (values (core:text-place-caret (core:text-insert state (string #\Linefeed))
                                        (core:text-state-selection-start state))
                 t))
        ;; The start or the end of the line the caret is on.
        (to-line-ends
         (let ((line (line-at state))
               (start (member key (list core:+key-left+ core:+key-home+))))
           (values (core:text-place-caret state (if start (car line) (cdr line))
                                          :extend shift :upstream (not start))
                   t)))
        #+darwin
        ((and (eql key #\Backspace) (eql held core:+modifier-super+)
              (not (core:text-state-selection-p state))
              (< (car (line-at state)) (core:text-state-caret state)))
         (let ((start (car (line-at state))))
           (values (core:text-replace state start (core:text-state-caret state) "") t)))
        (t
         (multiple-value-bind (pasted command)
             (clipboard-edit state event context)
           (if command
               (values pasted t)
               (core:edit-text state event))))))))

(defun area-most-offset (ui area width rows)
  "How far down the lines of the text AREA can be scrolled, in points, or NIL if UI has no context to
lay the lines out with."
  (let ((context (ui:ui-context ui)))
    (when context
      (let ((lines (area-lines context area
                               (core:text-state-string (shown-text-state area (area-state-state area)))
                               (area-inner-width area width)))
            (height (area-line-height context))
            (inner (if (plusp (area-state-inner-height area))
                       (area-state-inner-height area)
                       (* rows (area-line-height context)))))
        (max 0f0 (- (* (length lines) height) inner))))))

(defun keep-area-caret-visible (ui area width rows)
  (let ((context (ui:ui-context ui)))
    (when context
      (let* ((state (shown-text-state area (area-state-state area)))
             (lines (area-lines context area (core:text-state-string state) (area-inner-width area width)))
             (height (area-line-height context))
             (inner (if (plusp (area-state-inner-height area))
                        (area-state-inner-height area)
                        (* rows height)))
             (top (* height (area-line-of lines (core:text-state-caret state)
                                          (core:text-state-upstream state))))
             (offset (area-state-offset area)))
        (cond ((< top offset) (setf offset top))
              ((> (+ top height) (+ offset inner)) (setf offset (- (+ top height) inner))))
        (setf (area-state-offset area)
              (max 0f0 (min offset (max 0f0 (- (* (length lines) height) inner)))))))))

(defmethod ui:drag-scrolls ((state area-state) dy)
  (let ((offset (area-state-offset state))
        (most (area-state-most state)))
    (when (> most 0f0)
      (if (or (and (plusp dy) (plusp offset))
              (and (minusp dy) (< offset most)))
          :can
          :end))))

(defmethod ui:drag-wheel-lines ((state area-state) dy)
  (/ dy (float core:+points-per-line+ 1f0)))

(defun area-position (ui key area width index)
  "As FIELD-POSITION, for a text area."
  (let ((rect (ui:rect-of ui key))
        (context (ui:ui-context ui)))
    (when (and rect context)
      (let* ((string (core:text-state-string (shown-text-state area (area-state-state area))))
             (lines (area-lines context area string (area-inner-width area width)))
             (height (area-line-height context))
             (row (area-line-of lines index))
             (line (svref lines row))
             (top (+ (ui:rect-y rect) (theme:theme-field-padding-y theme:*theme*)
                     (* row height) (- (area-state-offset area)))))
        (when (and (>= top (- (ui:rect-y rect) 1f0))
                   (<= (+ top height) (+ (ui:rect-y rect) (ui:rect-h rect) 1f0)))
          (values (+ (ui:rect-x rect) (area-left area)
                     (core:context-caret-x context (widgets:ui-font context)
                                           (subseq string (car line) (cdr line)) (- index (car line))))
                  top
                  (+ top height)))))))

(defun say-area-caret (ui key area width)
  "Say where in the window the input method is to take the caret of the text area KEY, whose state is
AREA and which is WIDTH wide, to be (see INPUT-METHOD-POSITION), from where the area was laid out
last."
  (let ((rect (ui:rect-of ui key))
        (context (ui:ui-context ui)))
    (if (not (and rect context))
        (say-text-input-caret ui 0f0 0f0 0f0)
        (let* ((shown (shown-text-state area (area-state-state area)))
               (string (core:text-state-string shown))
               (lines (area-lines context area string (area-inner-width area width)))
               (height (area-line-height context))
               (position (input-method-position area (area-state-state area)))
               (row (area-line-of lines position (core:text-state-upstream shown)))
               (line (svref lines row))
               (x (core:context-caret-x context (widgets:ui-font context)
                                        (subseq string (car line) (cdr line))
                                        (- position (car line)))))
          (say-text-input-caret ui (+ (ui:rect-x rect) (area-left area) x)
                                (+ (ui:rect-y rect) (theme:theme-field-padding-y theme:*theme*)
                                   (* row height) (- (area-state-offset area)) 1)
                                (- height 2))))))

(defun text-area (string
                  &key (id (widgets:required-id 'text-area)) tooltip labelled-by
                    (width 320) (rows 6) (enabled t) (flex 0) font plain read-only placeholder focus)
  "An editable text of several lines showing STRING in FONT (see LABEL; the theme's body font if not
given), its lines as far apart as FONT's line height (or its ascent and descent), WIDTH points wide
and ROWS lines tall, whose long
lines go on in the next. Returns the text now and whether the person changed it this frame. Return
puts in a line feed; Up and Down move a line (Command with them, to the start and the end), Command
with Left and Right to the start and the end of the line; the other keys, and copy, cut and paste,
are a text field's. Pass what it returned back in the next frame; if the application passes something
else, that is what is shown. A PLAIN area is its text alone, with no box, until it has the keyboard:
code to read and copy, say, where a box would be one more line on the page. With READ-ONLY true, the
text can be selected, navigated, scrolled and copied, but not edited. PLACEHOLDER is shown dimmed
when empty; FOCUS gives the area keyboard focus on that frame."
  (multiple-value-bind (text changed)
      (lines-of-text string id tooltip labelled-by width rows enabled flex (widgets:widget-face font :body)
                     nil '() plain read-only placeholder focus)
    (values text changed)))

(defun code-view (string
                  &key (id (widgets:required-id 'code-view)) tooltip labelled-by
                    (width 480) (rows 12) (enabled t) (flex 0) font marks plain
                    read-only placeholder focus)
  "Code to read and edit: a text area (see TEXT-AREA) in FONT, the theme's code font if not given
(Menlo in the themes the library has), with the number of each line beside it. PLAIN, it is the
numbers and the lines alone, with no box and no rule between them, until it has the keyboard. MARKS marks lines,
each (LINE COLOUR) or (LINE COLOUR NOTE): LINE is its number, from 1; COLOUR a colour or a colour of
the theme (as THEME-COLOR takes it, :field-invalid for an error, :accent for the line a press
called), which the line's number is drawn on and the line's band is a quarter of; NOTE what the mark
says, which a screen reader reads with the area. A long line goes on in the next, under no number.
READ-ONLY, PLACEHOLDER and FOCUS behave as for TEXT-AREA.
Returns the text now, whether the person changed it this frame, and the number of the line the caret
is on."
  (lines-of-text string id tooltip labelled-by width rows enabled flex (widgets:widget-face font :code)
                 t (mapcar #'resolve-mark marks) plain read-only placeholder focus))

(defun resolve-mark (mark)
  "A mark of a code view, (LINE COLOUR [NOTE]), as the area keeps it: (LINE COLOUR BAND NOTE)."
  (destructuring-bind (line color &optional note)
      (if (and (consp mark) (typep (first mark) '(integer 1)) (consp (rest mark))
               (or (null (cddr mark)) (and (consp (cddr mark)) (null (cdddr mark))
                                           (or (null (third mark)) (stringp (third mark))))))
          mark
          (error "A mark of a code view is (LINE COLOUR) or (LINE COLOUR NOTE), with LINE a line's ~
                  number from 1 and NOTE a string, not ~s." mark))
    (list line (theme:theme-color color) (theme:theme-color (list color :alpha 0.25)) note)))

(defun lines-of-text (string id tooltip labelled-by width rows enabled flex face numbered marks
                      &optional plain read-only placeholder focus)
  "A text area or a code view (NUMBERED, with MARKS): see TEXT-AREA and CODE-VIEW."
  (let* ((ui ui:*ui*)
         (box (ui:open-box ui :text-area :id id :tooltip tooltip :labelled-by labelled-by))
         (key (box:box-key box))
         (widgets:*face* (setf (box:box-font box) face))
         (area (ui:state-of ui key #'make-area-state))
         (width (float width 1f0))
         (changed nil)
         (moved nil))
    (unless (string= (core:text-state-string (area-state-state area)) string)
      (setf (area-state-state area) (core:make-text-state string)
            (area-state-offset area) 0f0
            (area-state-goal-x area) nil)
      (forget-edits area))
    (setf (box:box-enabled box) enabled
          (box:box-interactive box) enabled
          (box:box-focusable box) enabled
          (box:box-pref-w box) width
          (box:box-n3 box) rows
          (box:box-data box) area
          (box:box-flex box) (float flex 1f0)
          ;; Numbered or not, which the layout hash takes, and plain or not (2 more).
          (box:box-n2 box) (+ (if numbered 1f0 0f0) (if plain 2f0 0f0))
          (area-state-numbered area) numbered
          (area-state-marks area) marks
          (area-state-placeholder area) (or placeholder "")
          (area-state-read-only area) (and read-only t)
          (widgets:text-press-selects area) (and enabled t))
    (unless numbered
      (setf (area-state-gutter area) 0f0))
    (when (and enabled focus (/= (ui:ui-focus ui) key))
      (setf (ui:ui-focus ui) key))
    (when enabled
      (ui:want-cursor ui key :text)
      (let ((x (ui:ui-pointer-x ui))
            (y (ui:ui-pointer-y ui)))
        (when (and (= (ui:ui-hot ui) key) (ui:ui-pressed ui))
          (ui:consume-press ui)
          (ui:focus-by-click ui key)
          (setf (ui:ui-active ui) key
                (area-state-goal-x area) nil
                (editable-run area) nil
                moved t)
          (when (editable-marked area)
            (setf (area-state-state area) (commit-composition area (area-state-state area) nil)
                  changed t)
            (end-input-method-composition ui))
          (multiple-value-bind (index character) (area-index-at ui key area x y)
            (setf (area-state-state area)
                  (widgets:press-text area (area-state-state area) index character
                                      (ui:ui-click-count ui))))
          (widgets:touch-selected ui area (area-state-state area)))
        (when (and (= (ui:ui-active ui) key) (ui:ui-down ui))
          (let ((new (multiple-value-bind (index character upstream) (area-index-at ui key area x y)
                       (widgets:drag-text area (area-state-state area) index character upstream))))
            (unless (eq new (area-state-state area))
              (setf (area-state-state area) new
                    moved t))))
        (when (and (= (ui:ui-active ui) key) (ui:ui-released ui))
          (ui:consume-release ui)
          (setf (ui:ui-active ui) 0))
        ;; The wheel moves the lines if they can go its way, and is otherwise left for what the text
        ;; area is in (with no context to know how far they go, it is taken).
        (when (and (= (ui:ui-hot ui) key)
                   (let ((most (area-most-offset ui area width rows)))
                     (or (null most)
                         (widgets:wheel-can-move-p (ui:ui-wheel-dy ui) (area-state-offset area) most))))
          (multiple-value-bind (dx dy) (ui:consume-wheel ui)
            (declare (ignore dx))
            (when (/= dy 0f0)
              (decf (area-state-offset area) (* dy (float core:+points-per-line+ 1f0)))))))
      (when (= (ui:ui-focus ui) key)
        (when (ui:ui-inputs ui)
          (setf (widgets:text-press-controls area) nil))
        (dolist (event (copy-list (ui:ui-inputs ui)))
          (cond
            ((not (typep event 'core:key-event))
             (if read-only
                 (ui:consume-input ui event)
                 (let ((new (take-text-input ui area (area-state-state area) event nil)))
                   (unless (string= (core:text-state-string new)
                                    (core:text-state-string (area-state-state area)))
                     (setf changed t))
                   (setf (area-state-state area) new
                         (area-state-goal-x area) nil
                         moved t))))
            ((not (member event (ui:ui-keys ui) :test #'eq)))
            #+darwin
            ((area-scroll-key ui area event)
             (ui:consume-key ui event))
            (read-only
             ;; Allow navigation, selection, and copying, ignoring the keys that change the text.
             (let ((command (core:clipboard-key event))
                   (k (core:key-event-logical-key event))
                   (mods (core:key-event-modifiers event)))
               (declare (ignorable k mods))
               (cond
                 ((eq command :copy)
                  (clipboard-edit (area-state-state area) event (ui:ui-context ui))
                  (ui:consume-key ui event))
                 ((or command (undo-key event)
                      #+darwin (and (eql mods core:+modifier-control+) (eql k #\k)))
                  (ui:consume-key ui event))
                 (t
                  (multiple-value-bind (new edited) (area-key ui area event width)
                    (when (and edited
                               (string= (core:text-state-string new)
                                        (core:text-state-string (area-state-state area))))
                      (ui:consume-key ui event)
                      (unless (vertical-key-p event)
                        (setf (area-state-goal-x area) nil))
                      (setf (area-state-state area) new
                            moved t)))))))
            (t
             (multiple-value-bind (new edited)
                 (edit-with-history area (area-state-state area) event
                                    (lambda (text event)
                                      (declare (ignore text))
                                      (area-key ui area event width)))
               (when edited
                 (ui:consume-key ui event)
                 (unless (vertical-key-p event)
                   (setf (area-state-goal-x area) nil))
                 (unless (string= (core:text-state-string new)
                                  (core:text-state-string (area-state-state area)))
                   (setf changed t))
                 (setf (area-state-state area) new
                       moved t))))))))
    (when (and enabled (or (ui:ui-touch-p ui) (widgets:text-press-controls area)))
      (edit-bar:edit-controls
       ui key area
       :read-only read-only
       :text (lambda () (area-state-state area))
       :replace (lambda (new &optional edit)
                  (when (and edit (noted-edit area (area-state-state area) new))
                    (setf changed t
                          (area-state-goal-x area) nil
                          moved t))
                  (setf (area-state-state area) new))
       :index-at (lambda (x y) (area-index-at ui key area x y))
       :position (lambda (index) (area-position ui key area width index))))
    (cond ((or (not enabled) read-only)
           (setf (editable-marked area) nil))
          ((and (editable-marked area) (/= (ui:ui-focus ui) key))
           (setf (area-state-state area) (commit-composition area (area-state-state area) nil)
                 changed t)))
    (if moved
        (keep-area-caret-visible ui area width rows)
        ;; Only kept inside the lines; the wheel may leave the caret out of sight.
        (let ((most (area-most-offset ui area width rows)))
          (when most
            (setf (area-state-offset area) (max 0f0 (min (area-state-offset area) most))))))
    (let ((most (area-most-offset ui area width rows)))
      (when most
        (setf (area-state-most area) (float most 1f0))))
    (when (and enabled (not read-only) (= (ui:ui-focus ui) key))
      (say-area-caret ui key area width)
      (say-input-traits ui (area-state-state area) :default :default nil t))
    (let ((shown (shown-text-state area (area-state-state area))))
      (blink-caret ui area (and enabled (not read-only) (= (ui:ui-focus ui) key) shown))
      (setf (box:box-look box) (widgets:look-of ui key enabled)
            (box:box-text box) (core:text-state-string shown)
            (box:box-n1 box) (area-state-offset area)))
    (ui:close-box ui)
    (let ((state (area-state-state area)))
      (values (core:text-state-string state) changed
              (line-of (core:text-state-string state) (core:text-state-caret state))))))
