(defpackage #:almighty-bolt/event
  (:use #:cl)
  (:local-nicknames (#:clock #:almighty-bolt/clock))
  (:export #:event
           #:event-timestamp
           #:+key-up+
           #:+key-down+
           #:+key-left+
           #:+key-right+
           #:+key-home+
           #:+key-end+
           #:+key-page-up+
           #:+key-page-down+
           #:+key-insert+
           #:+key-menu+
           #:+key-delete-forward+
           #:+key-f10+
           #:+modifier-shift+
           #:+modifier-control+
           #:+modifier-alt+
           #:+modifier-super+
           #:+modifier-shortcut+
           #:+modifier-word+
           #:+modifier-secondary-press+
           #:shortcut-modifiers-p
           #:command-modifiers-p
           #:plain-modifiers-p
           #:clipboard-key
           #:cancel-key-p
           #:modifier-down-p
           #:pointer-event
           #:make-pointer-event
           #:pointer-event-kind
           #:pointer-event-x
           #:pointer-event-y
           #:pointer-event-button
           #:pointer-event-buttons
           #:pointer-event-modifiers
           #:pointer-event-click-count
           #:wheel-event
           #:make-wheel-event
           #:wheel-event-x
           #:wheel-event-y
           #:wheel-event-dx
           #:wheel-event-dy
           #:wheel-event-precise-p
           #:wheel-event-modifiers
           #:+points-per-line+
           #:wheel-event-lines
           #:key-event
           #:make-key-event
           #:key-event-kind
           #:key-event-physical-key
           #:key-event-logical-key
           #:key-event-modifiers
           #:key-event-repeat-p
           #:text-input-event
           #:make-text-input-event
           #:text-input-event-text
           #:menu-event
           #:make-menu-event
           #:menu-event-menu
           #:menu-event-item
           #:edit-event
           #:make-edit-event
           #:edit-event-revision
           #:edit-event-start
           #:edit-event-end
           #:edit-event-text
           #:edit-event-selection-start
           #:edit-event-selection-end
           #:composition-event
           #:make-composition-event
           #:composition-event-kind
           #:composition-event-text
           #:composition-event-selection-start
           #:composition-event-selection-length
           #:resize-event
           #:make-resize-event
           #:resize-event-width
           #:resize-event-height
           #:scale-event
           #:make-scale-event
           #:scale-event-scale
           #:focus-event
           #:make-focus-event
           #:focus-event-focused-p
           #:touch-event
           #:make-touch-event
           #:touch-event-id
           #:touch-event-kind
           #:touch-event-x
           #:touch-event-y
           #:touch-event-pointer-kind
           #:touch-event-pressure
           #:insets-event
           #:make-insets-event
           #:insets-event-top
           #:insets-event-right
           #:insets-event-bottom
           #:insets-event-left
           #:insets-event-keyboard
           #:trait-event
           #:make-trait-event
           #:trait-event-appearance
           #:trait-event-font-scale
           #:trait-event-reduced-motion-p
           #:trait-event-high-contrast-p
           #:back-gesture-event
           #:make-back-gesture-event
           #:back-gesture-event-phase
           #:back-gesture-event-progress
           #:back-gesture-event-edge
           #:lifecycle-event
           #:make-lifecycle-event
           #:lifecycle-event-state))

(in-package #:almighty-bolt/event)

;;; Events are plain, immutable structures: numbers, keywords and strings, so a
;;; script of them can be written with PRIN1 and read back. Every event carries
;;; the library clock's time in nanoseconds. Positions are in logical pixels,
;;; measured from the top left of the window's content.
;;;
;;; The platform layer creates events outside the frame, when the operating
;;; system delivers them, so their allocation is not charged to an app.

(defun required (name)
  (error "~s is required." name))

;;; Keys that make no character have no character of their own, so a key event names
;;; them with the characters that AppKit gives them, which are in the Unicode private
;;; use area (NSUpArrowFunctionKey and the rest), and a port gives the same ones. The
;;; other keys an app needs have characters: #\Backspace, #\Tab, #\Return, #\Escape
;;; and #\Space.

(defconstant +key-up+ (code-char #xF700))
(defconstant +key-down+ (code-char #xF701))
(defconstant +key-left+ (code-char #xF702))
(defconstant +key-right+ (code-char #xF703))
(defconstant +key-delete-forward+ (code-char #xF728))
(defconstant +key-home+ (code-char #xF729))
(defconstant +key-end+ (code-char #xF72B))
(defconstant +key-page-up+ (code-char #xF72C))
(defconstant +key-page-down+ (code-char #xF72D))
(defconstant +key-insert+ (code-char #xF727))
(defconstant +key-menu+ (code-char #xF735))
;; Opens the menu bar the library draws where the system shows none (menu-bar.lisp).
(defconstant +key-f10+ (code-char #xF70D))

;;; Modifier keys are a small bit set of our own; the platform layer maps the
;;; operating system's flags onto it.

(defconstant +modifier-shift+ 1)
(defconstant +modifier-control+ 2)
(defconstant +modifier-alt+ 4)
(defconstant +modifier-super+ 8)

(deftype modifiers () '(unsigned-byte 8))

(declaim (inline modifier-down-p))
(defun modifier-down-p (modifiers flag)
  "True if the modifier FLAG is set in the bit set MODIFIERS."
  (logtest modifiers flag))

;;; What the modifiers mean differs between the platforms, and the library asks for the meaning, not
;;; the key: an app written on one platform then answers to the keys people use on another.

(defconstant +modifier-shortcut+ #+darwin +modifier-super+ #-darwin +modifier-control+
  "The modifier of shortcuts (Copy, Save, Undo): Command on macOS, Control on Windows and Linux.")

(defconstant +modifier-word+ #+darwin +modifier-alt+ #-darwin +modifier-control+
  "Held with an arrow (or Backspace), moves (or deletes) by a word: Option on macOS, Control
elsewhere.")

(defconstant +modifier-secondary-press+ #+darwin +modifier-control+ #-darwin 0
  "Held with a press of the primary button, makes it a secondary press, as the other button's is:
Control on macOS; nothing elsewhere, where Control-click is a click.")

(defun shortcut-modifiers-p (modifiers)
  "True if MODIFIERS make a key a shortcut: +MODIFIER-SHORTCUT+ held, and not the platform's other
modifier of commands (Control on macOS; Alt elsewhere, since Control and Alt together are AltGr,
which types characters)."
  (and (modifier-down-p modifiers +modifier-shortcut+)
       (not (modifier-down-p modifiers #+darwin +modifier-control+ #-darwin +modifier-alt+))))

(defun command-modifiers-p (modifiers)
  "True if MODIFIERS make a key a command and not typing: on macOS Command or Control (Option types
characters there), elsewhere Control, Alt or the Windows key (a key's character typed with AltGr
arrives without them)."
  (modifier-down-p modifiers #+darwin (logior +modifier-super+ +modifier-control+)
                             #-darwin (logior +modifier-control+ +modifier-alt+ +modifier-super+)))

(defun plain-modifiers-p (modifiers)
  "True if MODIFIERS hold nothing, or Shift alone: a widget that has the keyboard may take a key so
held. With Command, Control, Option (Alt) or the Windows key it is the app's, unless it is one that
edits text on the platform."
  (zerop (logandc2 modifiers +modifier-shift+)))

(defstruct (event (:constructor nil))
  "Base of every event."
  (timestamp (required 'timestamp) :type clock:nanoseconds :read-only t))

(defstruct (pointer-event (:include event))
  "The pointer went down, went up, moved, entered or left the window.
BUTTON is the button that changed (0 left, 1 right, 2 middle) or NIL for moves;
BUTTONS is the bit set of buttons now down, so a drag is a :MOVE with BUTTONS."
  (kind (required 'kind) :type (member :down :up :move :enter :leave) :read-only t)
  (x 0d0 :type double-float :read-only t)
  (y 0d0 :type double-float :read-only t)
  (button nil :type (or null (unsigned-byte 8)) :read-only t)
  (buttons 0 :type (unsigned-byte 8) :read-only t)
  (modifiers 0 :type modifiers :read-only t)
  (click-count 0 :type (unsigned-byte 8) :read-only t))

(defstruct (wheel-event (:include event))
  "A scroll wheel or trackpad scroll at (X, Y). PRECISE-P is true for pixel
deltas (trackpads) and false for line deltas (wheels)."
  (x 0d0 :type double-float :read-only t)
  (y 0d0 :type double-float :read-only t)
  (dx 0d0 :type double-float :read-only t)
  (dy 0d0 :type double-float :read-only t)
  (precise-p nil :type boolean :read-only t)
  (modifiers 0 :type modifiers :read-only t))

(defconstant +points-per-line+ 24d0
  "How many points a line of the scroll wheel is worth: the height of a row of a list
or a grid. A wheel gives its deltas in lines and a trackpad in points (the event's
PRECISE-P says which), and an app that scrolls by rows reads both in lines.")

(defun wheel-event-lines (event)
  "The scroll of the wheel EVENT as two values, across and down, in lines: a wheel's
deltas as they are, and a trackpad's (precise ones, in points) divided by
+POINTS-PER-LINE+. A positive DY is the content moving down."
  (if (wheel-event-precise-p event)
      (values (/ (wheel-event-dx event) +points-per-line+)
              (/ (wheel-event-dy event) +points-per-line+))
      (values (wheel-event-dx event) (wheel-event-dy event))))

(defstruct (key-event (:include event))
  "A key went down or up. PHYSICAL-KEY is the platform's key code for the key's
position; LOGICAL-KEY is the character it produces, or NIL for keys that
produce none."
  (kind (required 'kind) :type (member :down :up) :read-only t)
  (physical-key 0 :type (unsigned-byte 16) :read-only t)
  (logical-key nil :type (or null character) :read-only t)
  (modifiers 0 :type modifiers :read-only t)
  (repeat-p nil :type boolean :read-only t))

(defstruct (text-input-event (:include event))
  "Text to insert, after the operating system's input handling."
  (text (required 'text) :type string :read-only t))

(defstruct (menu-event (:include event))
  "An item of one of the app's own menus was chosen, by the menu or its shortcut: MENU is the menu's
title and ITEM the item's."
  (menu (required 'menu) :type string :read-only t)
  (item (required 'item) :type string :read-only t))

;; A native keyboard works on a copy of the field's text and says what it did to it: TEXT in place of
;; what was from START to END, and the selection after, all counted in UTF-16 units as iOS and Android
;; count. REVISION is the one of the INPUT-TRAITS the copy came with.
(defstruct (edit-event (:include event)
                       (:constructor make-edit-event
                           (&key (timestamp (required :timestamp)) (revision 1) (start 0)
                                 (end start) (text "") (selection-start (+ start (length text)))
                                 (selection-end selection-start))))
  (revision 1 :type fixnum :read-only t)
  (start 0 :type fixnum :read-only t)
  (end 0 :type fixnum :read-only t)
  (text "" :type string :read-only t)
  (selection-start 0 :type fixnum :read-only t)
  (selection-end 0 :type fixnum :read-only t))

(defstruct (composition-event (:include event))
  "Input method composition: it started, its preedit text changed, or it was
committed. SELECTION-START and SELECTION-LENGTH are in characters of TEXT."
  (kind (required 'kind) :type (member :started :changed :committed) :read-only t)
  (text "" :type string :read-only t)
  (selection-start 0 :type (unsigned-byte 32) :read-only t)
  (selection-length 0 :type (unsigned-byte 32) :read-only t))

(defstruct (resize-event (:include event))
  "The window's content is now WIDTH by HEIGHT logical pixels."
  (width (required 'width) :type double-float :read-only t)
  (height (required 'height) :type double-float :read-only t))

(defstruct (scale-event (:include event))
  "The window's backing scale factor changed (2d0 on a Retina display)."
  (scale (required 'scale) :type double-float :read-only t))

(defstruct (focus-event (:include event))
  "The window gained or lost keyboard focus."
  (focused-p (required 'focused-p) :type boolean :read-only t))

(defun clipboard-key (event)
  "What the key EVENT asks of the clipboard, :COPY, :CUT or :PASTE, or NIL: the shortcut key with C, X
or V, and on Windows and Linux Control-Insert, Shift-Delete and Shift-Insert as well."
  (let ((key (key-event-logical-key event))
        (modifiers (key-event-modifiers event)))
    (when (and (eq (key-event-kind event) :down) (characterp key))
      (cond ((eql modifiers +modifier-shortcut+)
             (cond ((char-equal key #\c) :copy)
                   ((char-equal key #\x) :cut)
                   ((char-equal key #\v) :paste)
                   #-darwin ((eql key +key-insert+) :copy)))
            #-darwin
            ((eql modifiers +modifier-shift+)
             (cond ((eql key +key-insert+) :paste)
                   ((eql key +key-delete-forward+) :cut)))))))

(defun cancel-key-p (event)
  "True if the key EVENT cancels what is being asked: Escape, or on a Mac Command-period as well."
  (let ((key (key-event-logical-key event))
        (modifiers (key-event-modifiers event)))
    (or (and (eql key #\Escape) (plain-modifiers-p modifiers))
        #+darwin (and (eql key #\.) (eql modifiers +modifier-super+)))))

;;; --- what phones and tablets send ---

(defstruct (touch-event (:include event))
  "A finger, a stylus or a trackpad's pointer on a touch screen's system went down, moved, lifted or
was taken away (:CANCELLED: a system gesture or a call took it, and nothing is to happen). ID names
it from :BEGAN until it ends or is cancelled. PRESSURE is 0 to 1."
  (id 0 :type fixnum :read-only t)
  (kind (required 'kind) :type (member :began :moved :ended :cancelled) :read-only t)
  (x 0d0 :type double-float :read-only t)
  (y 0d0 :type double-float :read-only t)
  (pointer-kind :touch :type (member :touch :mouse :stylus) :read-only t)
  (pressure 0d0 :type double-float :read-only t))

(defstruct (insets-event (:include event))
  "How far in from each edge of the window the system's own parts reach (the status bar, the rounded
corners, the home indicator), and KEYBOARD, how much of the bottom the software keyboard covers. The
platform sends one a frame while the keyboard moves."
  (top 0d0 :type double-float :read-only t)
  (right 0d0 :type double-float :read-only t)
  (bottom 0d0 :type double-float :read-only t)
  (left 0d0 :type double-float :read-only t)
  (keyboard 0d0 :type double-float :read-only t))

(defstruct (trait-event (:include event))
  "What the person set for the whole system: dark or light, how large text is (FONT-SCALE times the
usual size), and less motion or more contrast."
  (appearance :light :type (member :dark :light) :read-only t)
  (font-scale 1d0 :type double-float :read-only t)
  (reduced-motion-p nil :type boolean :read-only t)
  (high-contrast-p nil :type boolean :read-only t))

(defstruct (back-gesture-event (:include event))
  "The system's gesture for going back, from the EDGE of the screen it began at: PROGRESS is how far
it has come, 0 to 1. :COMMITTED goes back, :CANCELLED does not. A back button sends :COMMITTED alone."
  (phase (required 'phase) :type (member :began :changed :committed :cancelled) :read-only t)
  (progress 0d0 :type double-float :read-only t)
  (edge :left :type (member :left :right) :read-only t))

(defstruct (lifecycle-event (:include event))
  "The system moved the app between the states it keeps apps in, or asked it to free memory."
  (state (required 'state) :type (member :foreground :background :inactive :memory-warning :terminate)
         :read-only t))
