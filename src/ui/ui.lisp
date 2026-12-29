(defpackage #:almighty-bolt/ui/ui
  (:use #:cl)
  (:local-nicknames (#:compat #:almighty-bolt/compat)
                    (#:hash #:almighty-bolt/ui/hash)
                    (#:box #:almighty-bolt/ui/box)
                    (#:core #:almighty-bolt/internals))
  (:export #:*drawing-view*
           #:ui-click-focused
           #:ui-text-focus
           #:ui
           #:make-ui
           #:*ui*
           #:ui-context
           #:ui-root
           #:ui-floats
           #:open-float
           #:close-float
           #:float-spec
           #:make-float-spec
           #:float-spec-anchor
           #:float-spec-placement
           #:float-spec-x
           #:float-spec-y
           #:float-spec-min-width
           #:float-spec-modal
           #:float-spec-tool
           #:ui-inspection
           #:ui-inert
           #:ui-menus
           #:ui-drag
           #:drag
           #:make-drag
           #:drag-origin
           #:drag-payload
           #:drag-label
           #:drag-x
           #:drag-y
           #:drag-moving
           #:drag-dropping
           #:ui-menu-chosen
           #:inspection
           #:make-inspection
           #:inspection-picking
           #:inspection-picked
           #:inspection-theme
           #:inspection-hover
           #:inspection-shown
           #:ui-parent
           #:ui-count
           #:ui-build-stamp
           #:ui-boxes
           #:ui-rect-pool
           #:ui-rect-count
           #:ui-hot
           #:ui-hot-since
           #:ui-toasts
           #:ui-tooltip-dismissed
           #:ui-active
           #:ui-focus
           #:ui-started
           #:ui-made-again
           #:+nowhere+
           #:ui-pointer-x
           #:ui-pointer-y
           #:ui-down
           #:ui-pressed
           #:ui-click-count
           #:ui-press-modifiers
           #:ui-released
           #:ui-secondary-pressed
           #:ui-moved
           #:ui-keys
           #:ui-inputs
           #:consume-input
           #:ui-wheel-dx
           #:ui-wheel-dy
           #:ui-queue
           #:ui-consumed
           #:ui-states
           #:ui-paint-cache
           #:ui-rects
           #:ui-id-rects
           #:ui-hits
           #:ui-hit-count
           #:ui-frame-layout-hash
           #:ui-frame-paint-hash
           #:ui-last-layout-hash
           #:ui-last-width
           #:ui-last-height
           #:ui-last-scale
           #:ui-last-paint-hash
           #:ui-last-list
           #:ui-saved-geometry
           #:ui-tab-pending
           #:ui-tabbed-to
           #:rect
           #:make-rect
           #:rect-x
           #:rect-y
           #:rect-w
           #:rect-h
           #:hit
           #:make-hit
           #:hit-key
           #:hit-id
           #:hit-x
           #:hit-y
           #:hit-w
           #:hit-h
           #:hit-focusable
           #:hit-moves
           #:hit-layer
           #:hit-keeps-drag
           #:hit-reaches
           ;; Fingers (see "a finger" below).
           #:ui-touch-p
           #:ui-touch-target
           #:ui-touches
           #:ui-drag-claim
           #:back-swipes-p
           #:holds-press-p
           #:take-back
           #:ui-back
           #:ui-back-key
           #:ui-input-traits
           #:take-drag-delta
           #:take-drag-release
           #:drag-scrolls
           #:drag-moving-p
           #:drag-wheel-lines
           #:ui-modal-layer
           #:duplicate-id
           #:duplicate-id-id
           #:duplicate-id-kinds
           #:duplicate-id-container
           #:open-box
           #:close-box
           #:begin-build
           #:enqueue-event
           #:begin-frame-input
           #:end-frame-input
           #:compute-hot
           #:consume-press
           #:focus-by-click
           #:ui-cursor
           #:want-cursor
           #:consume-release
           #:consume-secondary-press
           #:consume-key
           #:plain-keys
           #:consume-wheel
           #:rect-of
           #:rect-contains-p
           #:state-of))

(in-package #:almighty-bolt/ui/ui)

;;; What the interface is made of while a frame is described, and what it knows of the pointer
;;; and the keyboard. The interface is a function that is called for every build of every
;;; frame; the functions it calls make boxes here (WIDGETS), and those that can be clicked or
;;; typed into look at the INPUT of the frame, take the parts of it that are for them (which
;;; removes those parts, so that a second build of the same frame does not act on them
;;; again), and say what they did by returning it. Where things were in the last frame that
;;; was presented is what decides which of them the pointer is over, as 0009 says.

(defvar *ui* nil
  "The UI whose frame is being described.")

(defstruct (drag (:constructor make-drag (origin payload label x y)))
  "Something being dragged: what is carried (PAYLOAD), what the ghost under the pointer says
(LABEL), the key of the box it came from (ORIGIN), and where the press was. MOVING once the
pointer has gone far enough from there; DROPPING in the frame it is let go of, while it is moving."
  origin payload label (x 0f0) (y 0f0) (moving nil) (dropping nil))

(defstruct (rect (:constructor make-rect ()))
  (x 0f0 :type single-float)
  (y 0f0 :type single-float)
  (w 0f0 :type single-float)
  (h 0f0 :type single-float))

(defstruct (hit (:constructor make-hit ()))
  "A box of the last presented frame that takes the pointer, in the order they were drawn."
  (key 0 :type fixnum)
  (id nil)
  (x 0f0 :type single-float)
  (y 0f0 :type single-float)
  (w 0f0 :type single-float)
  (h 0f0 :type single-float)
  (focusable nil)
  (moves nil)
  ;; The key of the float it is in, or 0 for the screen.
  (layer 0 :type fixnum)
  ;; True of one that takes every drag that begins on it, which a finger therefore does not scroll.
  (keeps-drag nil)
  ;; True of a control, which a finger reaches from a little way off if it is small.
  (reaches nil))

(defconstant +touch-slop+ 10f0 "How far a finger goes before it is dragging.")
(defconstant +press-delay-ns+ 150000000 "How long a finger rests on what scrolls before it presses.")
(defconstant +long-press-ns+ 500000000 "How long a finger is held still for a long press.")
(defconstant +multi-tap-ns+ 300000000 "How soon after a tap another is the second of a pair.")
(defconstant +multi-tap-slop+ 40f0 "How near.")

(defstruct (finger (:constructor make-finger (id start-x start-y start-ns &aux (last-y start-y))))
  (id 0 :type fixnum :read-only t)
  (start-x 0f0 :type single-float :read-only t)
  (start-y 0f0 :type single-float :read-only t)
  (start-ns 0 :type integer :read-only t)
  ;; :PENDING (the press waits), :PRESSED, or :CLAIMED (it scrolls).
  (phase :pending :type (member :pending :pressed :claimed))
  ;; True once it has gone further than a tap does, and what it is for is known.
  (decided nil)
  ;; True while what it moves goes sideways (a drag from the left edge that goes back), and then
  ;; LAST-Y and the samples are across the screen, not down it.
  (across nil)
  ;; The key of what takes a long press where it began, or 0.
  (holds 0 :type fixnum)
  ;; Where it was last, while it scrolls.
  (last-y 0f0 :type single-float)
  ;; Where it was and when, newest first: what a fling's speed is taken from.
  (samples '() :type list))

(defconstant +nowhere+ -1000f0
  "The pointer's x and its y while it is not in the window.")

(defstruct (ui (:constructor make-ui ()))
  (boxes (make-array 128 :initial-element nil) :type simple-vector)
  (count 0 :type fixnum)
  (parent nil)
  (root nil)
  ;; The boxes of this build that float above the root (a menu, a tooltip, a dialog), in the order
  ;; they were opened, which is the order they are laid out, drawn and found by the pointer in.
  (floats (make-array 4 :adjustable t :fill-pointer 0))
  (context nil)
  ;; The pointer and keys, for this frame.
  (pointer-x +nowhere+ :type single-float)
  (pointer-y +nowhere+ :type single-float)
  (down nil)
  (pressed nil)
  ;; How many clicks in a row the press is, as the platform counts them.
  (click-count 1 :type fixnum)
  ;; The modifier keys down at the press (the event's bits).
  (press-modifiers 0 :type fixnum)
  (released nil)
  (secondary-pressed nil)
  (moved nil)
  (keys '() :type list)
  ;; Everything typed this frame, in the order it came: the key events (which are also in KEYS, for
  ;; the widgets that take keys) and the text and composition events of the input method. A canvas
  ;; takes them from here, so that a key and the text after it stay in order.
  (inputs '() :type list)
  (wheel-dx 0f0 :type single-float)
  (wheel-dy 0f0 :type single-float)
  ;; Which way the trackpad gesture in progress is going, so that a swipe goes one way.
  (wheel-lock (core:make-axis-lock))
  ;; The fingers (see below). TOUCH-P is true while the pointer is a finger or a stylus, and
  ;; TOUCH-TARGET is how large a control is to one. FINGER is the one that is the pointer, or NIL.
  (touch-p nil)
  (touch-target 44f0 :type single-float)
  (finger nil)
  ;; What the fingers did to canvases this frame, each (KEY ID KIND X Y), and which canvas each
  ;; finger began on, each (ID . KEY).
  (touches '() :type list)
  (canvas-fingers '() :type list)
  ;; What a finger scrolls (its key, or 0), how far down it has gone since that was last taken up,
  ;; and its speed when it lifted in this frame, or NIL.
  (drag-claim 0 :type fixnum)
  (drag-delta 0f0 :type single-float)
  (drag-release nil)
  ;; True if the finger lifted in this frame: the pointer is nowhere after it.
  (lifted nil)
  ;; The last tap, and how many came one after another.
  (tap-ns 0 :type integer)
  (tap-x 0f0 :type single-float)
  (tap-y 0f0 :type single-float)
  (taps 0 :type fixnum)
  ;; The system's back gesture, as the frame's event, and the Escape it became if it went through.
  (back nil)
  (back-key nil)
  ;; The input traits last given to the software keyboard, kept so that a field that stays the same
  ;; makes none anew.
  (input-traits nil)
  ;; Events that have arrived and not been looked at yet, oldest first.
  (queue '() :type list)
  ;; The widget the pointer is over, the one a press began on, the one with the keyboard.
  (hot 0 :type fixnum)
  ;; When the pointer came onto what it is over (the time of the frame), and whether a press since
  ;; has put the tooltip of it away: a tooltip shows when the pointer has rested on its widget.
  (hot-since 0 :type (unsigned-byte 62))
  ;; The toasts showing, oldest first: (words . until), UNTIL a time in nanoseconds.
  (toasts '() :type list)
  (tooltip-dismissed nil)
  ;; What the inspector, in a window of its own, has asked of this window (see inspection.lisp), or
  ;; NIL while no inspector looks at it.
  (inspection nil)
  ;; The app's own menus this build described (APP-MENU), each title then its items, kept and
  ;; reused from build to build; and the menu and item chosen this frame, or NIL.
  (menus (make-array 4 :adjustable t :fill-pointer 0))
  (menu-chosen nil)
  ;; What is being dragged (a DRAG), or NIL.
  (drag nil)
  ;; How many design surfaces the build is inside (see design-surface.lisp): what is described there
  ;; is drawn and takes no input, and a float opened there is inert too.
  (inert 0 :type fixnum)
  (active 0 :type fixnum)
  (focus 0 :type fixnum)
  ;; True once a frame has been laid out and drawn: the window has opened, and a canvas that asks
  ;; for the keyboard (AUTOFOCUS) can no longer be given it for that.
  (started nil)
  ;; How many times the app has been made again with this ui (INHERIT-STATE), so that an app in a
  ;; pane of it is made again too.
  (made-again 0 :type fixnum)
  (tab-pending nil)
  ;; The widget Tab or Shift-Tab has just brought the keyboard to, until it has seen so, or 0.
  (tabbed-to 0 :type fixnum)
  ;; True if the keyboard is where it is because the pointer pressed there (a field), so that
  ;; a press anywhere else takes it away; a button the keyboard went to by Tab keeps it.
  (click-focused nil)
  ;; The widget that had the input method in the last frame, 0 for none.
  (text-focus 0 :type fixnum)
  ;; The shape the pointer has, from the widget it is over (or that a press began on) in this build.
  (cursor :arrow)
  ;; True if this build took something from the frame's input, which may have changed what
  ;; the application holds, so that the frame is built again.
  (consumed nil)
  ;; Per widget, by key: what must outlive a frame (a field's caret), where it was, what was
  ;; painted for it.
  (states (make-hash-table))
  (rects (make-hash-table))
  ;; The keys of the boxes of this build, to see that no two are the same (CLAIM-KEY): an open
  ;; addressing table whose entries count only if their stamp is this build's, so that it is not
  ;; cleared between builds.
  (seen-keys (make-array 256 :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (*)))
  (seen-stamps (make-array 256 :element-type 'fixnum :initial-element -1)
   :type (simple-array fixnum (*)))
  (build-stamp 0 :type fixnum)
  ;; The records that RECTS and ID-RECTS refer to: the first RECT-COUNT of the pool, kept and
  ;; reused from layout to layout.
  (rect-pool (make-array 32 :adjustable t :fill-pointer 0))
  (rect-count 0 :type fixnum)
  (id-rects (make-hash-table :test 'equal))
  (paint-cache (make-hash-table))
  ;; The boxes of the last presented frame that take the pointer, in the order drawn: the
  ;; first HIT-COUNT of the HITS, which are kept and reused from frame to frame.
  (hits (make-array 32 :adjustable t :fill-pointer 0))
  (hit-count 0 :type fixnum)
  ;; The key of the last modal float of the last presented frame (a dialog), or 0: the keyboard stays
  ;; in it.
  (modal-layer 0 :type fixnum)
  ;; What the frame described, and what the last presented one did, to be compared.
  (frame-layout-hash 0 :type compat:hash)
  (frame-paint-hash 0 :type compat:hash)
  (last-layout-hash -1 :type fixnum)
  ;; The size and scale of the window of the last presented frame: the same description in
  ;; another window is not the same frame.
  (last-width -1f0 :type single-float)
  (last-height -1f0 :type single-float)
  (last-scale -1f0 :type single-float)
  (last-paint-hash -1 :type fixnum)
  (last-list (core:make-display-list :capacity 1024))
  ;; The places of the boxes of the last presented frame, in order: x, y, w, h each.
  (saved-geometry (make-array 0 :element-type 'single-float)
   :type (simple-array single-float (*))))

;;; --- boxes ---

(defun next-box (ui)
  (let ((boxes (ui-boxes ui))
        (count (ui-count ui)))
    (when (>= count (length boxes))
      (let ((bigger (make-array (* 2 (length boxes)) :initial-element nil)))
        (replace bigger boxes)
        (setf (ui-boxes ui) bigger
              boxes bigger)))
    (incf (ui-count ui))
    (or (svref boxes count)
        (setf (svref boxes count) (box:make-box)))))

(define-condition duplicate-id (error)
  ((id :initarg :id :reader duplicate-id-id)
   (kinds :initarg :kinds :reader duplicate-id-kinds)
   (container :initarg :container :reader duplicate-id-container)
   ;; True if one of the two has no id and is known by its place.
   (by-place :initarg :by-place :reader duplicate-id-by-place))
  (:report (lambda (condition stream)
             (destructuring-bind (first second) (duplicate-id-kinds condition)
               (cond ((null (duplicate-id-container condition))
                      (format stream "A screen is described by one thing, and this is a ~(~a~) and a ~(~a~) ~
                                      at the top. Put them in a container, such as (column () ...)."
                              first second))
                     ((not (duplicate-id-by-place condition))
                      (format stream "Two things inside ~a have the id ~s: a ~(~a~) and a ~(~a~). An id names ~
                                      one thing from frame to frame (its caret, its scroll and the keyboard ~
                                      stay with it), so each needs its own. In a loop over data, use something ~
                                      that belongs to each item, such as (task-id task)."
                              (duplicate-id-container condition) (duplicate-id-id condition) first second))
                     (t
                      (format stream "Two things inside ~a are the same to the ui: a ~(~a~) and a ~(~a~). ~
                                      A number used as an id (here ~s) can be the same as the place of a thing ~
                                      with no id among its container's children; give each a name that is not ~
                                      a number."
                              (duplicate-id-container condition) first second (duplicate-id-id condition)))))))
  (:documentation "Two boxes of one build that the ui could not tell apart: the same id inside the
same container (or an id that is a number and the place of a box that has none)."))

(declaim (inline claim-key))
(defun claim-key (ui key)
  "Record KEY as the key of a box of this build. True if an earlier box of this build has it."
  (declare (type fixnum key) (optimize speed (safety 0)))
  (let* ((stamp (ui-build-stamp ui))
         (keys (ui-seen-keys ui))
         (stamps (ui-seen-stamps ui))
         (mask (1- (length keys)))
         (index (logand key mask)))
    (declare (type fixnum stamp mask index))
    (loop
      (cond ((/= (aref stamps index) stamp)
             (setf (aref keys index) key
                   (aref stamps index) stamp)
             (return nil))
            ((= (aref keys index) key)
             (return t)))
      (setf index (logand (1+ index) mask)))))

(defun grow-seen-keys (ui)
  "Make the table of keys seen this build bigger, and put in it the keys of the boxes so far (all
but the last, which is being opened)."
  (let ((size 256)
        (count (ui-count ui)))
    (loop :while (< size (* 4 count)) :do (setf size (* 2 size)))
    (setf (ui-seen-keys ui) (make-array size :element-type 'fixnum :initial-element 0)
          (ui-seen-stamps ui) (make-array size :element-type 'fixnum :initial-element -1))
    (let ((boxes (ui-boxes ui)))
      (dotimes (index (1- count))
        (claim-key ui (box:box-key (svref boxes index)))))))

(defun refuse-duplicate (ui kind id parent key)
  "Signal that the box being opened, of KIND with ID inside PARENT, has the key of an earlier box."
  (let* ((boxes (ui-boxes ui))
         (earlier (loop :for index :below (1- (ui-count ui))
                        :for box = (svref boxes index)
                        :when (= (box:box-key box) key) :return box)))
    (error 'duplicate-id
           :id (or id (and earlier (box:box-id earlier)))
           :by-place (or (null id) (null earlier) (null (box:box-id earlier)))
           :kinds (list (if earlier (box:box-kind earlier) :box) kind)
           :container (and parent
                           (format nil "the ~(~a~)~@[ ~s~]" (box:box-kind parent) (box:box-id parent))))))

(defvar *drawing-view* nil
  "The name of the view being drawn (DEFINE-VIEW), which each box opened notes, or NIL.")

(defun open-box (ui kind &key id labelled-by tooltip rooted-at)
  "Start a box of KIND inside the one that is open. Its key is made from its parent's and
its ID (or, with none, its place among its parent's children), so it is the same from one
frame to the next as long as it is described in the same place. With ROOTED-AT, a key, it is made
from that key in place of its parent's: the box, and what is in it, keep their keys (and so their
state) wherever in that key's box they are described, as a pane of a dock moved to another group. Two boxes of one build with
the same key are an error (DUPLICATE-ID): the ui could not tell them apart."
  (let* ((box (box:reset-box (next-box ui) kind))
         (parent (ui-parent ui)))
    (setf (box:box-id box) id
          (box:box-labelled-by box) labelled-by
          (box:box-tooltip box) tooltip
          (box:box-view box) *drawing-view*
          (box:box-parent box) parent)
    (let ((key (hash:mix (cond (rooted-at (hash:mix rooted-at (hash:hash-of :rooted)))
                               (parent (box:box-key parent))
                               (t hash:+seed+))
                         (if id
                             (hash:hash-of id)
                             (hash:mix (hash:hash-of :positional)
                                       (if parent (fill-pointer (box:box-children parent)) 0))))))
      (setf (box:box-key box) (if (zerop key) 1 key)))
    (when (> (* 2 (ui-count ui)) (length (ui-seen-keys ui)))
      (grow-seen-keys ui))
    (when (claim-key ui (box:box-key box))
      (refuse-duplicate ui kind id parent (box:box-key box)))
    (cond (parent (vector-push-extend box (box:box-children parent)))
          ;; A second thing at the top would take the first one's place, and the first would not
          ;; be seen, whatever their ids.
          ((ui-root ui)
           (error 'duplicate-id :id id :kinds (list (box:box-kind (ui-root ui)) kind) :container nil
                                :by-place nil))
          (t (setf (ui-root ui) box)))
    (setf (ui-parent ui) box)
    box))

(defun close-box (ui)
  (setf (ui-parent ui) (box:box-parent (ui-parent ui))))

;;; --- boxes that float above the screen ---
;;;
;;; A menu, a tooltip or a dialog is described by the widget that has it, wherever that widget is,
;;; and shows above everything else. Its box is the root of a tree of its own (a float): it has no
;;; parent and is in no container, it is laid out after the screen against the window and put by
;;; the thing it belongs to (its anchor), and it is drawn and found by the pointer after the screen,
;;; and so on top. Its key comes from its owner's (the widget's) key, so that a dropdown in every row
;;; of a list has a menu of its own.

(defstruct (float-spec (:constructor make-float-spec
                           (&key anchor (placement :below) (x 0f0) (y 0f0) (min-width 0f0) modal
                                 tool)))
  "Where a float goes. PLACEMENT is :below (or above, if there is no room below) or :right of the box
ANCHOR, :over it (where it is, and its size), :above its top left (or under it, if there is no room
above), :at the point X, Y of the window, :center of the window, or :fill the window. MIN-WIDTH is
the least it is as wide. A MODAL float is one the keyboard stays in. A TOOL float is the library's (the
inspector's outlines), not the app's: it is not in the semantic tree."
  (anchor nil)
  (placement :below :type keyword)
  (x 0f0 :type single-float)
  (y 0f0 :type single-float)
  (min-width 0f0 :type single-float)
  (modal nil)
  (tool nil))

(defun open-float (ui kind owner id spec)
  "Start a float of KIND belonging to the box with the key OWNER, called ID among that box's floats
and placed as SPEC says. What is described until CLOSE-FLOAT is inside it. Returns the box and the
box that was open, which CLOSE-FLOAT is given back."
  (let ((box (box:reset-box (next-box ui) kind))
        (open (ui-parent ui)))
    ;; What closes when it is pressed outside of closes on back too.
    (when (and (member kind '(:catcher :scrim)) (ui-context ui))
      (setf (core:context-takes-back-p (ui-context ui)) t))
    (setf (box:box-id box) id
          (box:box-data box) spec
          (box:box-inert box) (plusp (ui-inert ui))
          (box:box-key box) (let ((key (hash:mix (hash:mix owner (hash:hash-of :float)) (hash:hash-of id))))
                              (if (zerop key) 1 key)))
    (when (> (* 2 (ui-count ui)) (length (ui-seen-keys ui)))
      (grow-seen-keys ui))
    (when (claim-key ui (box:box-key box))
      (refuse-duplicate ui kind id nil (box:box-key box)))
    (vector-push-extend box (ui-floats ui))
    (setf (ui-parent ui) box)
    (values box open)))

(defun close-float (ui open)
  "End the float that OPEN-FLOAT started; OPEN is the box that was open then."
  (setf (ui-parent ui) open))

(defun begin-build (ui context)
  "Get UI ready for the interface to be described: no boxes yet. Nothing takes text input until
something described says so (an editable text with the keyboard, a canvas that paints a caret)."
  (when context
    (setf (core:context-text-input-p context) nil
          (core:context-input-traits context) nil
          (core:context-takes-back-p context) nil)
    ;; Kept through the builds of one frame: a pane says it in the build that draws its app.
    (when (<= (core:context-build-number context) 1)
      (setf (core:context-text-input-moved context) nil)))
  (setf (ui-context ui) context
        (ui-count ui) 0
        (ui-build-stamp ui) (1+ (ui-build-stamp ui))
        (ui-parent ui) nil
        (ui-root ui) nil
        (fill-pointer (ui-floats ui)) 0
        (ui-consumed ui) nil
        ;; A surface whose body failed has put its input back (it unwinds), and is closed.
        (ui-inert ui) 0
        (fill-pointer (ui-menus ui)) 0
        (ui-cursor ui) :arrow
        (ui-frame-layout-hash ui) hash:+seed+
        (ui-frame-paint-hash ui) hash:+seed+))

;;; --- what the inspector asks of the window ---
;;;
;;; The inspector, in a window of its own, asks the app's window to pick a widget and to outline it
;;; (see inspection.lisp). It is here because the pointer's events must know that it picks: the
;;; outline follows the pointer from one thing to the next, which a window draws only when asked.

(defstruct (inspection (:constructor make-inspection (theme)))
  ;; True while the next press on the app picks.
  (picking nil)
  ;; The key of the box picked, or 0.
  (picked 0 :type fixnum)
  ;; The theme the outlines are drawn in (the inspector's).
  (theme nil)
  ;; Where the box under the pointer is while picking, and where the picked one is, in the window,
  ;; as lists of x, y, width and height, or NIL.
  (hover nil)
  (shown nil))

;;; --- what arrives ---

(defun picking-p (ui)
  "True while the inspector picks in UI's window: then the outline under the pointer moves with it,
and every move of the pointer wants a frame."
  (let ((inspection (ui-inspection ui)))
    (and inspection (inspection-picking inspection))))

(defun enqueue-event (ui event)
  "Note that EVENT arrived. Returns true if a frame is wanted for it: the pointer moving
over nothing in particular is not, and everything that a widget could use is."
  (typecase event
    (core:pointer-event
     (let ((x (float (core:pointer-event-x event) 1f0))
           (y (float (core:pointer-event-y event) 1f0)))
       (ecase (core:pointer-event-kind event)
         ((:move :enter)
          (let ((hot-before (compute-hot-at ui x y)))
            ;; The position is a level and not an event, so it is kept as it is, but a move
            ;; that changes what is hot, or is over a box that wants moves or while
            ;; something is held, is wanted.
            (enqueue ui event)
            (or (/= hot-before (ui-hot ui))
                (/= (ui-active ui) 0)
                (moves-at-p ui x y)
                (picking-p ui))))
         (:leave
          (enqueue ui event)
          (or (/= (ui-hot ui) 0)
              (picking-p ui)))
         ((:down :up)
          (enqueue ui event)
          t))))
    (core:wheel-event
     (enqueue ui event)
     (/= (compute-hot-at ui (float (core:wheel-event-x event) 1f0)
                         (float (core:wheel-event-y event) 1f0))
         0))
    (core:key-event
     (when (eq (core:key-event-kind event) :down)
       (enqueue ui event)
       t))
    ((or core:text-input-event core:composition-event core:edit-event core:menu-event)
     (enqueue ui event)
     t)
    (core:touch-event
     (enqueue ui event)
     ;; A finger that moves is wanted while it is the pointer, or a canvas follows it.
     (or (not (eq (core:touch-event-kind event) :moved))
         (let ((id (core:touch-event-id event))
               (finger (ui-finger ui)))
           (or (null finger) (eql id (finger-id finger))
               (and (assoc id (ui-canvas-fingers ui)) t)))))
    (core:back-gesture-event
     (enqueue ui event)
     t)
    (core:lifecycle-event
     (eq (core:lifecycle-event-state event) :foreground))
    (t nil)))

(defun enqueue (ui event)
  (setf (ui-queue ui) (nconc (ui-queue ui) (list event))))

(defun inside-p (hit x y)
  (and (<= (hit-x hit) x) (< x (+ (hit-x hit) (hit-w hit)))
       (<= (hit-y hit) y) (< y (+ (hit-y hit) (hit-h hit)))))

(defun hit-at (ui x y)
  "The topmost hit of the last presented frame that X, Y is in, or NIL."
  (let ((hits (ui-hits ui)))
    (loop :for i :from (1- (ui-hit-count ui)) :downto 0
          :do (let ((hit (aref hits i)))
                (when (inside-p hit x y)
                  (return-from hit-at hit))))
    nil))

(defun reach-hit (ui x y exact)
  "A finger is wider than a point. The hit that X, Y reaches though it is not in it: of those smaller
than a finger's target whose target, grown round them, holds the point, the nearest. EXACT is the hit
the point is in, or NIL: one it reaches is taken only in the same layer."
  (let ((hits (ui-hits ui))
        (target (ui-touch-target ui))
        (nearest nil)
        (distance 0f0))
    (loop :for i :from (1- (ui-hit-count ui)) :downto 0
          :do (let ((hit (aref hits i)))
                (when (and (hit-reaches hit)
                           (plusp (hit-w hit)) (plusp (hit-h hit))
                           (or (null exact) (= (hit-layer hit) (hit-layer exact))))
                  (let ((grow-x (max 0f0 (/ (- target (hit-w hit)) 2f0)))
                        (grow-y (max 0f0 (/ (- target (hit-h hit)) 2f0))))
                    (when (and (<= (- (hit-x hit) grow-x) x) (< x (+ (hit-x hit) (hit-w hit) grow-x))
                               (<= (- (hit-y hit) grow-y) y) (< y (+ (hit-y hit) (hit-h hit) grow-y)))
                      (let ((away (+ (max 0f0 (- (hit-x hit) x) (- x (hit-x hit) (hit-w hit)))
                                     (max 0f0 (- (hit-y hit) y) (- y (hit-y hit) (hit-h hit))))))
                        (when (or (null nearest) (< away distance))
                          (setf nearest hit
                                distance away))))))))
    nearest))

(defun compute-hot-at (ui x y)
  "The key of the topmost box of the last presented frame that takes the pointer at X, Y, or
0. For a finger, a control near it is taken where it is in nothing but a container. Does not change
anything."
  (let ((hit (hit-at ui x y)))
    (when (and (ui-touch-p ui) (or (null hit) (not (hit-reaches hit))))
      (setf hit (or (reach-hit ui x y hit) hit)))
    (if hit (hit-key hit) 0)))

(defun moves-at-p (ui x y)
  (let ((hits (ui-hits ui)))
    (loop :for i :from (1- (ui-hit-count ui)) :downto 0
          :do (let ((hit (aref hits i)))
                (when (inside-p hit x y)
                  (return-from moves-at-p (hit-moves hit)))))
    nil))

(defun compute-hot (ui)
  (setf (ui-hot ui) (compute-hot-at ui (ui-pointer-x ui) (ui-pointer-y ui))))

(defun moves-pointer-p (event)
  "True if EVENT says the pointer is somewhere: a move, its coming or going, or the wheel."
  (typecase event
    (core:pointer-event (member (core:pointer-event-kind event) '(:move :enter :leave)))
    (core:wheel-event t)))

;;; Tab moves the keyboard with nothing held, or Shift alone. With anything else it is a key like any
;;; other, which the app may hear: Option-Tab is what window switchers use on a Mac, and Control-Tab
;;; is what programs use to go between their tabs.

(defun focus-key-p (event)
  "True if the key EVENT is one that moves the keyboard: Tab or Shift-Tab."
  (and (eql (core:key-event-logical-key event) #\Tab)
       (core:plain-modifiers-p (core:key-event-modifiers event))))

;;; --- a finger ---
;;;
;;; The first finger down is the pointer: it presses, drags and releases as a mouse's primary button
;;; does, so that every widget answers to it. Three things differ. A finger that lifts leaves nothing
;;; hovered. A finger that is taken away (:CANCELLED) releases nothing. And where what is under it can
;;; be scrolled, the press waits: a finger that goes on up or down scrolls, and no widget is pressed;
;;; one that lifts, rests or goes sideways presses. Other fingers are for canvases that ask for them.

(defgeneric drag-scrolls (state dy)
  (:documentation "What a finger that goes DY points down the screen can do to the widget whose state
is STATE: :CAN if it can scroll that way, :END if it scrolls but is at that end, or NIL if it does not
scroll; :FIRST if it can and goes before anything inside it. With DY zero, what it can do either
way, or NIL.")
  (:method (state dy)
    (declare (ignore state dy))
    nil))

(defgeneric drag-moving-p (state)
  (:documentation "True while STATE's scrolling goes on by itself: a finger put on it stops it.")
  (:method (state)
    (declare (ignore state))
    nil))

(defgeneric drag-wheel-lines (state dy)
  (:documentation "For what scrolls by the wheel only: the wheel's lines that a finger's DY points
are. NIL for what follows the finger itself (TAKE-DRAG-DELTA).")
  (:method (state dy)
    (declare (ignore state dy))
    nil))

(defun scroll-under (ui x y dy)
  "The key of what scrolls at X, Y for a finger going DY down the screen: what says it goes first,
else the innermost that can go that way, else the innermost that scrolls at all, else 0."
  (let ((hits (ui-hits ui))
        (layer nil)
        (can 0)
        (at-end 0))
    (loop :for i :from (1- (ui-hit-count ui)) :downto 0
          :do (let ((hit (aref hits i)))
                (when (inside-p hit x y)
                  (unless layer (setf layer (hit-layer hit)))
                  (when (= (hit-layer hit) layer)
                    (let ((state (gethash (hit-key hit) (ui-states ui))))
                      (when state
                        (case (drag-scrolls state dy)
                          ;; What says it goes before whatever is inside it.
                          (:first (return-from scroll-under (hit-key hit)))
                          (:can (when (zerop can) (setf can (hit-key hit))))
                          (:end (when (zerop at-end) (setf at-end (hit-key hit)))))))))))
    (if (zerop can) at-end can)))

(defun moving-under (ui x y)
  "The key of what at X, Y is scrolling by itself, or 0."
  (let ((key (scroll-under ui x y 0f0)))
    (if (and (/= key 0) (drag-moving-p (gethash key (ui-states ui))))
        key
        0)))

(defgeneric back-swipes-p (state)
  (:documentation "True if a finger that comes from the left edge over the widget whose state is
STATE goes back with it.")
  (:method (state)
    (declare (ignore state))
    nil))

(defconstant +edge-reach+ 28f0 "How near the left edge a finger that goes back begins.")

(defun back-swipe-under (ui x y)
  "The key of what goes back for a finger that began at X, Y, the left edge, or 0."
  (let ((hits (ui-hits ui))
        (layer nil))
    (loop :for i :from (1- (ui-hit-count ui)) :downto 0
          :do (let ((hit (aref hits i)))
                (when (inside-p hit x y)
                  (unless layer (setf layer (hit-layer hit)))
                  (when (= (hit-layer hit) layer)
                    (let ((state (gethash (hit-key hit) (ui-states ui))))
                      (when (and state (back-swipes-p state))
                        (return-from back-swipe-under (hit-key hit))))))))
    0))

(defgeneric holds-press-p (state)
  (:documentation "True if a finger held still over the widget whose state is STATE is a secondary
press there, as a context menu's area takes one.")
  (:method (state)
    (declare (ignore state))
    nil))

(defun holder-under (ui x y)
  "The key of the innermost thing under X, Y that takes a long press, or 0."
  (let ((hits (ui-hits ui))
        (layer nil))
    (loop :for i :from (1- (ui-hit-count ui)) :downto 0
          :do (let ((hit (aref hits i)))
                (when (inside-p hit x y)
                  (unless layer (setf layer (hit-layer hit)))
                  (when (= (hit-layer hit) layer)
                    (let ((state (gethash (hit-key hit) (ui-states ui))))
                      (when (and state (holds-press-p state))
                        (return-from holder-under (hit-key hit))))))))
    0))

(defun keeps-drag-at-p (ui x y)
  "True if what is at X, Y takes every drag that begins on it: a canvas, a splitter."
  (let ((hit (hit-at ui x y)))
    (and hit (hit-keeps-drag hit))))

(defun finger-press (ui finger)
  "The press that FINGER makes, now that it is one."
  (setf (finger-phase finger) :pressed
        (ui-down ui) t
        (ui-pressed ui) t
        (ui-click-count ui) (ui-taps ui)
        (ui-press-modifiers ui) 0))

(defun claim-drag (ui finger key y)
  "FINGER, at Y, scrolls the widget KEY from here on: whatever it pressed is let go of, and is not
clicked."
  (setf (finger-phase finger) :claimed
        (finger-decided finger) t
        (finger-last-y finger) y
        (ui-drag-claim ui) key
        (ui-drag-delta ui) 0f0
        (ui-drag-release ui) nil
        (ui-active ui) 0
        (ui-pressed ui) nil
        (ui-drag ui) nil))

(defun note-sample (finger y ns)
  (let ((samples (cons (cons ns y) (finger-samples finger))))
    (when (nthcdr 8 samples)
      (setf (cdr (nthcdr 7 samples)) nil))
    (setf (finger-samples finger) samples)))

(defun finger-speed (finger ns)
  "How fast FINGER, lifted at NS, was going down the screen, in points a second: from where it was in
the tenth of a second before, and nothing if it had come to rest."
  (let ((samples (finger-samples finger)))
    (if (or (null samples) (> (- ns (car (first samples))) 40000000))
        0f0
        (let* ((newest (first samples))
               (oldest newest))
          (dolist (sample (rest samples))
            (when (<= (- ns (car sample)) 100000000)
              (setf oldest sample)))
          (if (= (car newest) (car oldest))
              0f0
              (float (/ (* (- (cdr newest) (cdr oldest)) 1d9) (- (car newest) (car oldest))) 1f0))))))

(defun note-canvas-finger (ui event x y)
  "Keep what EVENT, a finger's, is to a canvas it began on, for the canvas to read."
  (let* ((id (core:touch-event-id event))
         (kind (core:touch-event-kind event))
         (mine (assoc id (ui-canvas-fingers ui))))
    (when (eq kind :began)
      (let ((hit (hit-at ui x y)))
        (when (and hit (hit-keeps-drag hit))
          (when mine
            (setf (ui-canvas-fingers ui) (delete mine (ui-canvas-fingers ui))))
          (setf mine (cons id (hit-key hit)))
          (push mine (ui-canvas-fingers ui)))))
    (when mine
      (setf (ui-touches ui) (nconc (ui-touches ui) (list (list (cdr mine) id kind x y))))
      (when (member kind '(:ended :cancelled))
        (setf (ui-canvas-fingers ui) (delete mine (ui-canvas-fingers ui)))))))

(defun take-touch (ui event changed-button)
  "Take EVENT, a finger's, into the input of this frame. CHANGED-BUTTON is true if the primary button
has changed in it already. Two values: :WAIT if the event is for the next frame, and whether the
button has changed now."
  (let* ((id (core:touch-event-id event))
         (kind (core:touch-event-kind event))
         (x (float (core:touch-event-x event) 1f0))
         (y (float (core:touch-event-y event) 1f0))
         (ns (core:event-timestamp event))
         (finger (ui-finger ui))
         (mine (and finger (eql id (finger-id finger)))))
    (flet ((here ()
             (setf (ui-pointer-x ui) x (ui-pointer-y ui) y)))
      (ecase kind
        (:began
         (cond
           ((and finger (not mine))
            (note-canvas-finger ui event x y))
           (changed-button (return-from take-touch (values :wait changed-button)))
           (t
            (note-canvas-finger ui event x y)
            (let ((finger (make-finger id x y ns)))
              (here)
              (setf (ui-finger ui) finger
                    (ui-lifted ui) nil
                    (ui-touch-p ui) (not (eq (core:touch-event-pointer-kind event) :mouse))
                    (ui-taps ui) (if (and (< (- ns (ui-tap-ns ui)) +multi-tap-ns+)
                                          (< (abs (- x (ui-tap-x ui))) +multi-tap-slop+)
                                          (< (abs (- y (ui-tap-y ui))) +multi-tap-slop+))
                                     (1+ (ui-taps ui))
                                     1)
                    changed-button t)
              (let ((moving (moving-under ui x y)))
                (cond ((/= moving 0)
                       ;; A finger put on what is still flinging stops it and clicks nothing.
                       (setf (ui-down ui) t)
                       (claim-drag ui finger moving y)
                       (note-sample finger y ns))
                      (t
                       (when (ui-touch-p ui)
                         (setf (finger-holds finger) (holder-under ui x y)))
                       (cond
                         ((and (ui-touch-p ui)
                            (not (keeps-drag-at-p ui x y))
                            (/= (scroll-under ui x y 0f0) 0))
                          (note-sample finger y ns))
                         (t (finger-press ui finger)
                            (note-sample finger y ns))))))))))
        (:moved
         (cond
           ((not mine) (note-canvas-finger ui event x y))
           ;; The widget sees the press before the finger goes on from it.
           ((ui-pressed ui) (return-from take-touch (values :wait changed-button)))
           (t
            (let* ((dx (- x (finger-start-x finger)))
                   (dy (- y (finger-start-y finger)))
                   (beyond (> (+ (* dx dx) (* dy dy)) (* +touch-slop+ +touch-slop+))))
              (when (and beyond (not (finger-decided finger))
                         ;; From the left edge of an iPhone and going right: back.
                         (ui-touch-p ui) (ui-context ui)
                         (eq (core:context-scroll-physics (ui-context ui)) :ios)
                         (< (finger-start-x finger) +edge-reach+)
                         (> dx (abs dy)))
                (let ((key (back-swipe-under ui (finger-start-x finger) (finger-start-y finger))))
                  (when (/= key 0)
                    (claim-drag ui finger key x)
                    (setf (finger-across finger) t
                          (finger-samples finger) '()))))
              (when (and beyond (not (finger-decided finger)))
                (setf (finger-decided finger) t)
                (let ((key (if (and (ui-touch-p ui)
                                    (>= (abs dy) (abs dx))
                                    (not (keeps-drag-at-p ui (finger-start-x finger)
                                                          (finger-start-y finger))))
                               (scroll-under ui (finger-start-x finger) (finger-start-y finger) dy)
                               0)))
                  (cond ((/= key 0)
                         (claim-drag ui finger key y))
                        ((eq (finger-phase finger) :pending)
                         ;; It goes sideways, or nothing scrolls its way: it presses where it began,
                         ;; and goes on from there in the next frame.
                         (setf (ui-pointer-x ui) (finger-start-x finger)
                               (ui-pointer-y ui) (finger-start-y finger))
                         (finger-press ui finger)
                         (return-from take-touch (values :wait t))))))
              (note-canvas-finger ui event x y)
              (note-sample finger (if (finger-across finger) x y) ns)
              (here)
              (case (finger-phase finger)
                (:claimed
                 (let ((at (if (finger-across finger) x y)))
                   (incf (ui-drag-delta ui) (- at (finger-last-y finger)))
                   (setf (finger-last-y finger) at)))
                (:pressed (setf (ui-moved ui) t)))))))
        (:ended
         (cond
           ((not mine) (note-canvas-finger ui event x y))
           ;; A tap: the press in this frame, and the release in the next.
           ((eq (finger-phase finger) :pending)
            (here)
            (finger-press ui finger)
            (return-from take-touch (values :wait t)))
           (changed-button (return-from take-touch (values :wait changed-button)))
           (t
            (note-canvas-finger ui event x y)
            (here)
            (setf (ui-down ui) nil
                  changed-button t)
            (if (eq (finger-phase finger) :claimed)
                (setf (ui-drag-release ui) (finger-speed finger ns)
                      (ui-tap-ns ui) 0)
                (setf (ui-released ui) t
                      (ui-tap-ns ui) (if (finger-decided finger) 0 ns)
                      (ui-tap-x ui) x
                      (ui-tap-y ui) y))
            (setf (ui-finger ui) nil
                  (ui-lifted ui) (ui-touch-p ui)))))
        (:cancelled
         (note-canvas-finger ui event x y)
         (when mine
           (when (eq (finger-phase finger) :claimed)
             (setf (ui-drag-release ui) 0f0))
           (setf (ui-active ui) 0
                 (ui-down ui) nil
                 (ui-pressed ui) nil
                 (ui-released ui) nil
                 (ui-drag ui) nil
                 (ui-finger ui) nil
                 (ui-tap-ns ui) 0
                 (ui-pointer-x ui) +nowhere+
                 (ui-pointer-y ui) +nowhere+
                 changed-button t)))))
    (values nil changed-button)))

(defun finger-wait (ui)
  "A finger whose press waits presses once it has rested long enough, and one held still longer over
what takes a long press is a secondary press there; until then, ask for the frames that will see to
it."
  (let ((finger (ui-finger ui)))
    (when finger
      (let ((held (- (core:now-ns) (finger-start-ns finger)))
            (waits nil))
        (when (and (eq (finger-phase finger) :pending) (not (ui-pressed ui)))
          (if (>= held +press-delay-ns+)
              (finger-press ui finger)
              (setf waits t)))
        (when (and (plusp (finger-holds finger))
                   (not (finger-decided finger))
                   (not (eq (finger-phase finger) :claimed)))
          (cond ((< held +long-press-ns+) (setf waits t))
                ;; The press it made is taken back first, so that lifting it clicks nothing.
                (t (setf (finger-phase finger) :claimed
                         (finger-decided finger) t
                         (ui-active ui) 0
                         (ui-down ui) nil
                         (ui-pressed ui) nil
                         (ui-pointer-x ui) (finger-start-x finger)
                         (ui-pointer-y ui) (finger-start-y finger)
                         (ui-secondary-pressed ui) t
                         (ui-press-modifiers ui) 0)
                   (when (ui-context ui)
                     (core:context-haptic (ui-context ui) :medium)))))
        (when (and waits (ui-context ui))
          (core:request-frame (ui-context ui)))))))

(defun finger-hot (ui)
  "What the finger makes hot: nothing while its press waits or it scrolls a container (one that scrolls
by the wheel takes it, to be wheeled), else what COMPUTE-HOT found."
  (let ((finger (ui-finger ui))
        (claim (ui-drag-claim ui)))
    (cond ((/= claim 0)
           (let ((lines (drag-wheel-lines (gethash claim (ui-states ui)) (ui-drag-delta ui))))
             (cond (lines
                    (incf (ui-wheel-dy ui) lines)
                    (setf (ui-drag-delta ui) 0f0
                          (ui-hot ui) claim))
                   (t (setf (ui-hot ui) 0)))))
          ((and finger (eq (finger-phase finger) :pending))
           (setf (ui-hot ui) 0)))))

(defun take-drag-delta (ui key)
  "The points down the screen that the finger scrolling KEY has gone since last asked, or NIL if no
finger scrolls it."
  (when (= (ui-drag-claim ui) key)
    (prog1 (ui-drag-delta ui)
      (setf (ui-drag-delta ui) 0f0))))

(defun take-drag-release (ui key)
  "If the finger that scrolled KEY lifted in this frame, how fast it was going down the screen (0 if
it was taken away), once; else NIL."
  (when (and (= (ui-drag-claim ui) key) (ui-drag-release ui))
    (prog1 (ui-drag-release ui)
      (setf (ui-drag-release ui) nil
            (ui-drag-claim ui) 0))))

;;; --- a frame's input ---

(defun press-event-p (event)
  "True for a button or a finger going down."
  (typecase event
    (core:pointer-event (eq (core:pointer-event-kind event) :down))
    (core:touch-event (eq (core:touch-event-kind event) :began))))

(defun begin-frame-input (ui)
  "Turn the events that have arrived into the input of this frame: where the pointer is, an
edge for a button that went down or up, the keys, the wheel. At most one change of the
primary button or press of another is taken a frame, nothing that moves the pointer after it,
so that the frame finds the pointer where the button changed, a Tab that moves the keyboard only
when no key was taken before it, and a press only when no key or text was, so that what happened
first is seen first; the rest wait for the next frame. Returns true if some were left."
  (let ((changed-button nil)
        (queue (ui-queue ui)))
    (setf (ui-pressed ui) nil
          (ui-released ui) nil
          (ui-secondary-pressed ui) nil
          (ui-moved ui) nil)
    (loop
      (when (null queue) (return))
      (let ((event (first queue)))
        ;; A press takes the keyboard from a field, which has first to take what was typed in it.
        (when (and (ui-inputs ui) (press-event-p event))
          (return))
        (when (and (or changed-button (ui-secondary-pressed ui))
                   (moves-pointer-p event))
          (return))
        (typecase event
          (core:pointer-event
           (setf (ui-touch-p ui) nil)
           (let ((x (float (core:pointer-event-x event) 1f0))
                 (y (float (core:pointer-event-y event) 1f0)))
             (ecase (core:pointer-event-kind event)
               ((:move :enter)
                (setf (ui-pointer-x ui) x (ui-pointer-y ui) y (ui-moved ui) t))
               (:leave
                (setf (ui-pointer-x ui) +nowhere+ (ui-pointer-y ui) +nowhere+ (ui-moved ui) t))
               (:down
                ;; A press of the primary button with Control down is a secondary press, as a Mac
                ;; takes it (+MODIFIER-SECONDARY-PRESS+; elsewhere it is a press). (Its release, with
                ;; no press of the primary before it, does nothing.)
                (cond ((or changed-button (ui-secondary-pressed ui)) (return))
                      ((or (not (eql (core:pointer-event-button event) 0))
                           (core:modifier-down-p (core:pointer-event-modifiers event)
                                                 core:+modifier-secondary-press+))
                       (setf (ui-pointer-x ui) x (ui-pointer-y ui) y
                             (ui-secondary-pressed ui) t
                             (ui-press-modifiers ui) (core:pointer-event-modifiers event)))
                      (t (setf (ui-pointer-x ui) x (ui-pointer-y ui) y
                               (ui-down ui) t (ui-pressed ui) t changed-button t
                               (ui-click-count ui) (max 1 (core:pointer-event-click-count event))
                               (ui-press-modifiers ui) (core:pointer-event-modifiers event)))))
               (:up
                (cond ((not (eql (core:pointer-event-button event) 0)))
                      ((or changed-button (ui-secondary-pressed ui)) (return))
                      (t (setf (ui-pointer-x ui) x (ui-pointer-y ui) y
                               (ui-down ui) nil (ui-released ui) t changed-button t)))))))
          (core:wheel-event
           ;; A wheel acts where the pointer is, which it says.
           (setf (ui-pointer-x ui) (float (core:wheel-event-x event) 1f0)
                 (ui-pointer-y ui) (float (core:wheel-event-y event) 1f0))
           (multiple-value-bind (dx dy) (core:lock-wheel (ui-wheel-lock ui) event)
             (incf (ui-wheel-dx ui) (float dx 1f0))
             (incf (ui-wheel-dy ui) (float dy 1f0))))
          (core:key-event
           (when (and (focus-key-p event) (ui-keys ui))
             (return))
           (if (focus-key-p event)
               (setf (ui-tab-pending ui) (if (core:modifier-down-p (core:key-event-modifiers event)
                                                                   core:+modifier-shift+)
                                             :backward
                                             :forward))
               (setf (ui-keys ui) (nconc (ui-keys ui) (list event))
                     (ui-inputs ui) (nconc (ui-inputs ui) (list event)))))
          ((or core:text-input-event core:composition-event core:edit-event)
           (setf (ui-inputs ui) (nconc (ui-inputs ui) (list event))))
          (core:menu-event
           (setf (ui-menu-chosen ui) (cons (core:menu-event-menu event) (core:menu-event-item event))))
          (core:touch-event
           (multiple-value-bind (wait changed) (take-touch ui event changed-button)
             (setf changed-button changed)
             (when wait (return))))
          (core:back-gesture-event
           (setf (ui-back ui) event)
           ;; A back that goes through is an Escape to what floats, which takes it as it takes the key.
           (when (eq (core:back-gesture-event-phase event) :committed)
             (let ((escape (core:make-key-event :timestamp (core:event-timestamp event) :kind :down
                                                :physical-key 0 :logical-key #\Escape :modifiers 0)))
               (setf (ui-back-key ui) escape
                     (ui-keys ui) (nconc (ui-keys ui) (list escape))
                     (ui-inputs ui) (nconc (ui-inputs ui) (list escape))))))))
      (pop queue))
    (setf (ui-queue ui) queue)
    (finger-wait ui)
    (let ((before (ui-hot ui)))
      (compute-hot ui)
      (finger-hot ui)
      (unless (= before (ui-hot ui))
        (setf (ui-hot-since ui) (core:now-ns)
              (ui-tooltip-dismissed ui) nil)))
    (when (or (ui-pressed ui) (ui-secondary-pressed ui) (ui-keys ui))
      (setf (ui-tooltip-dismissed ui) t))
    ;; A press takes the keyboard from what a press gave it to; a widget that wants it gives
    ;; it back as it takes the press.
    ;; A drag that is moving is let go of by the release, which is for the drop and not for a widget:
    ;; whatever is under the pointer, described before or after the source, takes it this frame.
    (let ((drag (ui-drag ui)))
      (when (and drag (drag-moving drag) (ui-released ui))
        (setf (drag-dropping drag) t
              (ui-released ui) nil
              (ui-active ui) 0)))
    (when (and (ui-pressed ui) (ui-click-focused ui))
      (setf (ui-focus ui) 0
            (ui-click-focused ui) nil))
    (and queue t)))

(defun end-frame-input (ui)
  "Drop what the frame's input held that no widget took."
  (setf (ui-pressed ui) nil
        (ui-released ui) nil
        (ui-secondary-pressed ui) nil
        (ui-moved ui) nil
        (ui-keys ui) '()
        (ui-inputs ui) '()
        (ui-menu-chosen ui) nil
        ;; A drop that nothing took is over.
        (ui-drag ui) (let ((drag (ui-drag ui))) (and drag (not (drag-dropping drag)) drag))
        (ui-wheel-dx ui) 0f0
        (ui-wheel-dy ui) 0f0
        (ui-touches ui) '()
        (ui-back ui) nil
        (ui-back-key ui) nil)
  ;; A claim that what scrolled did not take up (it is described no more) is over.
  (when (ui-drag-release ui)
    (setf (ui-drag-release ui) nil
          (ui-drag-claim ui) 0))
  ;; A finger that lifted leaves nothing hovered: the frame after shows that.
  (when (ui-lifted ui)
    (setf (ui-lifted ui) nil
          (ui-pointer-x ui) +nowhere+
          (ui-pointer-y ui) +nowhere+)
    (when (ui-context ui)
      (core:request-frame (ui-context ui)))))

;;; --- taking what is for a widget ---

(defun want-cursor (ui key shape)
  "Give the pointer SHAPE (one of +CURSORS+) while it is over the box KEY, or while a press that began
on it is held."
  (when (or (= (ui-hot ui) key) (= (ui-active ui) key))
    (setf (ui-cursor ui) shape)))

(defun focus-by-click (ui key)
  "Give the keyboard to the box KEY, which the pointer pressed."
  (setf (ui-focus ui) key
        (ui-click-focused ui) t))

(defun consume-press (ui)
  (when (ui-pressed ui)
    (setf (ui-pressed ui) nil
          (ui-consumed ui) t)
    t))

(defun consume-release (ui)
  (when (ui-released ui)
    (setf (ui-released ui) nil
          (ui-consumed ui) t)
    t))

(defun consume-secondary-press (ui)
  (when (ui-secondary-pressed ui)
    (setf (ui-secondary-pressed ui) nil
          (ui-consumed ui) t)
    t))

(defun consume-key (ui event)
  "Take the key EVENT from the frame's keys."
  (setf (ui-keys ui) (delete event (ui-keys ui) :test #'eq :count 1)
        (ui-consumed ui) t)
  event)

(defun plain-keys (ui)
  "The frame's keys that a widget may take, in a list of their own: those held with nothing, or with
Shift (see CORE:PLAIN-MODIFIERS-P). The rest are left for the app's SHORTCUT."
  (loop :for event :in (ui-keys ui)
        :when (core:plain-modifiers-p (core:key-event-modifiers event))
          :collect event))

(defun consume-input (ui event)
  "Take EVENT, a text or composition event, from what was typed this frame."
  (setf (ui-inputs ui) (delete event (ui-inputs ui) :test #'eq :count 1)
        (ui-consumed ui) t)
  event)

(defun take-back (ui)
  "True once, in the frame the system's back gesture or button goes through, unless something that
floats takes it, as it takes Escape."
  (let ((key (ui-back-key ui)))
    (when (and key
               (member key (ui-keys ui) :test #'eq)
               (not (loop :for i :below (ui-hit-count ui)
                          :thereis (let ((hit (aref (ui-hits ui) i)))
                                     (and (plusp (hit-layer hit))
                                          (member (hit-id hit) '(:catcher :scrim)))))))
      (consume-key ui key)
      t)))

(defun consume-wheel (ui)
  "Take the wheel movement of the frame: its two parts, as values."
  (let ((dx (ui-wheel-dx ui))
        (dy (ui-wheel-dy ui)))
    (when (or (/= dx 0f0) (/= dy 0f0))
      (setf (ui-wheel-dx ui) 0f0
            (ui-wheel-dy ui) 0f0
            (ui-consumed ui) t))
    (values dx dy)))

;;; --- remembered things ---

(defun rect-of (ui key)
  "Where the box with KEY was in the last presented frame, or NIL."
  (gethash key (ui-rects ui)))

(declaim (inline rect-contains-p))
(defun rect-contains-p (rect x y)
  "True if the point X, Y lies inside RECT."
  (and rect
       (<= (rect-x rect) x) (< x (+ (rect-x rect) (rect-w rect)))
       (<= (rect-y rect) y) (< y (+ (rect-y rect) (rect-h rect)))))

(defun state-of (ui key make)
  "The state kept for the box KEY, made with the function MAKE the first time."
  (or (gethash key (ui-states ui))
      (setf (gethash key (ui-states ui)) (funcall make))))
