;;;; The items a screen reader reads, shared by the platforms' bridges (VoiceOver's on macOS, UI
;;;; Automation's on Windows, AT-SPI's on Linux).

(defpackage #:almighty-bolt/screen-reader
  (:use #:cl)
  (:export #:bridge
           #:make-bridge
           #:bridge-target
           #:bridge-tree
           #:bridge-press
           #:bridge-secondary-press
           #:bridge-convert
           #:bridge-make-element
           #:bridge-drop-element
           #:bridge-items
           #:bridge-roots
           #:bridge-closed
           #:bridge-watched
           #:bridge-assistive
           #:bridge-poster
           #:bridge-announcer
           #:item
           #:item-bridge
           #:item-path
           #:item-role
           #:item-menu
           #:item-element
           #:item-handle
           #:item-label
           #:item-value
           #:item-minimum
           #:item-maximum
           #:item-thumb-width
           #:item-selected
           #:item-enabled
           #:item-focused
           #:item-highlighted
           #:bridge-focus-of
           #:item-live
           #:item-identifier
           #:item-help
           #:item-x
           #:item-y
           #:item-width
           #:item-height
           #:item-parent
           #:item-children
           #:+thumb-width+
           #:text-of
           #:ensure-fresh
           #:all-items
           #:focused-item
           #:item-current-p
           #:screen-rect
           #:press-item
           #:show-item-menu
           #:expand-item
           #:type-into-item
           #:item-expanded
           #:bridge-type-text
           #:nudge-item
           #:slide-item
           #:item-at
           #:frame-presented
           #:release-bridge))

(in-package #:almighty-bolt/screen-reader)

;;; A window that draws itself has nothing in it that the system can see; a bridge makes the semantic
;;; tree (src/ui/semantics.lisp) visible to a screen reader, as elements of the platform's kind that
;;; the window hands out.
;;;
;;; A node of the tree becomes an ITEM, the Lisp side of an element, when it has a role that this
;;; knows; the layout containers, which say nothing to a person who cannot see them, are left out
;;; and what is in them is taken up to the container's parent. An element reads what it says from its
;;; item when it is asked, so that nothing is worked out when no one asks. An element keeps its
;;; identity across frames (it is found again by its PATH, the ids from the top, or the place among its
;;; brothers for a container that has no id), because a screen reader follows an element, not what it
;;; says.
;;;
;;; What is the platform's is given to the bridge as functions: making an element for an item and
;;; letting it go, telling the system of a change (POSTER), having a text read out (ANNOUNCER), and
;;; whether a screen reader is running (ASSISTIVE). Everything here runs on the windows' thread, as the
;;; frames do.

(defstruct (bridge (:constructor make-bridge (&key target
                                                  (tree (lambda () nil))
                                                  (press (lambda (x y) (declare (ignore x y)) nil))
                                                  secondary-press type-text convert focus-of
                                                  (make-element (lambda (item) (declare (ignore item)) nil))
                                                  (drop-element (lambda (item) (declare (ignore item)) nil))
                                                  (assistive (constantly nil))
                                                  (poster (lambda (&rest arguments)
                                                            (declare (ignore arguments)) nil))
                                                  (announcer (lambda (target text)
                                                               (declare (ignore target text)) nil)))))
  ;; What the platform tells of changes to the whole window: the NSView, or the window's handle.
  target
  ;; Returns the node (a property list) of the whole window, or NIL if there is none. It is asked
  ;; each time, so that a new app (the app made again) is read from then on.
  (tree (lambda () nil) :type function)
  ;; Called with the x and y, in points from the top left of the window's drawing, of where a person's
  ;; hand would press, to press there. It does what a click does, through the events the window gets.
  (press (lambda (x y) (declare (ignore x y)) nil) :type function)
  ;; The same with the secondary button, which opens a context menu there; NIL if it cannot.
  (secondary-press nil :type (or null function))
  ;; Called with x, y and a string, to put the string in place of what the field there holds, by a
  ;; click there and keys; NIL if it cannot.
  (type-text nil :type (or null function))
  ;; Called with x, y, width and height in the window's own points, returns the same on the screen as
  ;; the platform counts it; NIL leaves them as they are.
  (convert nil :type (or null function))
  ;; Called with an item that is new, to make its element (and set its ELEMENT and HANDLE); and with
  ;; one that is taken away, after which its element, which a client may still hold, answers nothing.
  (make-element (lambda (item) (declare (ignore item)) nil) :type function)
  (drop-element (lambda (item) (declare (ignore item)) nil) :type function)
  ;; The items by their path, and the ones that are not inside another.
  (items (make-hash-table :test 'equal) :read-only t)
  ;; Reused across REFRESH calls so updating items allocates no fresh hash table.
  (scratch-items (make-hash-table :test 'equal) :read-only t)
  (roots '())
  ;; Last frame stamp reflected in ITEMS, and stamp recorded on the most recent presented frame.
  (last-stamp nil)
  (pending-stamp nil)
  ;; True when a frame was presented since the items were made.
  (stale t)
  ;; True once the window is closed: there is nothing to read then.
  (closed nil)
  ;; True once something has asked what the window shows (a screen reader, an inspector): from then
  ;; on it is told what changes. The platforms' flags for a running screen reader were found to say
  ;; no while one was (VoiceOver's, inside an app), so they are not what this goes by alone.
  (watched nil)
  ;; The item that was last said to have the focus, so that a change is told once.
  (announced-focus nil)
  ;; Given the bridge, the item to say has the focus, where a platform says it otherwise than the
  ;; one that has the keyboard (FOCUSED-ITEM, which NIL stands for).
  (focus-of nil :type (or null function))
  ;; Whether the system says that a screen reader is running, and how a notification is told to the
  ;; system (POSTER), which is given an element (or the target) and :LAYOUT-CHANGED, :VALUE-CHANGED,
  ;; :SELECTION-CHANGED, :FOCUSED-CHANGED, :MOVED or :RESIZED, and for a layout change the elements that
  ;; moved, if it is about them. A test puts others here.
  (assistive (constantly nil) :type function)
  (poster (lambda (&rest arguments) (declare (ignore arguments)) nil) :type function)
  ;; How a text is read out by a screen reader wherever its cursor is, given the target and the text.
  (announcer (lambda (target text) (declare (ignore target text)) nil) :type function))

(defconstant +thumb-width+ 16
  "The width of a slider's thumb, whose middle goes from half of it in to half of it from the end
(the machine interface presses a slider by the same measure).")

(defstruct (item (:constructor make-item (bridge path role menu)))
  bridge
  path
  (role :static-text)
  ;; True if a secondary press on it opens a menu, which a screen reader offers to show.
  (menu nil)
  ;; The platform's object for the item, which a client holds (an NSAccessibilityElement, a UIA
  ;; provider), and what the platform keeps to find the item again from it.
  (element nil)
  (handle 0)
  ;; What the element says: a string or a number or NIL.
  (label nil)
  (value nil)
  ;; The ends of what a slider or a progress bar goes between, and whether a row or an option is the
  ;; chosen one.
  (minimum nil)
  (maximum nil)
  ;; How wide a slider's thumb is shown (wider in a pane at a zoom).
  (thumb-width +thumb-width+)
  (selected nil)
  ;; For a thing that opens (a pop-up button, a menu button): :expanded or :collapsed; else NIL.
  (expanded nil)
  (enabled t)
  (focused nil)
  ;; True for the row of an open menu that the keyboard or the pointer is on.
  (highlighted nil)
  ;; True for a text that is read out whenever it changes.
  (live nil)
  (identifier nil)
  ;; A widget's tooltip, which a screen reader gives as its help.
  (help nil)
  ;; Where it is, in points from the top left of the view.
  (x 0d0 :type double-float)
  (y 0d0 :type double-float)
  (width 0d0 :type double-float)
  (height 0d0 :type double-float)
  ;; Whether the last time it was filled it had moved, and whether its size had changed.
  (moved nil)
  (resized nil)
  (parent nil)
  (children '()))

(defun item-current-p (item)
  "True if ITEM is still one of its bridge's, and not one that was taken away."
  (eq item (gethash (item-path item) (bridge-items (item-bridge item)))))

(defun screen-rect (item)
  "The rectangle of ITEM on the screen, as four values, worked out now so that a window that was moved
is where it is."
  (let ((convert (bridge-convert (item-bridge item))))
    (if convert
        (funcall convert (item-x item) (item-y item) (item-width item) (item-height item))
        (values (item-x item) (item-y item) (item-width item) (item-height item)))))

(defun press-item (item)
  "Press where ITEM is, as a person's hand does. True if it was done: a thing that is not enabled, or
that was taken away, is not pressed."
  (let ((bridge (item-bridge item)))
    ;; What the item says may be a frame old, and the thing may have moved or gone.
    (ensure-fresh bridge)
    (when (and (item-current-p item)
               (item-enabled item))
      (funcall (bridge-press bridge)
               (+ (item-x item) (/ (item-width item) 2))
               (+ (item-y item) (/ (item-height item) 2)))
      t)))

(defun show-item-menu (item)
  "Open the menu of ITEM, by a secondary press where it is, as a person's hand does. True if it was
done: one that has no menu, is not enabled, or was taken away, is not pressed."
  (let ((bridge (item-bridge item)))
    (ensure-fresh bridge)
    (when (and (item-current-p item)
               (item-menu item)
               (item-enabled item)
               (bridge-secondary-press bridge))
      (funcall (bridge-secondary-press bridge)
               (+ (item-x item) (/ (item-width item) 2))
               (+ (item-y item) (/ (item-height item) 2)))
      t)))

(defun expand-item (item open)
  "Open ITEM, a thing that opens (a pop-up button, a menu button), if OPEN, or close it if not, by a
press where it is, as a hand does. True if that was a change; NIL if it is that way already, is not
enabled or was taken away."
  (ensure-fresh (item-bridge item))
  (when (and (item-current-p item)
             (item-expanded item)
             (not (eq (item-expanded item) (if open :expanded :collapsed))))
    (press-item item)))

(defun type-into-item (item text)
  "Put TEXT in place of what ITEM, a field, holds, by a click on it and keys, as a hand does. True if
it was done: a field that is not enabled, or was taken away, is not typed into."
  (let ((bridge (item-bridge item)))
    (ensure-fresh bridge)
    (when (and (item-current-p item)
               (item-enabled item)
               (bridge-type-text bridge))
      (funcall (bridge-type-text bridge)
               (+ (item-x item) (/ (item-width item) 2))
               (+ (item-y item) (/ (item-height item) 2))
               text)
      t)))

(defun slide-item (item target)
  "Move the slider ITEM to the value TARGET, kept between its ends, by pressing where that value is
shown, as a hand would. True if that is a change."
  (let ((bridge (item-bridge item))
        (minimum (item-minimum item))
        (maximum (item-maximum item))
        (value (item-value item)))
    (ensure-fresh bridge)
    (when (and (item-current-p item)
               (item-enabled item)
               (realp value) (realp minimum) (realp maximum) (> maximum minimum))
      (let ((target (max minimum (min maximum target))))
        (when (/= target value)
          (let* ((thumb (item-thumb-width item))
                 (travel (max 1d0 (- (item-width item) thumb)))
                 (fraction (/ (- target minimum) (- maximum minimum))))
            (funcall (bridge-press bridge)
                     (+ (item-x item) (/ thumb 2) (* fraction travel))
                     (+ (item-y item) (/ (item-height item) 2)))
            t))))))

(defun nudge-item (item direction)
  "Move the slider ITEM a twentieth of its range up (DIRECTION 1) or down (-1), the step of an arrow key,
by pressing where the value then is, as a hand would. True if that is a change."
  (let ((minimum (item-minimum item))
        (maximum (item-maximum item))
        (value (item-value item)))
    (and (realp value) (realp minimum) (realp maximum)
         (slide-item item (+ value (* direction (/ (- maximum minimum) 20)))))))

;;; --- making the items from the tree ---

(defun role-of (node)
  "The role of the item that NODE becomes, or NIL if it has none: it is a container, or a kind of
thing that is not told yet."
  (case (getf node :role)
    ((:static-text :paragraph :toast) :static-text)
    ((:button :toggle-button) :button)
    (:text-field :text-field)
    (:combo-box :combo-box)
    (:text-area :text-area)
    ;; A switch is a check box to a screen reader, as AppKit's own switch is.
    ((:checkbox :switch) :checkbox)
    (:busy-indicator :busy-indicator)
    (:pop-up-button :pop-up-button)
    (:menu-button :menu-button)
    (:menu-item :menu-item)
    (:progress-bar :progress-bar)
    (:image :image)
    (:slider :slider)
    (:splitter :splitter)
    ;; A tab bar is a tab group, whose tabs are radio buttons, as AppKit's own is.
    (:radio-group (if (eq (getf (getf node :state) :style) :tabs) :tab-group :radio-group))
    (:list :list)
    ;; A tree view is an outline of rows.
    (:outline :outline)
    (:row :row)
    ((:canvas :overlay :grid) :group)
    ;; The menu bar drawn in the window where the system shows none.
    #+linux (:menu-bar :menu-bar)))

(defun text-of (thing)
  "What a person is shown for THING, an item of a list or an option of a choice."
  (if (stringp thing) thing (princ-to-string thing)))

(defun place-item (item bounds)
  "Put ITEM where BOUNDS say. True if it moved, and true if its size changed."
  (destructuring-bind (x y width height) bounds
    (let ((x (float x 1d0)) (y (float y 1d0))
          (width (float width 1d0)) (height (float height 1d0)))
      (multiple-value-prog1
          (values (or (/= x (item-x item)) (/= y (item-y item)))
                  (or (/= width (item-width item)) (/= height (item-height item))))
        (setf (item-x item) x
              (item-y item) y
              (item-width item) width
              (item-height item) height)))))

(defun fill-item (item node)
  "Make ITEM say what NODE says. True if the value changed, and as the second value true if it opened
or closed."
  (let* ((state (getf node :state))
         (name (getf node :name))
         (id (getf node :id))
         (old-value (item-value item))
         (old-label (item-label item))
         (old-expanded (item-expanded item)))
    (multiple-value-bind (moved resized) (place-item item (getf node :bounds))
      (setf (item-moved item) moved
            (item-resized item) resized))
    (setf (item-enabled item) (not (getf state :disabled))
          (item-focused item) (and (getf state :focused) t)
          (item-highlighted item) (and (getf state :highlighted) t)
          (item-live item) (and (getf state :live) t)
          (item-identifier item) (and id (string-downcase (princ-to-string id)))
          (item-help item) (getf node :help))
    (ecase (item-role item)
      (:static-text (setf (item-label item) nil
                          (item-value item) name))
      (:button (setf (item-label item) name
                     (item-value item) nil))
      ((:text-field :combo-box :text-area) (setf (item-label item) name
                         (item-value item) (or (getf node :value) "")))
      (:checkbox (setf (item-label item) name
                       (item-value item) (if (getf node :value) 1 0)))
      ;; A divider says where it is: how wide the pane before it is.
      (:splitter (setf (item-label item) name
                       (item-value item) (getf node :value)))
      (:busy-indicator (setf (item-label item) name
                             (item-value item) nil))
      ;; A pop-up button says the option it shows; a row of a menu is called by its words.
      (:pop-up-button (setf (item-label item) name
                            (item-value item) (getf node :value)
                            (item-expanded item) (if (getf state :expanded) :expanded :collapsed)))
      (:menu-item (setf (item-label item) name
                        (item-value item) nil))
      (:menu-button (setf (item-label item) name
                          (item-value item) nil
                          (item-expanded item) (if (getf state :expanded) :expanded :collapsed)))
      ;; An image is called by its label, and has no value.
      (:image (setf (item-label item) name
                    (item-value item) nil))
      (:progress-bar (setf (item-label item) name
                           (item-value item) (getf node :value)
                           (item-minimum item) 0d0
                           (item-maximum item) 1d0))
      (:slider (setf (item-label item) name
                     (item-value item) (getf node :value)
                     (item-thumb-width item) (or (getf state :thumb-width) +thumb-width+)
                     (item-minimum item) (getf state :minimum)
                     (item-maximum item) (getf state :maximum)))
      ;; What a choice or a list holds is in the things inside it; the group is called by its label.
      ;; A row of a tree view is called by its words, and says if it is selected.
      (:row (setf (item-label item) name
                  (item-value item) nil
                  (item-selected item) (and (getf state :selected) t)))
      ((:radio-group :tab-group :list :outline :group :menu-bar) (setf (item-label item) name
                                         (item-value item) nil)))
    (values (not (and (equal old-value (item-value item))
                      (equal old-label (item-label item))))
            (not (eq old-expanded (item-expanded item))))))

(defun fill-part (item parent label value selected bounds)
  "Make ITEM, an option of a choice or a row of a list inside PARENT, say what it says. Returns true if
its value changed, and true if it became chosen or stopped being."
  (let ((old-value (item-value item))
        (old-selected (item-selected item)))
    (multiple-value-bind (moved resized) (place-item item bounds)
      (setf (item-moved item) moved
            (item-resized item) resized))
    (setf (item-label item) label
          (item-value item) value
          (item-selected item) selected
          (item-enabled item) (item-enabled parent)
          (item-focused item) nil
          (item-identifier item) (and (item-identifier parent)
                                      (format nil "~a.~a" (item-identifier parent)
                                              (cdr (first (last (item-path item)))))))
    (values (not (equal old-value value))
            (not (eq (and old-selected t) (and selected t))))))

(defun option-specs (node)
  "What each option of the choice NODE is: (path-part label value chosen bounds)."
  (let* ((state (getf node :state))
         (chosen (getf state :selected)))
    (loop :for option :in (getf state :options)
          :for bounds :in (getf state :option-bounds)
          :for index :from 0
          :collect (list (cons :option index) (text-of option)
                         (if (eql index chosen) 1 0) (eql index chosen) bounds))))

(defun row-specs (node)
  "The same for each row of the list NODE that is showing."
  (let* ((state (getf node :state))
         (items (getf state :items))
         (chosen (getf state :selected)))
    (loop :for bounds :in (getf state :item-bounds)
          :for index :from (or (getf state :first-visible) 0)
          :while (< index (length items))
          :collect (list (cons :row index) (text-of (elt items index))
                         nil (eql index chosen) bounds))))

(defun refresh (bridge)
  "Make the items again from the tree of the frame last built, keeping the ones that are still there
(by their path, so that the elements are the same objects) and taking the others away. Returns the
items whose value changed, whether any came or went, the lists whose chosen row changed, the items
that were already there and have moved and the ones that have a new size, the things that came and
are read out as they come, and the things that opened or closed."
  (let* ((old (bridge-items bridge))
         (new (clrhash (bridge-scratch-items bridge)))
         (changed '())
         (chosen '())
         (moved '())
         (resized '())
         (arrived '())
         (opened '())
         (structure nil)
         (tree (funcall (bridge-tree bridge))))
    (labels ((note-frame (item)
               (when (item-moved item) (push item moved))
               (when (item-resized item) (push item resized)))
             (claim (path role parent &optional menu)
               ;; The item at PATH, the one there was if it has the same role (and has a menu, or
               ;; not, as it had) and a new one if not. True as the second value for a new one.
               (let ((item (gethash path old))
                     (fresh nil))
                 (unless (and item (eq (item-role item) role) (eq (item-menu item) menu))
                   (when item
                     (funcall (bridge-drop-element bridge) item)
                     (remhash path old))
                   (setf item (make-item bridge path role menu)
                         fresh t
                         structure t)
                   (funcall (bridge-make-element bridge) item))
                 (setf (gethash path new) item
                       (item-parent item) parent)
                 (values item fresh)))
             (parts (item path role specs)
               (loop :for (key label value selected bounds) :in specs
                     :collect (multiple-value-bind (part fresh)
                                  (claim (append path (list key)) role item)
                                (multiple-value-bind (value-changed selection-changed)
                                    (fill-part part item label value selected bounds)
                                  (unless fresh
                                    (note-frame part)
                                    (when value-changed
                                      (push part changed))
                                    (when (and selection-changed (eq role :row))
                                      (pushnew item chosen))))
                                part)))
             (visit (node path place parent)
               (let ((path (append path (list (if (getf node :id)
                                                  (cons :id (getf node :id))
                                                  place))))
                     (role (role-of node)))
                 (if role
                     (multiple-value-bind (item fresh)
                         (claim path role parent (and (getf (getf node :state) :menu) t))
                       (multiple-value-bind (value-changed expanded-changed) (fill-item item node)
                         ;; A thing that is to be read out as it comes (a toast), and has come.
                         (when (and fresh (getf (getf node :state) :announce))
                           (push item arrived))
                         (unless fresh
                           (note-frame item)
                           (when value-changed
                             (push item changed))
                           (when expanded-changed
                             (push item opened))))
                       (setf (item-children item)
                             (case role
                               ((:radio-group :tab-group)
                                (parts item path :radio-button (option-specs node)))
                               (:list (parts item path :row (row-specs node)))
                               (t (visit-children node path item))))
                       (list item))
                     (visit-children node path parent))))
             (visit-children (node path parent)
               (loop :for child :in (getf node :children)
                     :for place :from 0
                     :append (visit child path place parent))))
      (let ((roots (and tree (visit tree '() 0 nil))))
        (maphash (lambda (path item)
                   (unless (eq item (gethash path new))
                     (funcall (bridge-drop-element bridge) item)
                     (setf structure t)))
                 old)
        (clrhash old)
        (maphash (lambda (path item) (setf (gethash path old) item)) new)
        (clrhash new)
        (setf (bridge-roots bridge) roots
              (bridge-stale bridge) nil
              (bridge-last-stamp bridge) (bridge-pending-stamp bridge))
        (values (nreverse changed) structure (nreverse chosen)
                (nreverse moved) (nreverse resized) (nreverse arrived) (nreverse opened))))))

(defun ensure-fresh (bridge)
  (when (and (bridge-stale bridge) (not (bridge-closed bridge)))
    (refresh bridge)))

(defun all-items (bridge)
  (loop :for item :being :the :hash-values :of (bridge-items bridge) :collect item))

(defun focused-item (bridge)
  (find-if #'item-focused (all-items bridge)))

(defun item-at (bridge x y)
  "The item under the point X, Y on the screen (as CONVERT counts it), the one that is deepest and
drawn last, or NIL if there is none."
  (setf (bridge-watched bridge) t)
  (ensure-fresh bridge)
  (let ((found nil))
    (labels ((walk (items)
               (dolist (item items)
                 (multiple-value-bind (left top width height) (screen-rect item)
                   (when (and (<= left x (+ left width)) (<= top y (+ top height)))
                     (setf found item)))
                 (walk (item-children item)))))
      (walk (bridge-roots bridge)))
    found))

;;; --- telling the system what changed ---

(defun announce (bridge)
  "Make the items again and tell the system what is new: a layout change if things came or went, a
move or a new size for the things that have one, and a layout change that names them (a screen
reader draws its cursor where it last drew it until told so), a change of value for the ones whose value changed, a change of the chosen row
for a list, an opening or closing for a thing that opens, the new focus, and the new words of a live
text that changed. A screen reader says what
changed on the thing that its cursor is on, so only the last is read out wherever the cursor is."
  (multiple-value-bind (changed structure chosen moved resized arrived opened) (refresh bridge)
    (let ((focus (funcall (or (bridge-focus-of bridge) #'focused-item) bridge))
          (post (bridge-poster bridge)))
      (when structure
        (funcall post (bridge-target bridge) :layout-changed))
      (dolist (item moved)
        (funcall post (item-element item) :moved))
      (dolist (item resized)
        (funcall post (item-element item) :resized))
      ;; VoiceOver keeps where a thing is when told it moved, but draws its cursor again only for a
      ;; layout change that names the things (seen on the screen: the box stayed behind the button).
      (when (or moved resized)
        (funcall post (bridge-target bridge) :layout-changed
                 (mapcar #'item-element (union moved resized))))
      (dolist (item changed)
        (funcall post (item-element item) :value-changed))
      (dolist (item chosen)
        (funcall post (item-element item) :selection-changed))
      (dolist (item opened)
        (funcall post (item-element item) :expanded-changed))
      (when (and focus (not (eq focus (bridge-announced-focus bridge))))
        (funcall post (item-element focus) :focused-changed))
      (setf (bridge-announced-focus bridge) focus)
      (dolist (item changed)
        (when (item-live item)
          (funcall (bridge-announcer bridge) (bridge-target bridge)
                   (text-of (item-value item)))))
      (dolist (item arrived)
        (funcall (bridge-announcer bridge) (bridge-target bridge)
                 (text-of (item-value item)))))))

(defun frame-presented (bridge &optional stamp)
  "A frame was presented, so what the items say may be out of date. When STAMP is non-nil and
matches the frame last reflected in the items (and the bridge is not already stale), nothing changed
and the rebuild is skipped. Otherwise nothing is worked out unless something has asked what the window
shows or the system says that a screen reader is running; the items are made again when someone asks."
  (when (and stamp (not (bridge-stale bridge)) (eql stamp (bridge-last-stamp bridge)))
    (return-from frame-presented nil))
  (setf (bridge-stale bridge) t
        (bridge-pending-stamp bridge) stamp)
  (when (and (not (bridge-closed bridge))
             (or (bridge-watched bridge) (funcall (bridge-assistive bridge))))
    ;; What a screen reader is told must never stop the window from being drawn.
    (handler-case (announce bridge)
      (error (condition)
        (format *error-output* "~&Error while telling a screen reader what changed: ~a~%"
                condition)))))

(defun release-bridge (bridge)
  "Take every item away, when the window is closed."
  (dolist (item (all-items bridge))
    (funcall (bridge-drop-element bridge) item))
  (clrhash (bridge-items bridge))
  (clrhash (bridge-scratch-items bridge))
  (setf (bridge-roots bridge) '()
        (bridge-announced-focus bridge) nil
        (bridge-last-stamp bridge) nil
        (bridge-pending-stamp bridge) nil
        (bridge-closed bridge) t))
